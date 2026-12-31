// Examples and presentation helpers. The Rust engine owns grammar and trace semantics.
// Classic scripts work under file:// as well as on a static server.
const Playground = (() => {
  "use strict";

  const arithmetic = ["", "%left", "%right"].map(directive => {
    const declaration = directive && directive + " '+' '*';";
    const grammar = "%%\n%tokentype char;\n%start Expr;\n" + (declaration && declaration + "\n")
      + "\nExpr\n  : Expr '+' Expr\n  | Expr '*' Expr\n  | ['0'-'9']\n  ;";
    return { directive, declaration, grammar };
  });
  // A → A x | y reads y then zero or more x. A → x A | y reverses
  // those parts. Keep any inner A (as in '(' List ')') as a nested call.
  // Leave other forms, especially A → A op A, in source order.
  function tracks(name, alternatives) {
    if (alternatives.length === 2) {
      for (const [i, rhs] of alternatives.entries()) {
        const base = alternatives[1 - i];
        const left = rhs[0] === name, right = rhs.at(-1) === name;
        if (left === right || base.includes(name)) continue;
        const repeat = left ? rhs.slice(1) : rhs.slice(0, -1);
        const loop = { paths: [[], repeat], repeat: true };
        const once = { paths: [base] };
        if (!base.length) return [loop];
        return left ? [once, loop] : [loop, once];
      }
    }
    return [{ paths: alternatives }];
  }

  // Only replace known example text. Never infer a grammar-wide edit from
  // one split or overwrite a user's other rules, comments or declarations.
  async function compareArithmetic(source, input, engine) {
    if (!arithmetic.some(option => option.grammar === source) || !/^\d[+*]\d[+*]\d$/.test(input)) return [];
    return Promise.all(arithmetic.map(async option => ({
      ...option, trace: await engine.parse(option.grammar, input),
    })));
  }

  async function readFile(files) {
    const file = files[0];
    if (files.length !== 1 || !/\.rustylr$/i.test(file.name))
      throw Error("Choose one .rustylr file.");
    if (file.size > 1024 * 1024)
      throw Error("Choose a file up to 1 MiB.");
    try {
      return new TextDecoder("utf-8", { fatal: true }).decode(await file.arrayBuffer());
    } catch {
      throw Error("Could not read this file as UTF-8.");
    }
  }

  // Textareas expose LF even for a CRLF source. Keep the exact text on
  // unchanged downloads, and the original line convention on edits.
  function downloadText(original, edited) {
    if (original.replace(/\r\n?/g, "\n") === edited) return original;
    if (original.includes("\r\n") && !original.replaceAll("\r\n", "").match(/[\r\n]/))
      return edited.replaceAll("\n", "\r\n");
    return edited;
  }

  // Reductions can precede a shift, including several on the same lookahead.
  // Stop at a rewind so the user sees the new input position before resuming.
  function feedTarget(steps, from) {
    let i = from;
    while (i + 1 < steps.length) {
      const { type, phase } = steps[++i];
      if (type === "recovery" && phase !== "absorb" && phase !== "hold") continue;
      if (type !== "reduce" && type !== "fork") break;
    }
    return i;
  }

  function eventKind(step) {
    if (step.resume || step.phase || ["candidate", "decision"].includes(step.type)) return "recovery";
    if (["accept", "reject", "fork", "restore"].includes(step.type)) return step.type;
  }

  function nextEvent(steps, from, breakpoints) {
    for (let i = from + 1; i < steps.length; i++)
      if (eventKind(steps[i]) || breakpoints.has(steps[i].state)) return i;
    return steps.length - 1;
  }

  // Single marks stay at their actual step. Merge adjacent marks that
  // would overlap, keeping the individual steps in the event list.
  function timelineMarks(steps, breakpoints, width) {
    const marks = [];
    steps.forEach((step, i) => {
      const kind = breakpoints.has(step.state) ? "break" : step.resume ? "resume" : step.phase || step.type;
      if (!["break", "fork", "restore", "candidate", "decision", "hold", "detect", "resume"].includes(kind)) return;
      const position = i / Math.max(1, steps.length - 1);
      const group = marks.at(-1);
      if (group && (position - group.position) * width < 26) {
        group.count++;
        group.position += (position - group.position) / group.count;
        if (kind === "break") group.kind = kind;
      } else marks.push({kind, position, count: 1});
    });
    return marks;
  }

  // The badge describes the whole recorded search. A rejected path or an
  // intermediate recovery event must never replace another path's success.
  function outcome({ branches, steps }) {
    const matches = branches.filter(b => b.accepted);
    if (matches.length) {
      const recovered = matches.every(b => steps[b.end].repair?.node);
      return { label: recovered ? "Recovered" : "Syntax accepted", kind: "good", count: matches.length };
    }
    if (branches.some(b => b.limited)) return { label: "Unresolved", kind: "" };
    return { label: "Syntax rejected", kind: "bad", count: 0 };
  }

  // A restore starts a new DFS segment at an earlier split. Follow those
  // links back to the shared prefix, skipping the other branches' events.
  function predecessor(step, i) {
    if (step.type === "restore") return step.fork;
    if (step.type === "decision") return step.sources[0];
    if (step.type === "candidate" && step.rank > 0) return step.source;
    return i - 1;
  }

  function tokenRoute(trace, branch) {
    const { end } = trace.branches[branch];
    const indices = [];
    // EOF and positions the branch never shifted lead to its result.
    const targets = Array(trace.chars.length + 1).fill(end);
    for (let i = end; i >= 0;) {
      const step = trace.steps[i];
      indices.push(i);
      if (step.type === "shift" || step.phase === "absorb") targets[step.pos - 1] = i;
      i = predecessor(step, i);
    }
    return { branch, indices: indices.reverse(), targets };
  }

  // Branch numbers belong to DFS segments. Two late results can share
  // several restored choices before they take different actions.
  function divergence(trace, left, right) {
    const a = trace.branches[left]?.path, b = trace.branches[right]?.path;
    if (!a || !b) return;
    for (let i = 0; i < Math.min(a.length, b.length); i++) {
      if (a[i].fork !== b[i].fork) return;
      if (a[i].choice !== b[i].choice)
        return { fork: a[i].fork, choices: [a[i].choice, b[i].choice] };
    }
  }

  // Compare the first rejected lookahead with the other path at the same
  // token boundary. Use the actual shift on that path, including reductions
  // leading to it. A branch number alone misses shared and restored steps.
  function compareBranches(trace, pair) {
    if (!pair && trace.branches.length !== 2) return;
    const ids = pair ?? [0, 1], steps = trace.steps;
    const split = divergence(trace, ...ids);
    if (!split || steps[split.fork].on_error != null) return;
    const branches = ids.map(id => trace.branches[id]);
    if (branches.some(b => b.limited)) return;
    const failed = branches.filter(b => !b.accepted);
    if (!failed.length) return;
    const pos = Math.min(...failed.map(b => steps[b.end].pos));
    const targets = branches.map(({ end }, n) => {
      if (steps[end].pos === pos) return end;
      const { indices, targets } = tokenRoute(trace, ids[n]);
      return indices[indices.indexOf(targets[pos]) - 1];
    });
    if (targets.some(i => i == null || steps[i].pos !== pos || i <= split.fork)) return;
    const [a, b] = targets.map(i => steps[i].stack);
    let shared = 0;
    while (shared < a.length && a[shared] === b[shared]) shared++;
    return { pos, targets, shared };
  }

  // The offline adapter and CLI currently report the same plain messages.
  // Keep their detail intact and only classify known limits and input errors.
  function problem(message) {
    const line = /^Line (\d+) · /.exec(message);
    if (line) return { label: "Grammar error", line: Number(line[1]) };
    if (/^(More than \d+ branches|Trace limit reached|Expected token search limit reached|Tree deeper than|Use at most \d+ input tokens)/.test(message))
      return { label: "Trace limit reached", limit: true, input: true };
    if (/^(Grammar nested more than|Keep the grammar within|Analysis timed out)/.test(message))
      return { label: "Analysis limit reached", limit: true };
    const token = /^unknown %token name .* at token (\d+)$/.exec(message);
    if (token) return { label: "Input error", input: true, token: Number(token[1]) };
    if (/^(Missing browser engine|Unable to run|WebAssembly)/.test(message))
      return { label: "Engine error", engine: true };
    return { label: "Grammar error" };
  }

  // Identify the exact occurrence in the trace. Equivalent actions may
  // appear again at a later fork with a different saved stack.
  function choiceStep(steps, fork, choice) {
    if (choice === 0) return fork + 1;
    return steps.findIndex(step => step.type === "restore" && step.fork === fork && step.choice === choice);
  }

  return { predecessor, compareArithmetic, tracks, choiceStep, feedTarget, tokenRoute, readFile, downloadText,
    eventKind, nextEvent, timelineMarks, outcome, divergence, compareBranches, problem };
})();

if (typeof module !== "undefined") module.exports = Playground;
