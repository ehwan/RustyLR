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

  // Identify the exact occurrence in the trace. Equivalent actions may
  // appear again at a later fork with a different saved stack.
  function choiceStep(steps, fork, choice) {
    if (choice === 0) return fork + 1;
    return steps.findIndex(step => step.type === "restore" && step.fork === fork && step.choice === choice);
  }

  return { predecessor, compareArithmetic, tracks, choiceStep, feedTarget, tokenRoute, readFile, downloadText };
})();

if (typeof module !== "undefined") module.exports = Playground;
