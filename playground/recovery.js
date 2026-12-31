"use strict";

// Index immutable snapshots once. Seeking or restoring must never inherit
// the last screen's recovered range or the previous branch's discard list.
const Recovery = (() => {
  const names = {detect: "Detect", unwind: "Unwind", insert: "Shift error", retry: "Retry",
    absorb: "Absorb", resume: "Resume", missing: "No target", deferred: "Blocked"};

  const previous = (typeof module !== "undefined" ? require("./parser.js") : Playground).predecessor;
  // A path can contain several independent errors. Follow synthetic node
  // identity, since equal ranges can belong to different saved branches.
  const descendants = new WeakMap();
  function bindings(node) {
    if (!descendants.has(node)) {
      descendants.set(node, node.binding ? [node] : (node.children ?? []).flatMap(bindings));
    }
    return descendants.get(node);
  }
  function history(prev, step, i) {
    const rows = prev?.ranges ?? [];
    if (step.phase === "unwind") {
      const lost = new Set((step.discarded ?? []).flatMap(bindings));
      if (!lost.size) return rows;
      // Replacing a still-open error extends the same recovery. It is
      // different from losing a completed child in an outer unwind.
      if (step.repair.carry) return rows.filter(row => !lost.has(row.node));
      return rows.map(row => lost.has(row.node) ? {...row, removed: i} : row);
    }
    if (step.phase === "insert") return [...rows, {node: step.repair.node}];
    if (step.phase === "absorb") {
      return rows.map(row => row.node === prev.repair.node ? {node: step.repair.node} : row);
    }
    return rows;
  }

  // Show the current stack roots, the productions that consumed error
  // and their immediate operands. Dotted edges mark skipped ancestors.
  function paths(node) {
    const children = node.children ?? [];
    if (children.some(child => child.binding)) return children;
    const parents = [];
    function visit(child) {
      if (!bindings(child).length) return;
      if (child.children?.some(n => n.binding)) parents.push(child);
      else child.children?.forEach(visit);
    }
    children.forEach(visit);
    return parents;
  }

  function prepare(data, source, examples = []) {
    data.attempts = [];
    data.decisions = [];
    data.results = [];
    const preset = !data.level && examples.find(sample =>
      sample.grammar === source && sample.input === data.chars.join(""));
    data.actionExample = Boolean(preset?.nativeReject);
    data.native = preset?.native;
    data.jsonDiagnostics = preset?.jsonDiagnostics;
    data.branches.forEach((branch, n) => {
      if (branch.accepted) branch.result = data.results.push(n);
    });
    // Associate saved stacks with their decision, even if their labels or
    // entire trees are identical. An ordinary shift can cancel all holds.
    for (const [i, step] of data.steps.entries()) {
      if (step.type !== "decision") continue;
      data.decisions.push(i);
      step.group = i;
      step.sources.forEach((at, rank) => {
        data.steps[at].group = i;
        data.steps[at].savedRank = rank;
      });
    }
    for (const [i, step] of data.steps.entries()) {
      const prev = data.steps[previous(step, i)];
      const before = prev?.repair;
      let frame = before;
      if (step.type === "candidate" || step.phase === "detect") {
        const attempt = {at: i, pos: step.pos, events: [], rank: step.rank, decision: step.decision};
        data.attempts.push(attempt);
        frame = {open: true, ghosts: [], ...(before?.open ? before : {}), attempt};
      } else if (step.type === "restore" && before?.open) {
        // A nested choice (including a choice on error) shares only the
        // already visited portion of the preceding attempt's navigation.
        const attempt = {...before.attempt, at: i, alternate: true,
          events: before.attempt.events.filter(e => e.at <= step.fork)};
        data.attempts.push(attempt);
        frame = {...before, attempt};
      } else if (step.phase === "deferred" || (step.phase === "hold" && step.group == null)) {
        const survivor = data.contexts[step.pos + 1]?.steps.find(at =>
          at > i && data.steps[at].type === "shift");
        step.survivor = survivor;
        data.branches[step.branch].deferred = i;
        if (survivor === undefined) data.branches[step.branch].limited = true;
      } else if (step.phase === "unwind") {
        const lost = step.discarded ?? [];
        const carry = lost.length === 1 && lost[0] === before.node;
        frame = {...before, carry, node: undefined, unwind: i, from: lost[0]?.from ?? step.pos,
          boundary: carry ? before.boundary : step.pos, ghosts: carry ? before.ghosts : lost};
      } else if (step.phase === "insert" || step.phase === "absorb") {
        frame = {...before, node: step.stack.at(-1)};
      } else if (step.type === "shift" && before?.open) {
        step.resume = true;
        frame = {...before, open: false, resumed: step.pos - 1};
      }
      step.repair = frame;
      step.ranges = history(prev, step, i);
      if (frame && (step.resume || ["detect", "unwind", "insert", "retry", "absorb", "missing"].includes(step.phase)))
        frame.attempt.events.push({at: i, phase: step.phase || "resume"});
    }
    data.blocked = data.steps.findIndex(s => s.phase === "deferred" || (s.phase === "hold" && s.group == null));
    data.multi = data.decisions.length > 0 || data.steps.some(s => s.on_error != null);
    data.canFocus = data.attempts.length > 0 && data.nodes.some(node => node.depth > 3 && bindings(node).length);
    return data;
  }
  const range = item => item.from + ".." + item.to;
  const excerpt = (from, to) => trace.chars.slice(from, to).map(visible).join(trace.mode === "tokens" ? " " : "");
  const short = text => [...text].length > 26 ? [...text].slice(0, 25).join("") + "…" : text;

  function describe(step) {
    const {phase, pos, repair, expected} = step;
    const want = expected.map(expectedLabel).join(", ");
    if (step.type === "decision") return ["All blocked", "No path can shift " + token() + ". Try " +
      step.sources.length + (step.sources.length === 1 ? " saved stack." : " saved stacks in DFS order.")];
    if (step.type === "candidate") return ["Candidate " + (step.rank + 1), "Restore the stack saved at step " +
      (step.source + 1) + ". Find the nearest recovery point."];
    if (phase === "hold") return ["NoAction", step.survivor != null
      ? "Branch " + (trace.steps[step.survivor].branch + 1) + " can shift " + token() + ". Skip recovery."
      : "Save this stack at token " + pos + " before trying recovery."];
    if (phase === "past") return ["Replay failed", "This path stopped before the current feed. Discard it without a new recovery."];
    if (step.resume) return ["Resume", "Shift " + token(pos - 1) + " normally. The error range stays at " + range(repair.node) + "."];
    switch (phase) {
      case "detect": return ["NoAction", "Unexpected " + token() + " at token " + pos + ". " +
        (want ? "Expected " + want + "." : "No ordinary token can shift here.")];
      case "unwind": {
        const lost = step.discarded ?? [];
        const symbols = lost.map(n => n.children ? n.label : "'" + visible(n.label) + "'");
        const popped = symbols.length > 3 ? symbols.length + " stack entries" : symbols.join(" and ");
        const dropped = step.ranges.filter(row => row.removed === index);
        if (dropped.length) {
          const what = dropped.length === 1 ? "the earlier error " + range(dropped[0].node)
            : dropped.length + " earlier errors";
          return ["Unwind", "Pop " + popped + ". Discard " + what + "."];
        }
        const action = !lost.length ? "Keep the stack" : repair.carry
          ? "Pop the previous error and keep its range" : "Pop " + popped;
        return ["Unwind", action + ". State " + step.state + " can reach an error shift."];
      }
      case "insert": return ["Shift error", "Push a synthetic symbol at " + range(repair.node) + ". Keep " + token() + " as lookahead."];
      case "retry": return ["Retry", "Try the same " + token() + " at token " + pos + " on the new stack."];
      case "absorb": return ["Absorb", "Still no action for " + token(pos - 1) + ". Extend @error to " + range(repair.node) + "."];
      case "missing": return ["No target", "No stack prefix can shift error. Keep the original stack."];
      case "deferred": return ["Blocked", step.survivor == null
        ? "Merge actions can change the recovery candidates. This replay skips them."
        : "Branch " + (trace.steps[step.survivor].branch + 1) + " can shift " + token() + ". Skip recovery."];
    }
    if (step.type === "reject") {
      const branch = trace.branches[step.branch];
      if (branch.limited) return ["Unresolved", "This grammar uses merge actions. The generated parser may continue."];
      if (trace.steps[index - 1]?.phase === "past") return ["Discard", "A buffered token blocked this path before the active feed."];
      if (branch.deferred != null) return ["Branch failed", "Another path shifts " + token() + " without recovery."];
      if (pos === trace.chars.length) return ["Reject", "Unexpected EOF. EOF cannot start recovery." + (want ? " Expected " + want + "." : "")];
      if (trace.steps[index - 1]?.phase === "missing") return ["Reject", "Unexpected " + token() + ". No stack prefix can shift error."];
    }
    if (step.type === "accept" && repair?.node) {
      if (trace.multi) {
        const n = trace.branches[step.branch].result;
        return ["Result " + n + " of " + trace.results.length,
          n < trace.results.length ? "Accepted. Another result follows in DFS order." : "Accepted. This is the last syntax result."];
      }
      if (step.ranges.length > 1) {
        const live = step.ranges.filter(row => row.removed == null).length;
        const lost = step.ranges.length - live;
        if (lost === 1 && live === 1) {
          const previous = step.ranges.find(row => row.removed != null);
          return ["Accept", "Outer recovery discarded " + range(previous.node) + ". Only " + range(repair.node) + " remains."];
        }
        return ["Accept", live + (live === 1 ? " error range remains" : " error ranges remain") + " in the tree." +
          (lost ? " Recovery discarded " + lost + " earlier " + (lost === 1 ? "range." : "ranges.") : "")];
      }
      const first = trace.attempts[0].pos;
      return ["Accept", "First blocked at " + token(first) + " (token " + first + "). " +
        (repair.resumed != null ? "Resumed on " + token(repair.resumed) + "." : "Accepted at EOF after recovery.")];
    }
    if (step.type === "accept" && trace.actionExample)
      return ["Recorded Rust result", "The generated parser rejected this input because its Rust action returned Err."];
  }

  function cohort(step) {
    const bar = $("cohort");
    const decision = step.group ?? step.repair?.attempt.decision ?? trace.decisions[0];
    bar.hidden = decision == null;
    if (bar.hidden) return;
    const group = trace.steps[decision];
    const selected = step.savedRank ?? step.repair?.attempt.rank;
    if (bar.group !== group) {
      bar.group = group;
      bar.replaceChildren(element("strong", "", "Token " + group.pos + " · " + token(group.pos)));
      group.sources.forEach((source, rank) => {
        const s = trace.steps[source];
        const text = s.stack.map(n => visible(n.label)).join(" ") || "∅";
        const button = element("button", "held");
        button.append(String(rank + 1), element("code", "", short(text)));
        button.title = "Saved stack at step " + (source + 1) + " · " + text;
        button.onclick = () => jumpTo(source);
        bar.append(button);
      });
      const gate = element("button", "gate", "All blocked");
      gate.onclick = () => jumpTo(decision);
      bar.append("→", gate);
      if (trace.native) {
        const values = element("span", "native", "Recorded Rust result");
        values.title = "Recorded parse_all results for this exact example. Rust is disabled in the browser.";
        values.append(element("code", "", trace.native.map(v => v.length === 1 ? "'" + v + "'" : v).join("  ·  ")));
        bar.append(values);
      }
    }
    [...bar.querySelectorAll(".held")].forEach((button, n) => button.setAttribute("aria-pressed", n === selected));
    bar.querySelector(".gate").setAttribute("aria-pressed", index === decision);
  }
  function setup() {
    $("focusErrors").hidden = !trace.canFocus;
    $("focusErrors").setAttribute("aria-pressed", !!trace.jsonDiagnostics);
    const picker = $("attempt");
    $("stages").replaceChildren();
    $("stages").attempt = null;
    picker.replaceChildren();
    const positions = $("positions");
    positions.replaceChildren();
    positions.hidden = trace.attempts.length > 3;
    $("attemptPicker").hidden = !positions.hidden;
    const label = (attempt, i) => attempt.rank != null ?
      "Candidate " + (attempt.rank + 1) : "Token " + attempt.pos;
    const caption = (attempt, i) => trace.multi && trace.attempts.length > 1 ?
      "Path " + (i + 1) + " · " + (attempt.rank == null ? "Token " + attempt.pos : "C" + (attempt.rank + 1) + " · Token " + attempt.pos) :
      label(attempt, i) + " · " + token(attempt.pos);
    if (!positions.hidden) for (const [i, attempt] of trace.attempts.entries()) {
      const {at, pos} = attempt;
      const button = element("button", "", trace.multi && attempt.rank == null ? "Path " + (i + 1) : label(attempt, i));
      if (!trace.multi) button.append(element("code", "", short(token(pos))));
      button.title = caption(attempt, i);
      button.onclick = () => jumpTo(at);
      positions.append(button);
    }
    trace.attempts.forEach((attempt, i) =>
      picker.add(new Option(caption(attempt, i), attempt.at)));
    picker.disabled = trace.attempts.length < 2;
    $("recovery").hidden = !trace.attempts.length;
    picker.onchange = () => jumpTo(Number(picker.value));
  }

  function stages(step) {
    cohort(step);
    const attempt = step.group != null
      ? trace.attempts.find(a => a.decision === step.group && a.rank === (step.savedRank ?? 0))
      : step.repair?.attempt ?? trace.attempts[0];
    if (!attempt) return;
    $("attempt").value = attempt.at;
    for (const [i, button] of [...$("positions").children].entries())
      button.setAttribute("aria-pressed", trace.attempts[i] === attempt);
    const list = $("stages");
    if (list.attempt !== attempt) {
      list.attempt = attempt;
      list.replaceChildren();
      for (const {at, phase} of attempt.events) {
        const button = element("button", phase, names[phase]);
        button.title = "Go to step " + (at + 1);
        button.onclick = () => jumpTo(at);
        list.append(button);
      }
    }
    for (const [n, button] of [...list.children].entries()) {
      const {at} = attempt.events[n];
      button.classList.toggle("done", at < index);
      if (at === index) {
        button.setAttribute("aria-current", "step");
        list.scrollLeft = button.offsetLeft + button.offsetWidth / 2 - list.clientWidth / 2;
      } else button.removeAttribute("aria-current");
    }
  }

  function stack(step) {
    if (!step.repair && step.group == null && step.phase !== "hold") return false;
    const bar = $("stackChange");
    bar.hidden = false;
    bar.replaceChildren("Stack");
    if (!step.stack.length) bar.append("∅");
    for (const n of step.stack) {
      const chip = element("code", n.binding ? "synthetic" : n.children ? "" : "leaf", visible(n.label) + "@" + n.state);
      chip.title = "State " + n.state + " · Tokens " + range(n);
      bar.append(chip);
    }
    bar.scrollLeft = bar.scrollWidth;
    return true;
  }

  function rangeBar(step) {
    const bar = $("ranges");
    const recorded = step.type === "accept" && trace.jsonDiagnostics;
    bar.hidden = !recorded && step.ranges.length < 2 && !step.ranges.some(row => row.removed != null) &&
      !(step.ranges.length && (trace.jsonDiagnostics || step.phase === "detect" && !step.repair?.node));
    if (bar.hidden) {
      bar.replaceChildren();
      return;
    }
    bar.replaceChildren(element("strong", "", "Error ranges"));
    for (const {node, removed} of step.ranges) {
      const lost = removed != null;
      const label = lost ? "Discarded at step " + (removed + 1) : step.type === "accept" ? "In tree" : "On stack";
      const button = element("button", lost ? "removed" : "kept");
      button.append(element("code", "", range(node)), label);
      const at = lost ? removed : node.step;
      button.title = (lost ? "See the outer unwind" : "See this range form") + " at step " + (at + 1);
      if (at === index) button.setAttribute("aria-current", "step");
      button.onclick = () => jumpTo(at);
      bar.append(button);
    }
    if (recorded) {
      const native = element("span", "observed", "Recorded JSON result");
      native.title = "Diagnostics from the repository test for this exact input. Rust actions are off here.";
      native.append(element("code", "", "[" + recorded.join(", ") + "]"));
      bar.append(native);
    }
  }

  function coverage(step) {
    rangeBar(step);
    const panel = $("coverage"), frame = step.repair;
    panel.replaceChildren();
    panel.hidden = false;
    if (trace.recovery_unavailable && step.type === "reject") {
      const retry = element("button", "", "Use the none table");
      retry.onclick = () => {
        treeLevel.value = "none";
        run();
      };
      panel.append(element("strong", "", "Recovery off"), "Optimized traces skip panic recovery.", retry);
    } else if (step.type === "decision" || step.phase === "hold" && step.group != null) {
      const group = trace.steps[step.group];
      panel.append(element("strong", "", "NoAction"), "Token " + group.pos + " · " +
        (step.type === "decision" ? "All alternatives exhausted" : "Stack saved without unwinding"));
    } else if (trace.actionExample) {
      panel.append(element("strong", "", "Rust actions off"), "Err rejects a branch. Only NoAction can trigger recovery.");
    } else if (trace.blocked >= 0 && (!frame || step.phase === "deferred" || step.type === "reject")) {
      const target = trace.branches[step.branch].deferred ?? trace.blocked;
      const blocked = trace.steps[target], at = blocked.survivor;
      const link = element("button", "", "Blocked at " + token(blocked.pos));
      link.onclick = () => jumpTo(target);
      panel.append(link);
      if (at == null) panel.append("Recovery with merge actions is outside this syntax replay.");
      else {
        const next = element("button", "survives", "Branch " + (trace.steps[at].branch + 1) + " shifts " + token(blocked.pos));
        next.onclick = () => jumpTo(at);
        panel.append("→", next, "No recovery needed.");
      }
    } else if (!trace.attempts.length) {
      panel.hidden = true;
    } else if (frame?.node) {
      const {node, boundary, resumed} = frame;
      const link = element("button", "binding");
      link.append("@error", element("code", "", range(node)));
      link.title = "Token range · Jump to the last update at step " + (node.step + 1);
      link.onclick = () => jumpTo(node.step);
      panel.append(link);
      const text = excerpt(node.from, node.to);
      const matched = element("code", "excerpt", text ? short(text) : "ε");
      matched.title = text || "Empty insertion";
      panel.append(matched);
      if (!text) panel.append("Insertion point");
      function part(kind, label, from, to) {
        if (to <= from) return;
        const item = element("span", kind, label);
        item.append(element("code", "", short(excerpt(from, to))));
        panel.append(item);
      }
      part("popped", "Popped", node.from, boundary);
      part("absorbed", "Absorbed", boundary, node.to);
      if (resumed != null) part("resumed", "Resumed on", resumed, resumed + 1);
    } else if (frame?.from != null) {
      const node = {from: frame.from, to: step.pos};
      panel.append(element("strong", "", "Pending range"), element("code", "", range(node)),
        element("code", "excerpt", short(excerpt(node.from, node.to)) || "ε"), "Input position unchanged");
    } else {
      panel.append(element("strong", "", "Lookahead"), element("code", "", token(step.pos)),
        element("span", "", "Token " + step.pos + " · " +
          (step.phase === "missing" || step.type === "reject" ? "No recovery point" : "Waiting for a recovery point")));
    }
  }

  function markToken(chip, i, step) {
    const frame = step.repair;
    const covered = frame?.node ?? (frame?.from != null ? {from: frame.from, to: step.pos} : undefined);
    const discarded = covered && i >= covered.from && i < covered.to;
    const earlier = step.ranges.find(({node}) => node !== frame?.node && i >= node.from && i < node.to);
    const role = discarded ? (i < frame.boundary ? "popped" : "absorbed")
      : i === frame?.resumed ? "resumed"
      : earlier && earlier.removed == null ? "retained"
      : i === step.pos && (["detect", "retry", "unwind", "insert", "missing", "deferred", "hold", "past"].includes(step.phase) ||
        step.type === "candidate" || step.type === "decision") ? "blocked" : "";
    chip.dataset.role = role;
    chip.classList.toggle("priorError", earlier?.removed != null);
    if (!chip.dataset.label) chip.dataset.label = chip.title;
    chip.title = chip.dataset.label + (role ? " · " + (role === "blocked" ? "Current lookahead" : role) : "");
    if (earlier) chip.title += " · " + (earlier.removed == null ? "In tree " : "Discarded error ") + range(earlier.node);
    chip.setAttribute("aria-label", chip.title);
  }

  return {prepare, range, paths, bindings, setup, stages, stack, coverage, markToken, describe};
})();
if (typeof module !== "undefined") module.exports = Recovery;
