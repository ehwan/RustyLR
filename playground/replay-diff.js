"use strict";

const ReplayDiff = (() => {
  // Presentation is an alignment with holds. Search and termination are
  // ordered streams in their own right, independent of intervening reductions.
  const action = new Set(["Shift", "Reduce", "Fold"]);
  const search = new Set(["Fork", "Restore", "Prune"]);
  const outcome = new Set(["Accept", "Reject"]);

  // Match the longest common subsequence before pairing substitutions.
  // A lone insertion must not make every later decision look different.
  // At most 2048 events per side, one byte per pair and two score rows.
  function align(a, b) {
    const width = b.length, moves = new Uint8Array(a.length * width);
    let below = new Uint32Array(width + 1), row = below.slice();
    const exact = a.length + b.length + 1;
    for (let i = a.length - 1; i >= 0; --i) {
      for (let j = width - 1; j >= 0; --j) {
        const weight = a[i].key === b[j].key ? exact : a[i].op.kind === b[j].op.kind ? 2 : 1;
        const both = below[j + 1] + weight;
        row[j] = Math.max(both, below[j], row[j + 1]);
        moves[i * width + j] = row[j] === both ? 3 : row[j] === below[j] ? 1 : 2;
      }
      [below, row] = [row, below];
    }
    const pairs = [];
    let i = 0, j = 0;
    while (i < a.length || j < width) {
      const move = i === a.length ? 2 : j === width ? 1 : moves[i * width + j];
      pairs.push([move & 1 ? a[i++] : null, move & 2 ? b[j++] : null]);
    }
    return pairs;
  }

  function compare(data) {
    const tracks = [data.before, data.after], actions = [], visits = [[],[]], ends = [[],[]];
    for (const [frame, pair] of data.frames.entries()) {
      const ops = pair.map((at, side) => {
        if (data.frames[frame-1]?.[side] === at) return null;
        const op = tracks[side].steps[at];
        if (search.has(op.kind)) {
          const key = [op.kind, op.pos, op.checkpoints, op.blocked_at, op.kind === "Fork" ? op.detail : ""];
          visits[side].push({frame, op, key:key.join(".")});
        }
        if (outcome.has(op.kind)) ends[side].push({frame, op, key:op.kind + "." + op.pos});
        return op;
      });
      const [a,b] = ops;
      if (!ops.some(op => action.has(op?.kind))) continue;
      const reason = !a || !b ? tracks[a ? 0 : 1].level + " advances alone" :
        a.kind !== b.kind ? "Different actions" :
        a.pos !== b.pos ? "Different input positions" :
        a.detail !== b.detail ? "Different action labels" : "";
      if (reason) actions.push({reason, frames:[frame,frame]});
    }
    // A Restore detail includes its local step number and a Prune can
    // mention its local shift target. Neither identifies a path across builds.
    function ordered([a,b]) {
      const changes = [];
      for (const [left, right] of align(a, b)) {
        const l = left?.op, r = right?.op;
        const reason = !l || !r ? "Unpaired " + (l ?? r).kind + " on " + tracks[l ? 0 : 1].level :
          l.kind !== r.kind ? l.kind + " / " + r.kind :
          l.pos !== r.pos ? "Different " + l.kind + " positions" :
          l.kind === "Fork" && l.detail !== r.detail ? "Different choice counts" :
          l.blocked_at !== r.blocked_at ? "Different blocking positions" :
          search.has(l.kind) && l.checkpoints !== r.checkpoints ? "Different checkpoint counts" : "";
        if (reason) changes.push({reason, frames:[left?.frame, right?.frame]});
      }
      return changes;
    }
    return {actions, search:ordered(visits), outcomes:ordered(ends)};
  }

  function sameWalk(trace, start, track, n) {
    if (!trace?.steps[n] || trace.start !== start || (trace.level ?? "none") !== track.level ||
        trace.steps.length !== track.steps.length) return false;
    // This is the same build. The tree retains the tokens inside a folded
    // shift, so its arena indices differ even when both stacks agree.
    return trace.steps.every((step, i) => {
      const op = track.steps[i];
      return step.pos === op.pos && step.branch === op.branch && step.state === op.state &&
        step.type === op.kind.toLowerCase() && step.checkpoints === op.checkpoints &&
        (step.fold ?? null) === op.fold && String(step.chain ?? "") === String(op.chain ?? "") &&
        step.stack.length === op.stack.length && step.stack.every((node, k) =>
          (node.stackLabel ?? node.label) === track.symbols[op.stack[k]]) &&
        (step.type !== "reduce" || step.rule.lhs + " → " + (step.rule.rhs.join(" ") || "ε") === op.detail);
    });
  }

  function matches(trace, start, track, n) {
    return trace?.recovery === false && sameWalk(trace, start, track, n);
  }

  function setup(data) {
    const diff = compare(data);
    const categories = $("replayCompare"), panel = $("changeDetails");
    const text = $("changeLabel"), targets = $("changeTargets");
    const prev = $("changePrev"), next = $("changeNext");
    const labels = {actions:"Actions", search:"Search events", outcomes:"Outcomes"};
    const equal = {actions:"Labels match", search:"No events", outcomes:"Both reject"};
    if (data.before.steps.some(op => search.has(op.kind))) equal.search = "Pattern matches";
    if (data.before.accepted) equal.outcomes = data.before.accepted + " accepted each";
    categories.replaceChildren();
    panel.hidden = true;
    let selected, at;
    function choose(group, n) {
      selected = group;
      at = n;
      for (const button of categories.querySelectorAll("button"))
        button.setAttribute("aria-pressed", button.dataset.group === group);
      const changes = diff[group], {reason, frames} = changes[n];
      const first = Math.min(...frames.filter(f => f != null));
      panel.hidden = false;
      const focus = document.activeElement;
      prev.disabled = n === 0;
      next.disabled = n === changes.length - 1;
      text.textContent = (n+1) + " / " + changes.length + " · " + reason;
      targets.replaceChildren();
      const sides = frames[0] === frames[1] ? [""] : [data.before.level, data.after.level];
      for (const [side, name] of sides.entries()) {
        const f = frames[side];
        if (f == null) targets.append(element("span", "", name + " · No event"));
        else {
          const button = element("button", "", (name ? name + " · " : "") + "Frame " + (f + 1));
          button.dataset.at = f;
          button.onclick = () => seekReplay(f);
          targets.append(button);
        }
      }
      seekReplay(first);
      const action = $("replayTracks").querySelector("article:last-child .operation");
      if (action.getBoundingClientRect().bottom > $("analysis").getBoundingClientRect().bottom)
        categories.scrollIntoView({block:"start"});
      if (focus === next && next.disabled) prev.focus();
      if (focus === prev && prev.disabled) next.focus();
    }
    for (const [group, name] of Object.entries(labels)) {
      const changes = diff[group];
      const item = element(changes.length ? "button" : "div");
      item.append(element("strong", "", name));
      if (changes.length) {
        const first = Math.min(...changes[0].frames.filter(f => f != null)) + 1;
        item.id = "compare" + group[0].toUpperCase() + group.slice(1);
        item.dataset.group = group;
        item.setAttribute("aria-pressed", "false");
        item.setAttribute("aria-controls", panel.id);
        item.title = "Jump to the first difference";
        item.append(element("span", "", "Frame " + first + " →"));
        item.onclick = () => choose(group, 0);
      } else item.append(element("span", "", equal[group]));
      categories.append(item);
    }
    prev.onclick = () => choose(selected, at - 1);
    next.onclick = () => choose(selected, at + 1);
    $("changeClose").onclick = () => {
      panel.hidden = true;
      const active = categories.querySelector("[aria-pressed=true]");
      active?.setAttribute("aria-pressed","false");
      active?.focus();
    };
  }

  function mark(at) {
    if ($("changeDetails").hidden) return;
    for (const item of $("changeTargets").querySelectorAll("button")) {
      if (+item.dataset.at === at) item.setAttribute("aria-current", "step");
      else item.removeAttribute("aria-current");
    }
  }

  return {compare, setup, mark, matches, sameWalk};
})();
if (typeof module !== "undefined") module.exports = ReplayDiff;
