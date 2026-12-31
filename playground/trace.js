"use strict";

// Work from the recorded DFS steps. A branch may reuse earlier visits and
// its starting restore need not be where the two chosen paths diverged.
const TraceNavigator = (() => {
  const currentBranch = () => tokenRoute?.branch ?? trace.steps[index].branch;

  function visit(target) {
    $("events").close();
    jumpTo(target);
  }

  function eventName(step) {
    const names = { fork:"Split", restore:"Backtrack", detect:"Detect error", hold:"Save stack",
      insert:"Shift error", missing:"No target", deferred:"Blocked", decision:"All blocked" };
    const name = step.resume ? "resume" : step.phase || step.type;
    return names[name] ?? name[0].toUpperCase() + name.slice(1);
  }

  function showEvents() {
    const filter = $("eventFilter").value;
    const state = $("findState").valueAsNumber;
    const fragment = document.createDocumentFragment();
    let count = 0, selected, next;
    trace.steps.forEach((step, at) => {
      const kind = Playground.eventKind(step), pause = breakpoints.has(step.state);
      if (Number.isFinite(state) && step.state !== state) return;
      if (filter === "events" ? !kind && !pause : filter === "break" ? !pause : filter !== "all" && kind !== filter) return;
      const row = element("button", pause ? "stop" : "");
      row.append(element("span", "", "Step " + (at + 1)),
        element("strong", step.type, eventName(step)),
        element("span", "", "Branch " + (step.branch + 1)),
        element("span", "", "State " + step.state),
        element("code", "", token(step.pos)));
      if (pause) row.append(element("small", "", "Breakpoint"));
      if (at === index) {
        row.setAttribute("aria-current", "step");
        selected = row;
      }
      if (at > index && !next) next = row;
      row.onclick = () => visit(at);
      row.tabIndex = -1;
      fragment.append(row);
      count++;
    });
    const list = $("eventRows");
    list.replaceChildren(fragment);
    $("eventCount").textContent = count + " of " + trace.steps.length + " steps";
    if (count) {
      const start = selected ?? next ?? list.lastElementChild;
      start.tabIndex = 0;
      list.scrollTop = start.offsetTop - (list.clientHeight - start.offsetHeight) / 2;
    } else list.append(element("p", "", "No matching steps. Try another state or show all steps."));

    const stops = $("stateStops");
    stops.replaceChildren();
    function toggle(n, remove) {
      const button = element("button", "", (remove ? "State " + n + " ×" : "Pause at state " + n));
      if (remove) button.setAttribute("aria-label", "Remove breakpoint at state " + n);
      button.onclick = () => {
        if (remove) breakpoints.delete(n);
        else breakpoints.add(n);
        markTimeline();
        showStateButton(trace.steps[index].state);
        showEvents();
        $("findState").focus();
      };
      stops.append(button);
    }
    if (breakpoints.size) stops.append("Breakpoints");
    for (const n of [...breakpoints].sort((a, b) => a - b)) toggle(n, true);
    if (!breakpoints.has(state) && trace.steps.some(step => step.state === state)) toggle(state, false);
  }

  function openEvents() {
    stop();
    const end = trace.branches[currentBranch()].end;
    $("stepNumber").value = index + 1;
    $("stepNumber").max = trace.steps.length;
    $("stepCount").textContent = "of " + trace.steps.length;
    $("branchEnd").textContent = "Branch " + (currentBranch() + 1) + " end · " + (end + 1);
    $("branchEnd").onclick = () => visit(end);
    $("traceEnd").onclick = () => visit(trace.steps.length - 1);
    $("eventFilter").value = "events";
    $("findState").value = "";
    $("events").showModal();
    showEvents();
    $("stepNumber").focus();
    $("stepNumber").select();
  }

  const pair = () => [Number($("pairA").value), Number($("pairB").value)];
  function previewPair() {
    const ids = pair();
    const split = Playground.divergence(trace, ...ids);
    const step = split && trace.steps[split.fork];
    $("sharedChoice").textContent = step ?
      "First different choice at split " + step.number + " · Step " + (split.fork + 1) +
        " · Token " + step.pos + " (" + token(step.pos) + ")" :
      "Select two different branches.";
    $("pinPair").disabled = !step;
    ids.forEach((id, i) => {
      const branch = trace.branches[id], end = trace.steps[branch.end];
      const details = $(i ? "pairB" : "pairA").parentElement.nextElementSibling;
      details.replaceChildren();
      if (step) details.append(element("strong", "", choiceLabel(step.actions[split.choices[i]], step)));
      const outcome = element("span", branch.accepted ? "good" : "bad", branch.accepted ? "Accept" : "Reject");
      details.append(element("code", "", end.stack.map(node => grouping(node)).join(" ") || "∅"),
        outcome, " · Step " + (branch.end + 1));
      if (!branch.accepted)
        details.append(element("p", "", "Expected " + (end.expected.map(expectedLabel).join(", ") || "∅") +
          ", saw " + token(end.pos)));
    });
  }

  function openPair() {
    stop();
    const current = currentBranch();
    const ids = trace.pair ?? [current, current === 0 ? 1 : 0];
    for (const [i, select] of [$("pairA"), $("pairB")].entries()) {
      select.replaceChildren(...trace.branches.map(({accepted}, n) =>
        new Option("Branch " + (n + 1) + " · " + (accepted ? "Accept" : "Reject"), String(n))));
      select.value = ids[i];
      select.onchange = previewPair;
    }
    $("allBranches").hidden = !trace.pair;
    previewPair();
    $("branchChooser").showModal();
    $("pairA").focus();
  }

  function choosePair(ids) {
    $("branchChooser").close();
    trace.pair = ids;
    makePaths();
    if (ids) $("paths").firstElementChild.click();
    else showBranch(currentBranch());
    $("comparePaths").focus({ preventScroll: true });
  }

  function setup() {
    $("step").onclick = openEvents;
    $("goToStep").onsubmit = event => {
      event.preventDefault();
      visit($("stepNumber").valueAsNumber - 1);
    };
    $("replayStart").onclick = () => {
      visit(0);
      play();
    };
    $("eventFilter").onchange = showEvents;
    $("findState").oninput = () => {
      $("eventFilter").value = "all";
      showEvents();
    };
    $("eventRows").onkeydown = event => {
      const row = event.target, parent = row.parentElement;
      const target = { ArrowDown: row.nextElementSibling, ArrowUp: row.previousElementSibling,
        Home: parent.firstElementChild, End: parent.lastElementChild }[event.key];
      if (!target) return;
      event.preventDefault();
      row.tabIndex = -1;
      target.tabIndex = 0;
      target.focus();
    };
    $("comparePaths").onclick = openPair;
    $("pinPair").onclick = () => choosePair(pair());
    $("allBranches").onclick = () => choosePair();
    new ResizeObserver(() => { if (trace) markTimeline(); }).observe($("timeline"));
  }
  return { setup };
})();
