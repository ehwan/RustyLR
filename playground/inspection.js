"use strict";

function showContext(step) {
  const prefix = trace.contexts[step.pos];
  const labels = tokens => tokens.map(expectedLabel).join(", ") || "None";
  $("stackSymbols").textContent = step.stack.map(node => visible(node.stackLabel ?? node.label) + "@" + node.state).join(" ") || "Empty";
  $("expected").textContent = labels(step.expected);
  $("prefixLabel").textContent = (trace.blocked >= 0 ? "Traced paths after " : "All paths after ") + step.pos + (step.pos === 1 ? " token" : " tokens");
  $("prefixExpected").textContent = labels(prefix.expected);
  const count = prefix.steps.length;
  $("pathCount").textContent = count + (count === 1 ? " prefix visit" : " prefix visits") +
    (step.restores.length ? " · " + step.restores.length + " pending" : "");
  function visit(at, label, detail) {
    const button = element("button", "");
    button.append(element("span", "", label), element("code", "", detail));
    button.onclick = () => {
      if (statePanel.matches(":modal")) statePanel.close();
      jumpTo(at);
    };
    if (at === index) button.setAttribute("aria-current", "step");
    return button;
  }
  $("arrivals").replaceChildren(...prefix.steps.map(at => {
    const row = trace.steps[at];
    return visit(at, "Branch " + (row.branch + 1) + " · Step " + (at + 1) + " · State " + row.state, labels(row.expected));
  }));
  $("pending").replaceChildren(...step.restores.map(at => {
    const { fork, choice, pos, branch, type, rank, source } = trace.steps[at];
    if (type === "candidate") return visit(at, "Candidate " + (rank + 1) + " · Saved at step " + (source + 1),
      "Token " + pos + " · " + token(pos));
    return visit(at, "Branch " + (branch + 1) + " · Restore step " + (fork + 1) + " · Choice " + (choice + 1),
      "Token " + pos + " · " + token(pos));
  }));
}
const Inspection = (() => {
  // The dock and the expanded view share one dialog. Keep the editor mounted
  // so that its selection, scroll offsets and undo history survive inspection.
  const narrow = matchMedia("(max-width: 780px)");
  const cache = new Map();
  let shownState, generation = 0;

  function recovery(open) {
    $("recoveryToggle").setAttribute("aria-expanded", open);
    $("recoveryPanel").hidden = !open;
  }

  function load() {
    const available = trace.attempts.length || trace.decisions.length || trace.blocked >= 0;
    $("recoveryToggle").hidden = !available;
    recovery(!!available && !Inspector.open());
    $("recoveryPanel").scrollTop = 0;

    const policy = $("parsePolicy");
    if (trace.actionExample) {
      policy.replaceChildren(element("strong", "", "Rust actions off"),
        "Err rejects a branch. Only NoAction can trigger recovery.");
    } else if (trace.recovery === false || trace.recovery_unavailable && trace.branches.some(b => !b.accepted)) {
      const retry = element("button", "", "Try recovery with none");
      retry.onclick = () => {
        treeLevel.value = "none";
        active.recovery = true;
        run();
      };
      policy.replaceChildren(element("strong", "", "Recovery off"), trace.recovery === false ?
        "This trace follows syntax-only steps." : "Optimized traces skip panic recovery.", retry);
    } else return;
    policy.hidden = false;
  }

  function reset() {
    ++generation;
    cache.clear();
    shownState = null;
    statePanel.close();
    $("stateButton").setAttribute("aria-expanded", "false");
    $("recoveryToggle").hidden = $("parsePolicy").hidden = true;
    recovery(false);
  }

  async function items(state) {
    if (!$("contextItems").open || shownState === state) return;
    shownState = state;
    const request = ++generation;
    const details = $("stateDetails");
    if (!cache.has(state)) {
      details.textContent = "Loading LR items…";
      let text;
      try {
        text = await engine().state(grammar.value, state, trace.level);
      } catch (error) {
        if (request === generation) {
          shownState = null;
          details.textContent = error.message + "\nReopen LR items and transitions to retry.";
        }
        return;
      }
      if (request !== generation) return;
      // Keep repeated visits cheap without retaining a dump of every state.
      if (cache.size === 16) cache.delete(cache.keys().next().value);
      cache.set(state, text);
    }
    details.textContent = cache.get(state);
    details.scrollTop = details.scrollLeft = 0;
  }

  function follow(step) {
    if (!statePanel.open) return;
    const { state, checkpoints } = step;
    $("stateTitle").textContent = "Context · State " + state + " · " + (trace.level ?? "none");
    $("stateStep").textContent = "Branch " + ((tokenRoute?.branch ?? step.branch) + 1) +
      " · Step " + (index + 1) + " · Lookahead " + token() + " · " +
      checkpoints + (checkpoints === 1 ? " checkpoint" : " checkpoints");
    showContext(step);
    $("breakpoint").checked = breakpoints.has(state);
    const next = trace.steps.findIndex((row, i) => i > index && row.state === state);
    $("nextVisit").disabled = next < 0;
    $("nextVisit").onclick = () => {
      if (statePanel.matches(":modal")) statePanel.close();
      jumpTo(next);
    };
    items(state);
  }

  function dock() {
    const before = narrow.matches ? $("bindingPanel") : document.querySelector(".viewer");
    before.before(statePanel);
  }

  function display(expanded, resize = false) {
    const position = statePanel.scrollTop;
    if (statePanel.open) statePanel.close();
    $("contextSize").textContent = expanded ? "Pin to tree" : "Expand";
    if (expanded) statePanel.showModal();
    else {
      dock();
      statePanel.show();
    }
    $("stateButton").setAttribute("aria-expanded", "true");
    follow(trace.steps[index]);
    statePanel.scrollTop = resize ? position : 0;
    if (!resize && narrow.matches) statePanel.scrollIntoView({block:"nearest"});
  }

  function setup() {
    // Keep the DOM and tab order aligned. A long result list or inspector
    // should never separate the tree from its playback controls on a phone.
    const controls = document.querySelector(".trace");
    function layout() {
      const focus = document.activeElement;
      if (narrow.matches) $("canvas").after(controls);
      else document.querySelector(".viewer").append(controls);
      if (statePanel.open && !statePanel.matches(":modal")) {
        // Reopening a dialog takes focus, which would pause the trace.
        const position = statePanel.scrollTop;
        dock();
        statePanel.scrollTop = position;
      }
      if (controls.contains(focus) || statePanel.contains(focus)) focus.focus({preventScroll:true});
    }
    layout();
    narrow.onchange = layout;
    $("stateButton").onclick = () => {
      stop();
      if (statePanel.open) return statePanel.close();
      $("precedence").open = false;
      Inspector.setOpen(false);
      recovery(false);
      display(false);
    };
    $("bindingToggle").onclick = () => {
      stop();
      $("precedence").open = false;
      statePanel.close();
      recovery(false);
      Inspector.setOpen(!Inspector.open());
    };
    $("recoveryToggle").onclick = () => {
      stop();
      statePanel.close();
      Inspector.setOpen(false);
      recovery($("recoveryPanel").hidden);
    };
    $("precedence").ontoggle = () => {
      if ($("precedence").open) {
        stop();
        statePanel.close();
        Inspector.setOpen(false);
      }
    };
    $("contextSize").onclick = () => display(!statePanel.matches(":modal"), true);
    $("contextItems").ontoggle = () => {
      if (statePanel.open) items(trace.steps[index].state);
    };
    statePanel.onclose = () => {
      if (statePanel.open) return;
      $("stateButton").setAttribute("aria-expanded", "false");
      if (document.activeElement === document.body && trace) $("stateButton").focus({preventScroll:true});
    };
    statePanel.addEventListener("focusin", () => { if (timer) stop(); });
    document.addEventListener("keydown", event => {
      if (event.key === "Escape" && statePanel.open && !document.querySelector("dialog:modal")) {
        statePanel.close();
        $("stateButton").focus({preventScroll:true});
      }
    });
    $("breakpoint").onchange = event => {
      const state = trace.steps[index].state;
      if (event.target.checked) breakpoints.add(state);
      else breakpoints.delete(state);
      markTimeline();
      showStateButton(state);
    };
  }
  return {setup, reset, load, follow};
})();
