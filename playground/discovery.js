"use strict";

const Discovery = (() => {
  // Goals deliberately overlap. Keep the original group and path visible so
  // that examples with similar names remain distinguishable.
  const filters = ["All", "Ambiguity", "Backtracking", "Bindings", "Recovery", "Diagnostics", "Optimization", "My files", "Edited"];
  function goals({id = "", file}) {
    if (file) return ["My files"];
    const result = [];
    if (/arithmetic|three-readings|ambig|dangling_else|bindings\/(3|nullable)$|diagnostics\/(three|grouped|multiple)/.test(id))
      result.push("Ambiguity");
    if (/backtracking|bindings\/3$|diagnostics\/(multiple|order|stack|targets)|recovery\/(duplicates|nested|survivor|ordered)/.test(id))
      result.push("Backtracking");
    if (id.startsWith("bindings/")) result.push("Bindings");
    if (id.includes("recovery")) result.push("Recovery");
    if (id.startsWith("diagnostics/")) result.push("Diagnostics");
    if (/list-fold|precedence|backtracking|repetition_stress|deep_reduce_chain/.test(id)) result.push("Optimization");
    return result;
  }
  function matches(row, term, goal) {
    const tags = goals(row);
    if (row.edited) tags.push("Edited");
    if (goal !== "All" && !tags.includes(goal)) return false;
    const text = [row.name, row.group, row.path, row.id, row.file, ...tags].join(" ").toLowerCase();
    return term.trim().toLowerCase().split(/\s+/).every(part => text.includes(part));
  }

  function library() {
    stop();
    const dialog = $("samples"), query = $("sampleQuery"), list = $("sampleRows");
    const options = $("sampleGoals");
    let filter = "All";
    const documents = entries.map((entry, index) => {
      const name = examplePicker.options[index].text;
      const draft = entry === active ? GrammarEditor.draft() : entry.draft;
      const edited = !!draft && GrammarEditor.modified(entry, draft);
      return {...entry, name, index, edited};
    });
    function draw() {
      for (const button of options.children)
        button.setAttribute("aria-pressed", button.textContent === filter);
      list.replaceChildren();
      let hidden = 0;
      for (const doc of documents) {
        if (!matches(doc, query.value, filter)) {
          if (doc.edited) hidden++;
          continue;
        }
        const button = element("button", "");
        button.append(element("span", "", doc.name), element("small", "", doc.group ?? "My files"));
        if (doc.edited) button.firstChild.append(element("em", "", "Edited"));
        if (doc.path) button.title = doc.path;
        if (doc.index === examplePicker.selectedIndex) button.setAttribute("aria-current", "true");
        button.tabIndex = list.childElementCount ? -1 : 0;
        button.onclick = () => {
          dialog.close();
          if (examplePicker.selectedIndex !== doc.index) {
            // Reuse the native select's draft lifecycle, including duplicate
            // filenames. Selecting the same entry leaves playback untouched.
            examplePicker.selectedIndex = doc.index;
            examplePicker.dispatchEvent(new Event("change"));
          }
          examplePicker.focus({preventScroll:true});
        };
        list.append(button);
      }
      const count = list.childElementCount;
      $("sampleCount").textContent = (count ? count + (count === 1 ? " match" : " matches") : "No matches") +
        (hidden ? " · " + hidden + (hidden === 1 ? " edit hidden" : " edits hidden") : "");
      $("clearQuery").hidden = !query.value && filter === "All";
      list.scrollTop = 0;
    }
    options.replaceChildren();
    for (const label of filters) {
      if (label === "My files" && !documents.some(doc => doc.file)) continue;
      if (label === "Edited" && !documents.some(doc => doc.edited)) continue;
      const button = element("button", "", label);
      button.onclick = () => {
        filter = label;
        draw();
      };
      options.append(button);
    }
    query.value = "";
    query.oninput = draw;
    function focusRow(next) {
      if (!next) return;
      if (next !== query) {
        list.querySelector("[tabindex='0']").tabIndex = -1;
        next.tabIndex = 0;
      }
      next.focus();
    }
    query.onkeydown = event => {
      if (event.isComposing || !["ArrowDown", "Enter"].includes(event.key)) return;
      event.preventDefault();
      if (event.key === "ArrowDown") focusRow(list.firstElementChild);
      else if (query.value.trim() || filter !== "All") list.firstElementChild?.click();
    };
    list.onkeydown = event => {
      const row = event.target;
      const next = {ArrowUp:row.previousElementSibling ?? query, ArrowDown:row.nextElementSibling,
        Home:list.firstElementChild, End:list.lastElementChild}[event.key];
      if (!next) return;
      event.preventDefault();
      focusRow(next);
    };
    $("clearQuery").onclick = () => {
      filter = "All";
      query.value = "";
      draw();
      query.focus();
    };
    draw();
    dialog.showModal();
    query.focus();
  }

  // Base instructions on the visible result. An edited example or an
  // imported file may have little left in common with its original preset.
  function suggestion() {
    if (!trace) {
      const issue = document.querySelector(".problem button");
      if (issue) return [document.querySelector(".problem p").textContent, issue.textContent, () => issue.click()];
      return ["Run the current grammar and input to explore individual steps. Rust actions stay off.",
        "Run parser", () => $("run").click()];
    }
    if (trace.attempts.length) {
      const first = trace.attempts[0];
      return ["Go to the first blocked token and follow the recovery attempt. Dashed nodes were removed from the stack.",
        "Show first error", () => {
          if ($("recoveryPanel").hidden) $("recoveryToggle").click();
          jumpTo(first.at);
        }];
    }
    if (trace.comparison) {
      const target = trace.comparison.pos;
      return ["Compare the stacks just before " + token(target) + " at position " + target +
        ". The badge above the tree covers all branches. Each card reports one outcome.",
        "Show the split", () => $("jump").firstElementChild.click()];
    }
    if (trace.branches.every(b => !b.accepted)) return [
      "Compare the current lookahead with what this stack expects. In Context, check which other paths reached the same input position.",
      "Inspect context", () => {
        if (!statePanel.open) $("stateButton").click();
        else $("contextSize").focus();
      }];
    if (!$("comparePaths").hidden && !$("branchPanel").hidden)
      return ["Choose two branches to find their first different action. Continue stepping through the full search with the slider.",
        "Compare branches", () => $("comparePaths").click()];
    if (Inspector.open()) return [
      "Select a nonterminal, then select a binding to pin its text in the grammar, tree and input. The step button jumps to its creation.",
      "Inspect bindings", () => {
        const to = $("bindRows").querySelector("button") ?? $("bindingToggle");
        to.focus();
      }];
    if (trace.branches.length === 2 && trace.branches.every(b => b.accepted) && !$("branchMeta").hidden) {
      const next = (tokenRoute?.branch ?? trace.steps[index].branch) ? 0 : 1;
      const explanation = active?.id === "guided/arithmetic" && !GrammarEditor.modified(active, GrammarEditor.draft())
        ? "Branch 1 groups the addition first. Branch 2 groups the multiplication first."
        : "Each branch uses the same grammar and input. Switch trees to compare the grouping.";
      return [explanation +
        ($("precedence").hidden ? "" : " Edit precedence changes the grammar."),
        "Show branch " + (next + 1), () => {
          const button = $("paths").children[next];
          button.click();
          button.focus();
        }];
    }
    if (active?.id?.startsWith("diagnostics/"))
      return ["Analyze the grammar to see diagnostics even for states the current input did not visit.",
        "Analyze grammar", () => $("analyze").click()];
    if (active?.id === "guided/list-fold")
      return ["Compare this input on two tables to see whether a shift also builds the list.",
        "Open input replay", () => showAnalysis(true, true)];
    if (["json", "guided/parentheses"].includes(active?.id))
      return ["Follow a rule to see where it can recurse. Switch between the railroad diagram and dependency graph without losing the selected rule.",
        "Open diagrams", () => $("diagram").click()];
    return ["Follow a token to its shift or select a node to revisit its creation. Open the trace navigator to jump to an event.",
      "Explore the trace", () => $("step").click()];
  }

  function guide(inputHelp) {
    stop();
    const dialog = $("guide"), current = revision, result = trace;
    $("guideName").textContent = examplePicker.selectedOptions[0]?.text ?? "Current grammar";
    const [hint, title, action] = suggestion();
    $("guideHint").textContent = hint;
    $("guideDo").textContent = title;
    $("guideDo").onclick = () => {
      dialog.close();
      if (current === revision && result === trace) action();
      else guide(inputHelp);
    };
    $("guideSamples").onclick = () => {
      dialog.close();
      library();
    };
    for (const topic of dialog.querySelectorAll("details")) topic.open = inputHelp && topic === $("syntax");
    dialog.showModal();
    dialog.scrollTop = 0;
    if (inputHelp) $("syntax").querySelector("summary").focus();
  }

  function files() {
    const mobile = matchMedia("(max-width: 780px)");
    const button = $("filesToggle"), actions = $("fileActions");
    const nav = button.parentElement, share = nav.querySelector(".shareView"), link = nav.querySelector("a");
    actions.addEventListener("click", () => {
      if (mobile.matches) button.focus({preventScroll:true});
    }, true);
    function collapse() {
      const restore = actions.contains(document.activeElement);
      button.setAttribute("aria-expanded", "false");
      if (restore && mobile.matches) button.focus({preventScroll:true});
    }
    function layout() {
      collapse();
      if (mobile.matches) {
        actions.append(share);
        if (link) actions.append(link);
      } else {
        $("help").before(share);
        if (link) nav.append(link);
      }
    }
    button.onclick = () => button.setAttribute("aria-expanded", button.getAttribute("aria-expanded") !== "true");
    actions.addEventListener("click", collapse);
    document.addEventListener("keydown", event => {
      if (event.key === "Escape" && button.getAttribute("aria-expanded") === "true") collapse();
    });
    for (const type of ["focusin", "pointerdown"]) document.addEventListener(type, event => {
      if (button.getAttribute("aria-expanded") === "true" &&
          !button.contains(event.target) && !actions.contains(event.target)) collapse();
    });
    mobile.onchange = layout;
    layout();
  }

  function setup() {
    files();
    $("findExamples").onclick = library;
    $("help").onclick = () => guide(false);
    $("subset").onclick = () => guide(true);
  }
  return {setup, matches, goals};
})();
if (typeof module !== "undefined") module.exports = Discovery;
