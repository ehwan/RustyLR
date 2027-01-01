"use strict";

const StateExplorer = (() => {
  // Navigation stays inside one (document, table, optimization) tuple.
  // Commit a new shared target and history entry only after a successful read.
  let shown, back = [], exit, origin;
  const label = target => (target.analysis ? "Analysis state " : "Final state ") + target.index;
  const request = () => ({op:"state", index:$("stateNumber").valueAsNumber,
    level:$("stateTable").hidden ? analysisLevel : $("stateLevel").value, analysis:beforeCompression});

  function reset() {
    ++analysisRequest;
    back = [];
    analysis.classList.remove("showState");
    shown = exit = origin = inspectedState = null;
    $("analysisState").hidden = $("stateReturn").hidden = true;
    $("analysisState").replaceChildren();
    $("stateStatus").textContent = "";
  }

  function leave() {
    const restore = exit;
    reset();
    if (restore) restore();
    else $("stateNumber").focus();
  }

  function open(button, selection, restore) {
    const position = analysis.scrollTop;
    origin = selection;
    exit = () => {
      restore?.();
      if (analysis.open) {
        analysis.scrollTop = position;
        (button?.isConnected ? button : $("stateNumber")).focus({preventScroll:true});
      }
    };
    $("inspectState").requestSubmit();
  }

  async function load(target, key, previous = false) {
    const at = ++analysisRequest, version = revision;
    const panel = $("analysisState"), status = $("stateStatus");
    const active = () => at === analysisRequest && version === revision && analysis.open;
    $("stateReturn").hidden = false;
    $("stateNumber").value = target.index;
    status.textContent = "Loading " + label(target) + "…";
    try {
      const row = await engine().stateView(grammar.value, target.index, target.level, target.analysis);
      if (!active()) return;
      if (previous) back.pop();
      else if (shown && shown.target.index !== target.index) {
        back.push(shown);
        if (back.length > 64) back.shift();
      }
      const mark = origin?.state === target.index ? origin.terminal : null;
      shown = {target, key:key ?? (shown?.target.index === target.index ? shown.key : mark)};
      inspectedState = target;
      status.textContent = "";
      panel.hidden = false;
      analysis.classList.add("showState");
      draw(panel, row, target);
      panel.querySelector("h3").focus({preventScroll:true});
      analysis.scrollTop = 0;
    } catch (error) {
      if (!active()) return;
      status.textContent = error.message + (shown ? " Still showing " + label(shown.target) + "." : "");
      $("stateNumber").focus();
    }
  }

  function draw(panel, row, target) {
    const bar = element("div", "lrHeading");
    const title = element("h3", "", label(target) + " · " + target.level);
    title.tabIndex = -1;
    bar.append(title);
    if (back.length) {
      const prev = back.at(-1);
      const button = element("button", "lrBack", "Back to " + label(prev.target));
      button.onclick = () => load(prev.target, prev.key, true);
      bar.append(button);
    }
    panel.replaceChildren(bar);
    function link(index, name, description) {
      const button = element("button", "stateLink", name);
      button.title = description;
      button.setAttribute("aria-label", name + " · " + description);
      button.onclick = () => load({...target, index});
      return button;
    }
    function edge(to, word) {
      const prefix = word + " " + to.symbol;
      const container = element("div", "lrEdge");
      const button = link(to.target, prefix + " → " + to.target, "Inspect " + label({...target, index:to.target}));
      container.append(button);
      if (to.fold) container.append(element("code", "", to.fold.trim()));
      return container;
    }
    if (row.chain) panel.append(edge(row.chain, "Shift chain"));

    const selector = element("select"), effects = element("div", "cellEffects");
    const actions = element("section", "lrActions");
    if (row.cells.length || (shown.key != null && !row.chain)) {
      selector.id = "lrToken";
      const control = element("label", "", "Lookahead");
      const picker = element("div", "picker");
      picker.append(selector, icon("down"));
      control.append(picker);
      for (const cell of row.cells) {
        const count = cell.reductions.length + Number(!!cell.shift);
        selector.add(new Option(expectedLabel(cell.token) + (count > 1 ? " · " + count + " actions" : ""), cell.key));
      }
      // The current token may be precisely the token with no action.
      // Never substitute an unrelated conflict in that case.
      if (shown.key != null && !row.cells.some(c => c.key === shown.key))
        selector.add(new Option((origin?.token ?? shown.key) + " · No action", shown.key));
      const conflict = row.cells.find(c => c.reductions.length + Number(!!c.shift) > 1);
      selector.value = shown.key ?? conflict?.key ?? row.cells[0]?.key;
      actions.append(control, effects);
      panel.append(actions);
    }
    const items = element("section", "lrItems");
    panel.append(items);
    const update = () => {
      const cell = row.cells.find(c => c.key === selector.value);
      if (selector.value) shown.key = selector.value;
      if (cell) {
        const steps = cell.reductions.map(r => element("code", "", "Reduce #" + r.id + " · " + r.production));
        if (cell.shift) {
          const move = edge(cell.shift, cell.key === "eof" ? "Accept on" : "Shift");
          if (cell.shift_first) steps.unshift(move);
          else steps.push(move);
        }
        const list = element("ol");
        for (const step of steps) {
          const entry = element("li");
          entry.append(step);
          list.append(entry);
        }
        if (steps.length) effects.replaceChildren(list);
        else effects.replaceChildren(element("p", "", "No action for this lookahead."));
      } else effects.replaceChildren(element("p", "", "No action for this lookahead."));
      drawItems(items, row.items, cell);
    };
    selector.onchange = update;
    update();
    function group(title, nodes) {
      if (!nodes.length) return;
      const box = element("section", "lrNeighbors");
      const links = element("div");
      links.append(...nodes);
      if (nodes.length > 5) {
        links.tabIndex = 0;
        links.setAttribute("aria-label", title);
        links.setAttribute("role", "group");
      }
      box.append(element("strong", "", title), links);
      panel.append(box);
    }
    group("Goto", row.gotos.map(to => edge(to, "Goto")));
    const neighbors = ids => ids.map(n => link(n, String(n), "Inspect " + label({...target,index:n})));
    group("Possible predecessors", neighbors(row.from));
    group("Same LR(0) items · Lookaheads may differ", neighbors(row.similar));
    panel.append(Diagnostics.reportText(row.raw, false, "Original state listing", "Copy listing"));
  }

  function drawItems(box, items, cell) {
    const heading = element("div", "lrHeading");
    const reductions = new Set(cell?.reductions.map(r => r.id));
    const related = items.filter(item => (cell?.shift && item.next === cell.key) ||
      (item.dot === item.rhs.length && reductions.has(item.id)));
    const matching = new Set(related);
    const list = element("ul");
    const title = element("strong");
    const toggle = element("button", "lrFilter");
    const canFilter = !!related.length && related.length < items.length;
    let filtered = canFilter && !shown.all;
    toggle.hidden = !canFilter;
    heading.append(title, toggle);
    box.replaceChildren(heading, list);
    function show() {
      const rows = filtered ? related : items;
      title.textContent = "LR items · " + (filtered ? rows.length + " of " : "") + items.length;
      toggle.textContent = filtered ? "Show all items" : "Show matching items";
      list.replaceChildren();
      for (const item of rows) {
        const row = element("li", matching.has(item) ? "lrMatch" : "");
        const rule = element("code");
        rule.append("#" + item.id + " ");
        if (item.source) {
          const source = element("button", "lrSource", item.lhs);
          source.setAttribute("aria-label", item.lhs + " · Go to source of rule #" + item.id);
          source.title = "Go to " + item.source + " in the grammar";
          source.onclick = () => GrammarEditor.showRule(item.source, analysis, () => source.isConnected);
          rule.append(source);
        } else rule.append(item.lhs);
        rule.append(" → ");
        const dot = element("span", "lrDot", "•");
        dot.setAttribute("role", "img");
        dot.setAttribute("aria-label", "Dot after " + item.dot + " of " + item.rhs.length + " symbols");
        const a = item.rhs.slice(0,item.dot), b = item.rhs.slice(item.dot);
        if (a.length) rule.append(a.join(" ") + " ");
        rule.append(dot);
        if (b.length) rule.append(" " + b.join(" "));
        row.append(rule);
        list.append(row);
      }
      list.scrollTop = 0;
      list.tabIndex = 0;
      list.setAttribute("aria-label", title.textContent);
    }
    toggle.onclick = () => { filtered = !filtered; shown.all = !filtered; show(); };
    show();
  }

  function setup() {
    $("inspectState").onsubmit = event => {
      event.preventDefault();
      load(request());
    };
    $("stateReturn").onclick = leave;
    $("exploreState").onclick = async () => {
      const result = trace, at = index, step = trace.steps[at];
      const opened = await showAnalysis(false, false, false, trace.level ?? "none");
      if (!opened || !analysis.open || $("inspectState").hidden || result !== trace || at !== index) return;
      const synthetic = (step.type === "restore" ? result.steps[step.fork] : step).on_error != null;
      const key = synthetic ? "error" : String(result.classes[step.pos] ?? "eof");
      $("stateNumber").value = step.state;
      open($("exploreState"), {state:step.state, terminal:key, token:synthetic ? "error" : token()}, () => analysis.close());
    };
  }
  return {setup, open, reset};
})();
