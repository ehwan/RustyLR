"use strict";

// The browser and terminal use the same syntax report. Preferences belong
// to individual visits. Weights are independent whole-input counts.
globalThis.DfsProfile = (() => {
  const $ = id => document.getElementById(id);
  const dialog = $("dfsProfile"), inputs = $("profileInputs"), report = $("profileReport");
  const status = $("profileStatus"), message = $("profileMessage"), work = $("profileWork");
  const chooser = $("profileSite"), visits = $("profileVisit"), start = $("profileStart");
  const box = $("profileVisits"), choices = new Map(), originals = new WeakMap();
  let task, context, data, saved, searching;
  const site = () => data.sites[chooser.value];
  const visit = () => site().visits[visits.value];
  const el = (tag, text, cls = "") => {
    const node = document.createElement(tag);
    node.className = cls;
    node.textContent = text;
    return node;
  };
  const plural = (n, noun) => n + " " + noun + (n === 1 ? "" : noun.endsWith("ss") ? "es" : "s");

  function invalidate() {
    task?.abort();
    task = undefined;
    data = null;
    choices.clear();
    searching = false;
    $("shareProfile").disabled = true;
    report.hidden = work.hidden = $("profileSiteLabel").hidden = $("profileSearch").hidden = true;
    $("profileFind").hidden = false;
    $("compareCases").disabled = $("profileFind").disabled = false;
    message.textContent = "Choose Compare paths to update the profile after editing the inputs.";
    status.textContent = "Inputs changed. Compare paths to update the results.";
  }

  function numberRows() {
    [...inputs.children].forEach((row, i) => {
      const id = String(i + 1);
      row.querySelector("strong").textContent = id;
      row.querySelector("textarea").setAttribute("aria-label", "Input " + id);
      row.querySelector("input").setAttribute("aria-label", "Weight for input " + id);
      const remove = row.querySelector("button");
      remove.setAttribute("aria-label", "Remove input " + id);
      remove.disabled = inputs.childElementCount === 1;
    });
    $("addCase").disabled = inputs.childElementCount >= 16;
  }

  function add(text) {
    const row = el("div", "", "profileInput");
    const input = el("textarea", "");
    input.rows = 1;
    input.wrap = "off";
    input.title = text;
    input.value = text;
    input.spellcheck = false;
    input.placeholder = "Empty input";
    // The DOM normalizes CR and CRLF. Retain a generated token sequence
    // for comparison until the user actually edits this field.
    if (text !== input.value) originals.set(input, text);
    input.oninput = () => { input.title = input.value; originals.delete(input); invalidate(); };
    const weight = el("input", "");
    Object.assign(weight, {type: "number", inputMode: "numeric", min: "0", max: "1000000", step: "1", placeholder: "Weight"});
    weight.oninput = updateWeights;
    const remove = el("button", "×");
    remove.onclick = () => {
      row.remove();
      numberRows();
      invalidate();
      weights();
      $("addCase").focus();
    };
    row.append(el("strong", ""), input, weight, remove);
    inputs.append(row);
    numberRows();
    return input;
  }

  function weights() {
    const fields = [...inputs.querySelectorAll("input")];
    const empty = fields.every(field => !field.value && !field.validity.badInput);
    const allZero = fields.every(f => f.valueAsNumber === 0);
    $("clearWeights").disabled = empty;
    for (const field of fields) {
      field.setAttribute("aria-invalid", !empty && (allZero || !field.value || !field.validity.valid));
    }
    if (empty) return null;
    if (fields.some(f => !f.value || !f.validity.valid) || allZero) return false;
    return fields.map(f => f.valueAsNumber);
  }

  function updateWeights() {
    const w = weights();
    $("shareProfile").disabled = !data || w === false;
    if ($("previewEdit")) $("previewEdit").disabled = w === false;
    if (!data?.sites.length) return;
    const s = site();
    const values = data.samples.map((sample, i) => {
      const cost = s.costs.find(c => c.sample === i);
      return {first: cost?.first ?? s.actions.map(() => sample.first), all: sample.all,
        changed: cost && new Set(cost.branches).size > 1, reached: !!cost, accepted: sample.accepted};
    });
    const sum = f => values.reduce((total, row, i) => total + w[i] * f(row), 0);
    const totals = w && s.actions.map((_, k) => sum(row => row.first[k]));
    status.textContent = w === false ? "Set a whole weight from 0 to 1,000,000 for each input. At least one must be positive."
      : w ? "Weighted totals use only your counts. The priority applies to every visit at this conflict."
        : "No workload assumed. Enter a count per input. Zero excludes it from totals.";
    work.hidden = false;
    work.replaceChildren(el("h3", "Work by priority"));
    const table = el("table", "");
    table.setAttribute("aria-label", "Shifts and reductions by first action");
    const row = (label, fields, header = false, weighted = false) => {
      const tr = table.insertRow();
      const th = el("th", label);
      th.scope = header ? "col" : "row";
      tr.append(th);
      for (const value of fields) {
        const cell = el(header ? "th" : "td", value);
        if (header) cell.scope = "col";
        tr.append(cell);
      }
      if (weighted) tr.className = "weighted";
    };
    row("Input", [...s.priorities.map(name => name + " first"), "All"], true);
    values.forEach((v, i) => row((i + 1) + (v.changed ? " *" : !v.accepted ? " · rejected" : !v.reached ? " · no visit" : ""), [...v.first, v.all]));
    if (w) row("Weighted", [...totals, sum(v => v.all)], false, true);
    const wrap = el("div", "", "workTable");
    wrap.append(table);
    work.append(wrap);
    if (w) {
      const min = Math.min(...totals);
      const best = s.priorities.filter((_, k) => totals[k] === min);
      const summary = best.length === totals.length ? "All priorities tie on weighted work."
        : totals.length === 2 ? best[0] + " first uses " + plural(Math.max(...totals) - min, "fewer step") + "."
          : "Lowest weighted work · " + best.join(" or ") + " first.";
      work.append(el("p", summary, "workSummary"));
    }
    if (values.some(v => v.changed)) work.append(el("p", "* The first successful branch changes with priority.", "changeNote"));
    work.append(el("p", "Count shifts and reductions until the first result or failure. “All” explores every path.", "hint"),
      el("p", plural(s.visits.length, "visit") + " · " + plural(s.restores, "restore") + " · " +
        plural(s.repeated_shifts, "repeated shift") + " before weighting.", "hint"));
    const k = choices.get(visit());
    const warning = box.querySelector(".profileWarning");
    if (warning) warning.hidden = !(k !== undefined && w && totals.some(t => t < totals[k]));
  }

  const escape = value => JSON.stringify(value).slice(1, -1);

  // Use the units of the grammar. JSON escaping keeps spaces, line
  // breaks and literal quotes distinct even in a short example.
  function exampleText(v, full = false) {
    const input = data.samples[v.sample].input;
    const code = el("code", "");
    const tokens = data.mode === "tokens" ? input.match(/[^\p{White_Space}]+/gu) ?? [] : [...input];
    let index = v.position;
    if (data.mode === "u8") {
      let pos = 0;
      const encoder = new TextEncoder();
      index = tokens.findIndex(ch => (pos += encoder.encode(ch).length) > v.position);
    }
    if (index < 0 || index >= tokens.length) {
      code.textContent = JSON.stringify(input);
      return code;
    }
    const sep = data.mode === "tokens" ? " " : "";
    const before = tokens.slice(0, index).join(sep) + (index > 0 ? sep : "");
    const after = (index + 1 < tokens.length ? sep : "") + tokens.slice(index + 1).join(sep);
    const clip = !full && [...input].length > 24;
    const left = !clip ? before : sep ? tokens.slice(Math.max(0, index - 1), index).join(sep) + (index ? sep : "")
      : [...before].slice(-9).join("");
    const right = !clip ? after : sep ? (after && sep + tokens[index + 1]) : [...after].slice(0, 9).join("");
    code.title = JSON.stringify(input);
    code.append((left !== before ? "…" + sep : '"') + escape(left),
      el("mark", escape(tokens[index])),
      escape(right) + (right !== after ? sep + "…" : '"'));
    return code;
  }

  function examples(s) {
    const group = $("profileExamples");
    group.replaceChildren();
    group.hidden = !s.examples;
    if (!s.examples) return;
    for (const [key, label] of [["shift_only", "Shift only"], ["reduce_only", "Reduce only"], ["both", "Both"]]) {
      const i = s.examples[key];
      const v = s.visits[i];
      const card = el(v ? "button" : "div", "", "profileExample");
      card.append(el("strong", label));
      if (v) {
        card.append(exampleText(v), el("small", "Input " + (v.sample + 1) + " · token " + v.position));
        card.dataset.visit = i;
        card.onclick = () => selectVisit(i);
      } else {
        card.append(el("small", data.search ? "Not found within search limits" : "Not observed in these inputs"));
      }
      group.append(card);
    }
  }

  function preference() {
    const s = site(), v = visit(), k = choices.get(v);
    for (const b of box.querySelectorAll(".reading")) b.setAttribute("aria-pressed", +b.dataset.choice === k);
    const output = box.querySelector("output");
    if (output) {
      const choice = k !== undefined && {input: data.samples[v.sample].input, start: data.start,
        position: v.position, fork: v.fork, preferred_action: s.actions[k],
        example_branch: v.outcomes[k].branch};
      output.textContent = choice ? s.priorities[k] + " first · this visit only" : "No preference";
      const copy = box.querySelector(".copyChoice");
      copy.hidden = !choice;
      copy.textContent = "Copy JSON";
      box.querySelector(".clearChoice").disabled = !choice;
      const fallback = box.querySelector("textarea");
      fallback.hidden = true;
      copy.onclick = async () => {
        const text = JSON.stringify(choice);
        try {
          await navigator.clipboard.writeText(text);
          copy.textContent = "Copied";
        } catch {
          fallback.value = text;
          fallback.hidden = false;
          fallback.select();
        }
      };
    }
    updateWeights();
    showHint();
  }

  function markString(parent, text, from, to) {
    const mark = el("mark", escape(text.slice(from, to)));
    parent.append('"' + escape(text.slice(0, from)), mark, escape(text.slice(to)) + '"');
    return mark;
  }

  // Highlight by input span, so equal entries remain distinguishable.
  function showList(item, list, position) {
    const title = el("span", "", "listLabel");
    title.append(el("code", list.label), el("small", plural(list.items.length, "item")));
    const values = el("code", "[", "matched listItems");
    list.items.forEach((value, i) => {
      if (i) values.append(", ");
      const [from, to] = list.spans[i];
      const hit = from <= position && position < to;
      const title = list.label + "[" + i + "] · [" + from + ".." + to + ")";
      if (hit && typeof value === "string") {
        const chars = data.mode === "char";
        const units = chars ? [...value] : value.split(" ");
        const offset = position - from;
        const at = units.slice(0, offset).join("").length + (chars ? 0 : offset);
        markString(values, value, at, at + units[offset].length).title = title;
      } else {
        const part = el(hit ? "mark" : "span", Bindings.formatItem(value));
        part.title = title;
        values.append(part);
      }
    });
    values.append("]");
    item.append(title, values);
  }

  function selectVisit(index) {
    visits.value = index;
    const s = site(), v = visit();
    const previews = $("profileTrees").querySelector("div");
    previews.replaceChildren();
    box.replaceChildren();
    $("profilePrev").disabled = +index === 0;
    $("profileNext").disabled = +index === s.visits.length - 1;
    for (const b of $("profileExamples").querySelectorAll("button")) {
      b.setAttribute("aria-pressed", +b.dataset.visit === +index);
    }
    for (const [i, input] of [...inputs.children].entries()) input.classList.toggle("current", i === v.sample);
    const focus = $("profileFocus");
    focus.hidden = [...data.samples[v.sample].input].length <= 24 &&
      Object.values(s.examples ?? {}).includes(+index);
    focus.replaceChildren(...exampleText(v, true).childNodes);
    const ambiguous = v.outcomes.filter(o => o.successes > 0).length > 1;
    const question = ambiguous ? "Which path should come first?" : v.reading === "neither" ? "No path succeeds here" : "Path outcomes";
    box.append(el("h3", question));
    const grid = el("div", "", "readings");
    box.append(grid);
    for (const [k, outcome] of v.outcomes.entries()) {
      const selectable = ambiguous && outcome.successes;
      const item = el(selectable ? "button" : "div", "", selectable ? "reading" : "outcome");
      const head = el("span", "", "row");
      head.append(el("strong", s.priorities[k]), el("span",
        outcome.successes ? plural(outcome.successes, "success") : "Rejected", outcome.successes ? "accepted" : "failed"));
      item.append(head);
      const lists = outcome.lists ?? [], g = outcome.group;
      for (const list of lists) showList(item, list, v.position);
      if (g && !lists.some(l => l.label === g.label && l.from === g.from && l.to === g.to)) {
        const group = el("code", g.label + " ", "groupText");
        const outside = lists.length && !lists.some(l => l.from <= v.position && v.position < l.to);
        if (outside) markString(group, g.text, ...g.highlight);
        else group.append(el("span", JSON.stringify(g.text), "matched"));
        item.append(group);
      } else if (!g && !lists.length) {
        item.append(el("code", outcome.detail));
      }
      if (outcome.branch) {
        const span = g ? " · " + (data.mode === "u8" ? "byte" : "token") +
          (g.from + 1 === g.to ? " " + g.from : "s " + g.from + "–" + (g.to - 1)) : "";
        item.append(el("small", "Branch " + outcome.branch + span));
      }
      if (selectable) {
        item.dataset.choice = k;
        item.onclick = () => { choices.set(v, k); preference(); };
      }
      grid.append(item);
      previews.append(el("strong", s.actions[k]), el("code", outcome.detail));
    }
    if (ambiguous) {
      const actions = el("div", "", "row profileChoices");
      const clear = el("button", "Clear choice", "clearChoice");
      clear.onclick = () => { choices.delete(v); preference(); };
      const output = el("output", "");
      output.setAttribute("aria-live", "polite");
      actions.append(output, el("button", "Copy JSON", "copyChoice"), clear);
      const fallback = el("textarea", "");
      fallback.readOnly = true;
      fallback.setAttribute("aria-label", "Copy this local expectation");
      box.append(actions, fallback, el("p", "Another priority uses fewer weighted steps across all visits. Check your intended reading.", "profileWarning"));
    }
    if (v.outcomes.some(o => o.lists?.length)) {
      previews.append(el("p", "Arrays show each item's matched input in source order. Rust actions are not evaluated.", "hint"));
    }
    previews.append(el("p", "The first action is the current priority. Each preview uses one path. Positions start at zero. Choosing a reading leaves the grammar unchanged.", "hint"));
    preference();
  }

  function showHint() {
    const s = site(), v = visit();
    const hint = $("profileHint");
    hint.replaceChildren(el("h3", "Grammar hint"));
    const chosen = new Set(s.visits.map(item => choices.get(item)).filter(k => k !== undefined));
    if (chosen.size > 1) {
      hint.append(el("p", "Preferences differ at this conflict. Inspect the callers before changing the order. One priority cannot be first at every selected visit."));
    } else if (choices.get(v) === 0) {
      hint.append(el("p", "The current order already tries " + s.priorities[0] + " first. Keep it for this visit."));
    } else if (!s.list) {
      hint.append(el("p", s.hint));
    }
    if (!s.list) return;
    const list = s.list;
    const diff = el("div", "", "listEdit");
    diff.append(el("code", list.before), " → ", el("code", list.after));
    const behavior = list.before.endsWith("?") ? "Greedy repetition tries to extend the list first."
      : "Lazy repetition tries to finish the list first.";
    hint.append(diff, el("p", behavior + " Other conflicts can change. Recheck result order, errors and Rust actions."));
    const preview = el("button", "Preview edit");
    preview.id = "previewEdit";
    preview.disabled = weights() === false;
    preview.title = "Rebuild " + s.list.before + " as " + s.list.after + " and compare all inputs";
    preview.onclick = () => GrammarPreview.open(context, data, s.list, weights(), v.sample);
    const lines = el("div", "", "row profileLines");
    const occurrences = s.list.occurrences;
    for (const {line, column} of occurrences) {
      const repeat = occurrences.some(o => o.line === line && o.column !== column);
      const button = el("button", "Line " + line + (repeat ? ", col " + (column + 1) : "") + " ↗");
      button.title = "Select " + s.list.before + " in the grammar";
      button.onclick = () => {
        dialog.close();
        context.selectLine(line, column, s.list.before);
      };
      lines.append(button);
    }
    lines.append(preview);
    hint.append(lines);
  }

  function render() {
    const s = site();
    examples(s);
    visits.replaceChildren(...s.visits.map((v, i) => new Option((i + 1) + "/" + s.visits.length + " · #" +
      (v.sample + 1) + " · " + (data.mode === "u8" ? "byte " : "token ") + v.position + " · step " + v.fork, i)));
    const both = s.visits.findIndex(v => v.outcomes.filter(o => o.successes > 0).length > 1);
    selectVisit(s.examples?.both ?? (both >= 0 ? both : s.examples?.shift_only ?? s.examples?.reduce_only ?? 0));
  }

  async function compare(find = false, target) {
    invalidate();
    searching = find;
    const request = task = new AbortController();
    $("compareCases").disabled = $("profileFind").disabled = true;
    message.textContent = find ? "Searching for complete examples…" : "Walking syntax paths…";
    status.textContent = "";
    try {
      // An edited grammar has no prepared Start menu until Run parser.
      // Profiling should also work before that first run.
      if (!context.starts.length) {
        const model = await RustyLR.diagram(context.source, request.signal);
        if (request !== task) return;
        context.starts = model.starts;
        configureStart();
      }
      const texts = find ? [] : [...inputs.querySelectorAll("textarea")].map(f => originals.get(f) ?? f.value);
      const result = await RustyLR.profile(context.source, texts, start.value || undefined, null, {}, request.signal);
      if (request !== task) return;
      if (target?.generated && (target.inputs.length !== result.samples.length ||
          result.samples.some((s, i) => s.input !== target.inputs[i]))) {
        throw Error("The generated examples have changed. Run Find examples again before assigning weights.");
      }
      data = result;
      message.textContent = "";
      const info = data.search;
      const note = $("profileSearch");
      note.hidden = false;
      note.textContent = info ? "Generated from this grammar · " + info.explored + "/" + info.cells +
        " cells searched · " + plural(info.checked, "candidate") +
        (info.incomplete ? " · " + info.incomplete + " incomplete" : "")
        : "Observed in " + plural(data.samples.length, "input") + " · Positions start at zero.";
      if (info && data.samples.length) {
        $("profileFind").hidden = true;
        saved ??= [...inputs.children];
        $("restoreInputs").hidden = false;
        inputs.replaceChildren();
        data.samples.forEach(s => add(s.input));
        weights();
      }
      if (target?.weights) {
        [...inputs.querySelectorAll("input")].forEach((field, i) => field.value = target.weights[i]);
      }
      if (!data.sites.length) {
        $("shareProfile").disabled = false;
        const title = !find ? "No fork in these inputs" : info.cells ? "No example found within the search limits" : "No unresolved shift/reduce cell";
        const help = !find ? "Try Find examples or add another input." : info.cells ?
          "Missing examples are inconclusive. Try a complete input or a different start symbol." :
          "Enter a complete input to inspect other forks, including competing reductions.";
        message.append(el("h3", title), el("p", help));
        return;
      }
      chooser.replaceChildren(...data.sites.map((s, i) => new Option(
        (s.list ? s.list.before + " · " : "") + "State " + s.state + " on " + s.lookahead, i)));
      report.hidden = $("profileSiteLabel").hidden = false;
      render();
      if (target?.focus) {
        const f = target.focus;
        const index = data.sites.findIndex(s => s.state === f.state && s.lookahead === f.lookahead);
        const i = data.sites[index]?.visits.findIndex(v =>
          v.sample === f.sample && v.position === f.position && v.fork === f.fork);
        if (i >= 0) {
          chooser.value = index;
          render();
          selectVisit(i);
        } else {
          message.textContent = "This visit is unavailable. Showing the first conflict.";
        }
      }
      if (target?.preview) {
        const index = data.sites.findIndex(s => s.list?.before === target.preview);
        if (index < 0) {
          message.textContent = "This list hint is unavailable. Review the current profile.";
          return;
        }
        if (site().list?.before !== target.preview) {
          chooser.value = index;
          render();
        }
        await GrammarPreview.open(context, data, site().list, weights(), target.previewSample ?? visit().sample, target.occurrence);
      }
    } catch (error) {
      if (request !== task) return;
      message.replaceChildren(el("h3", "Could not build the profile"), el("p", error.message));
    } finally {
      if (request === task) $("compareCases").disabled = $("profileFind").disabled = false;
    }
  }

  function configureStart() {
    start.replaceChildren(...context.starts.map(name => new Option(name)));
    if (context.starts.includes(context.entry)) start.value = context.entry;
    $("profileStartLabel").hidden = context.starts.length < 2;
    $("profileStartName").hidden = context.starts.length !== 1;
    $("profileStartName").textContent = "Start " + start.value;
  }

  function top() {
    dialog.scrollTop = 0;
    (report.hidden ? $("profileFind") : chooser).focus({preventScroll: true});
  }
  $("jumpInputs").onclick = () => inputs.querySelector("textarea").focus();
  $("jumpExamples").onclick = top;
  $("addCase").onclick = () => { invalidate(); add("").focus(); };
  $("clearWeights").onclick = () => {
    for (const field of inputs.querySelectorAll("input")) field.value = "";
    updateWeights();
  };
  $("compareCases").onclick = async () => { if (!data || data.search && !data.samples.length) await compare(); if (dialog.open) top(); };
  $("profileFind").onclick = () => data?.search ? top() : compare(true);
  $("restoreInputs").onclick = async () => {
    if (!saved) return;
    inputs.replaceChildren(...saved);
    saved = null;
    $("restoreInputs").hidden = true;
    numberRows();
    weights();
    await compare();
    if (dialog.open) top();
  };
  start.onchange = () => compare(searching);
  chooser.onchange = render;
  visits.onchange = () => selectVisit(+visits.value);
  $("profilePrev").onclick = () => selectVisit(+visits.value - 1);
  $("profileNext").onclick = () => selectVisit(+visits.value + 1);
  dialog.onclose = () => {
    if (!dialog.open) {
      task?.abort();
      task = undefined;
    }
  };

  function destination() {
    const inputs = data.samples.map(s => s.input);
    const target = {op: "profile", start: data.start, inputs, weights: inputs.length ? weights() : null};
    if (data.search && inputs.length) target.generated = true;
    if (data.sites.length) {
      const {state, lookahead} = site();
      const {sample, position, fork} = visit();
      target.focus = {state, lookahead, sample, position, fork};
    }
    return {...target, ...GrammarPreview.destination()};
  }

  return {destination, open(session) {
    // Reopening after a source-line jump preserves the user's local draft.
    const same = context && session.document === context.document && session.source === context.source &&
      session.text === context.text && session.entry === context.entry;
    GrammarPreview.close();
    dialog.showModal();
    if (same && !session.target && !$("profileFind").disabled) return;
    context = session;
    configureStart();
    inputs.replaceChildren();
    saved = null;
    $("restoreInputs").hidden = true;
    $("profileTrees").open = false;
    const target = session.target;
    const find = target ? target.generated || !target.inputs.length : session.find;
    if (target && !find) target.inputs.forEach(add);
    else add(context.text);
    weights();
    dialog.scrollTop = 0;
    return compare(find, target);
  }};
})();
