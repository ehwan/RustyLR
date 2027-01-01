"use strict";

// Compare syntax witnesses, never parser state numbers or generated names.
// Keep summaries only. The WASM trace can contain thousands of stack snapshots.
const InputCases = (() => {
  const bindings = typeof module === "undefined" ? Bindings : require("./bindings.js").Bindings;
  function summarize(t, source, text) {
    const model = bindings.model(t, source, text);
    // Delimit grouping separately from parentheses and empty-rule marks
    // that are themselves part of the input.
    const literal = s => t.mode === "char" && "()ε␣⇥↵␍".includes(s);
    const space = t.mode === "char" && !t.chars.some(literal) ? "" : " ";
    const marks = new Map([[" ", "␣"], ["\n", "↵"], ["\t", "⇥"], ["\r", "␍"]]);
    function result(root) {
      const rules = [];
      function visit(node) {
        if (!node.children) {
          const label = t.chars[node.from];
          return [{key:"t" + node.from + ";", text:literal(label) ? "'" + label + "'" : marks.get(label) ?? label}];
        }
        // A generated repetition contributes its operands in input order.
        // A written empty production is an operand at a specific boundary.
        if (bindings.origin(t, node)?.generated) return node.children.flatMap(visit);
        const name = model.declaration(node);
        if (!name) throw Error("Missing source rule for a result.");
        rules.push(name + "[" + node.from + ".." + node.to + "](");
        const parts = node.children.flatMap(visit);
        rules.push(")");
        if (!parts.length) return [{key:"e" + node.from + ";", text:"ε"}];
        if (parts.length === 1) return parts;
        return [{key:"(" + parts.map(c => c.key).join("") + ")",
          text:"(" + parts.map(c => c.text).join(space) + ")"}];
      }
      const [group] = visit(root);
      return {...group, rules:rules.join(" ").replaceAll("( )", "").replaceAll("( ", "(").replaceAll(" )", ")")};
    }
    const results = t.branches.filter(b => b.accepted).map(b => result(t.steps[b.end].stack[0]));
    return {mode:t.mode, tokens:t.chars, results};
  }

  function difference(before, after) {
    if (!after) return ["pending", "Check after edits"];
    if (before.error || after.error) return ["unknown", "Inconclusive"];
    const a = before.results, b = after.results;
    if (before.mode !== after.mode || JSON.stringify(before.tokens) !== JSON.stringify(after.tokens)) {
      const outcome = !a.length && b.length ? " · now accepts" : a.length && !b.length ? " · now rejects" : "";
      return ["changed", "Tokenization changed" + outcome];
    }
    if (!a.length && !b.length) return ["same", "Both reject"];
    if (!a.length) return ["changed", "Now accepts"];
    if (!b.length) return ["changed", "Now rejects"];
    if (a.length !== b.length) return ["changed", "Result count changed"];
    const ordered = a.every((r,i) => r.key === b[i].key);
    if (ordered && a.every((r,i) => r.rules === b[i].rules)) return ["same", "Same grouping"];
    // Equal groupings can come from different written rules. Compare as
    // multisets, retaining duplicate results, before attributing a change.
    function sameBag(key) {
      const x = a.map(key).sort(), y = b.map(key).sort();
      return x.every((k,i) => k === y[i]);
    }
    if (!ordered && !sameBag(r => r.key)) return ["changed", "Grouping changed"];
    if (sameBag(r => r.key + "/" + r.rules)) return ["changed", "Result order changed", ordered];
    return ["changed", ordered ? "Same grouping · rules differ" : "Order and rules changed", true];
  }

  const sets = new WeakMap();
  let task;
  function reset() {
    task?.abort();
    task = null;
    $("cases").close();
    badge();
  }

  function badge() {
    const button = $("showCases"), n = sets.get(active)?.rows.length ?? 0;
    button.disabled = !active;
    button.classList.toggle("saved", n > 0);
    button.setAttribute("aria-label", n ? "Cases · " + n + " saved" : "Cases");
    button.title = n ? "Compare " + n + " saved input" + (n === 1 ? "" : "s") : "Compare inputs before and after grammar edits";
  }

  async function baseline(source, signal) {
    const model = trace ?? await engine().diagram(source, signal);
    const start = startRule.value || selectedStart || model.start;
    if (!model.starts.includes(start)) throw Error("Run the parser and select a start before saving.");
    let level = treeLevel.value;
    // Auto can resolve differently after the user edits %optimize.
    if (level === "grammar") {
      const resolved = trace ?? await engine().parse(source, "", start, level, signal);
      level = resolved.level ?? "none";
    }
    return {source, start, level, time:new Date().toLocaleTimeString([], {hour:"2-digit", minute:"2-digit"})};
  }

  async function measure(source, text, {start, level}, signal) {
    try {
      const t = await engine().parse(source, text, start, level, signal);
      if (t.start !== start || (t.level ?? "none") !== level) throw Error("Start or table changed.");
      return summarize(t, source, text);
    } catch (e) {
      signal.throwIfAborted();
      return {error:"Start " + start + " · Table " + level + "\n" + e.message};
    }
  }

  function setup() {
    const dialog = $("cases"), field = $("caseInput"), list = $("caseList"), status = $("caseStatus");
    const add = $("caseAdd"), check = $("caseCheck"), cancel = $("caseStop");
    const replace = $("caseReplace"), confirm = $("caseConfirm");
    const saved = () => sets.get(active);
    // Avoid raising a software keyboard over the results on touch devices.
    const touch = () => matchMedia("(pointer: coarse)").matches;
    function controls() {
      const duplicate = saved()?.rows.some(row => row.text === field.value);
      const locked = !!task || !confirm.hidden;
      add.disabled = locked || !!duplicate;
      add.textContent = duplicate ? "Already saved" : "Add input";
      check.disabled = locked || !saved()?.rows.length;
      field.readOnly = locked;
      list.inert = locked;
      replace.hidden = locked || !saved();
      cancel.hidden = !task;
    }
    function button(label, action) {
      const node = element("button", "", label);
      node.onclick = action;
      return node;
    }
    function side(label, value, text, source, number, showRules) {
      const box = element("div", "caseSide");
      const heading = element("strong", "", label);
      box.append(heading);
      if (!value) {
        box.append(element("p", "", "Check all to compare this grammar."));
        return box;
      }
      const {results, mode, error} = value;
      heading.append(element("span", "", error ? "Inconclusive" : results.length
        ? "Accepted · " + results.length + (results.length === 1 ? " result" : " results") : "Rejected"));
      if (error) box.append(element("p", "", error));
      else box.append(element("small", "", mode === "char" ? "Characters" : mode === "tokens" ? "Token names" : "UTF-8 bytes"));
      if (results?.length) {
        const ol = element("ol");
        for (const r of results) {
          const li = element("li", "", r.text);
          if (showRules) li.append(element("small", "", r.rules));
          ol.append(li);
        }
        box.append(ol);
      }
      const open = button("Open copy", () => {
        const {start, level} = saved().base;
        const file = "case-" + number + "-" + label.toLowerCase() + ".rustylr";
        dialog.close();
        addExample(file, {file, grammar:source, input:text, start, caseLevel:level, parse:true, recovery:false});
        examplePicker.focus();
      });
      open.setAttribute("aria-label", "Open copy of " + label.toLowerCase() + " for case " + number);
      box.append(open);
      return box;
    }

    function render() {
      const set = saved(), source = grammar.value;
      const expanded = new Set(Array.from(list.querySelectorAll("details[open]"), el => el.dataset.key));
      list.replaceChildren();
      $("caseHint").hidden = !!set;
      $("caseBaseline").hidden = !set;
      controls();
      if (!set) {
        status.textContent = "Add an input, edit the grammar, then return here to check for changes.";
        return;
      }
      const {rows, base} = set;
      $("caseSource").value = base.source;
      $("caseInfo").textContent = "Baseline " + base.time + " · Start " + base.start + " · Table " + base.level;
      const counts = {changed:0, pending:0, unknown:0, same:0};
      for (const [i,row] of rows.entries()) {
        const number = i + 1;
        const after = source === base.source ? row.before : source === set.checked ? row.after : null;
        const [kind, title, rules] = difference(row.before, after);
        counts[kind]++;
        const card = element("details", "caseItem " + kind);
        card.dataset.key = String(row.id);
        card.open = expanded.has(card.dataset.key);
        const summary = element("summary");
        summary.append(icon("down"), element("code", "", JSON.stringify(row.text)), element("strong", "", title));
        const sides = element("div", "caseSides");
        sides.append(side("Baseline", row.before, row.text, base.source, number, rules),
          side("Current", after, row.text, source, number, rules));
        const footer = element("div", "caseFooter");
        footer.append(element("small", "", "Copies open as separate files with the baseline table."),
          button("Remove", () => {
            rows.splice(i, 1);
            badge();
            render();
            (list.children[Math.min(i,rows.length-1)]?.querySelector("summary") ?? (touch() ? status : field)).focus();
          }));
        card.append(summary, sides, footer);
        list.append(card);
      }
      status.textContent = !rows.length ? "No inputs. The baseline is still saved."
        : counts.pending ? "Grammar edited. Check all to update " + rows.length + " saved input" + (rows.length === 1 ? "." : "s.")
        : rows.length + " checked · " + counts.changed + " changed · " + counts.unknown + " inconclusive" +
          (base.source === source ? " · Grammar matches baseline" : "");
    }

    // Commit a complete batch to its own document. A cancelled or superseded
    // run must never mix old and new summaries in one comparison.
    async function runBatch(action) {
      const version = revision, source = grammar.value, entry = active, old = saved();
      const controller = task = new AbortController(), signal = controller.signal;
      const current = () => dialog.open && controller === task && revision === version &&
        entry === active && source === grammar.value;
      confirm.hidden = true;
      controls();
      cancel.focus();
      status.textContent = "Preparing baseline…";
      try {
        const base = (!old || action === "replace") ? await baseline(source, signal) : old.base;
        const rows = (old?.rows ?? []).map(row => ({...row}));
        let next = old?.next ?? 1;
        if (action === "add") rows.push({id:next++, text:field.value});
        for (const [i,row] of rows.entries()) {
          if (!current()) return;
          status.textContent = "Checking input " + (i + 1) + " of " + rows.length + "…";
          // Adding another input to an already checked draft must not retry
          // every timeout. Check all explicitly retries inconclusive cases.
          if (action === "add" && source === old?.checked && row.after) continue;
          if (base !== old?.base || !row.before || (action === "check" && row.before.error))
            row.before = await measure(base.source, row.text, base, signal);
          if (!current()) return;
          row.after = source === base.source ? row.before : await measure(source, row.text, base, signal);
        }
        if (!current()) return;
        if (action === "replace" && rows.length && rows.every(r => r.before.error))
          throw Error("Baseline kept. " + rows[0].before.error);
        sets.set(entry, {base, rows, next, checked:source});
        badge();
        render();
      } catch (e) {
        if (current()) status.textContent = e.message;
      } finally {
        if (current()) {
          const restore = document.activeElement === cancel;
          task = null;
          controls();
          if (restore && touch()) {
            const last = list.lastElementChild?.querySelector("summary");
            (action === "add" && saved() !== old && last ? last : status).focus();
          } else if (restore && action === "add") {
            field.focus();
            field.select();
          } else if (restore) (check.disabled ? field : check).focus();
        }
      }
    }

    $("showCases").onclick = () => {
      reset();
      stop();
      field.value = input.value;
      confirm.hidden = true;
      $("caseBaseline").open = false;
      list.replaceChildren();
      render();
      dialog.showModal();
      if (touch()) $("casesTitle").focus({preventScroll:true});
      else {
        field.focus({preventScroll:true});
        field.select();
      }
      dialog.scrollTop = 0;
    };
    dialog.onclose = () => { if (!dialog.open) reset(); };
    field.oninput = controls;
    add.onclick = () => runBatch("add");
    check.onclick = () => runBatch("check");
    replace.onclick = () => {
      confirm.hidden = false;
      controls();
      $("caseKeep").focus();
    };
    $("caseKeep").onclick = () => {
      confirm.hidden = true;
      controls();
      ($("caseBaseline").open ? replace : $("caseBaseline").querySelector("summary")).focus();
    };
    $("caseApply").onclick = () => runBatch("replace");
    cancel.onclick = () => {
      task?.abort();
      task = null;
      controls();
      render();
      status.textContent = "Cancelled. Saved inputs and results are unchanged.";
      (touch() ? status : field).focus();
    };
  }
  return {setup, reset, summarize, difference};
})();

if (typeof module !== "undefined") module.exports = InputCases;
