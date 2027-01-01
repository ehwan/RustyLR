"use strict";

// A preview owns a separate request. Changing scope or leaving this view
// cancels the worker without changing the profile's inputs or choices.
const GrammarPreview = (() => {
  const $ = id => document.getElementById(id);
  const dialog = $("dfsProfile"), page = $("profileEdit"), home = dialog.querySelector(".profileLayout");
  const picker = $("editLocation"), back = $("backToProfile"), status = $("editStatus");
  const results = $("editResults"), table = $("editWork"), readings = $("editReadings");
  const labels = {
    same: "Same results and order", reordered: "Result order changed",
    results_changed: "Results changed", now_accepts: "Now accepts", now_rejects: "Now rejects",
    both_reject: "Both reject", failure_changed: "Failure changed"
  };
  let task, scroll, target;

  function node(tag, text, cls = "") {
    const element = document.createElement(tag);
    element.className = cls;
    element.textContent = text;
    return element;
  }

  function change(row) {
    if (row.change === "reordered") return row.first_changed ? "First result changed" : "Later results reordered";
    if (row.change === "results_changed" && row.first_changed) return "First result changed · results differ";
    return labels[row.change];
  }

  // The engine validates the exact written operands. Use only those
  // UTF-8 ranges when opening a copy, including on a line with two uses.
  function apply(source, preview) {
    const bounds = Bindings.offsets(source);
    const width = new TextEncoder().encode(preview.before).length;
    let text = "", at = 0;
    for (const {byte} of preview.edits) {
      const range = bounds(byte, byte + width);
      if (!range || range[0] < at || source.slice(...range) !== preview.before)
        throw Error("The selected pattern no longer matches. Refresh the profile.");
      text += source.slice(at, range[0]) + preview.after;
      at = range[1];
    }
    return text + source.slice(at);
  }

  function delta(before, after) {
    const cell = node("td", before + " → " + after);
    const d = after - before;
    if (d) cell.append(node("span", (d > 0 ? "+" : "−") + Math.abs(d), d > 0 ? "more" : "less"));
    return cell;
  }

  function show(report, context, edit, weights, selected) {
    const edited = apply(context.source, edit);
    const matrix = node("table", "");
    matrix.setAttribute("aria-label", "Work before and after the edit");
    const head = matrix.createTHead().insertRow();
    for (const title of ["Input", "First", "All paths", "Syntax"]) {
      const cell = node("th", title);
      cell.scope = "col";
      head.append(cell);
    }
    const body = matrix.createTBody();
    const buttons = [];
    function select(i) {
      target.previewSample = i;
      buttons.forEach((b, k) => b.setAttribute("aria-pressed", i === k));
      const row = edit.comparisons[i], text = report.samples[i].input;
      $("editInput").textContent = "Input " + (i+1) + " · " + JSON.stringify(text);
      $("editChange").textContent = change(row);
      readings.replaceChildren();
      for (const [label, side, source] of [["Original",row.before,context.source], ["Edited",row.after,edited]]) {
        const column = node("section", "");
        const title = node("div", "", "row");
        const copy = node("button", "Open copy");
        copy.setAttribute("aria-label", "Open " + label.toLowerCase() + " grammar with input " + (i+1));
        copy.onclick = () => {
          dialog.close();
          context.openCopy(label, source, text, report.start);
        };
        title.append(node("strong", label), copy);
        column.append(title);
        if (side.failure) {
          const f = side.failure;
          column.append(node("strong", "Rejected"), node("p", "Furthest position " + f.position +
            " · Expected " + (f.expected.join(", ") || "no token")));
        }
        for (const [j, result] of side.results.entries()) {
          const was = row.order[j];
          const note = label === "Edited" && (was !== j+1) ? (was ? " · was #" + was : " · new") : "";
          column.append(node("small", "Result " + (j+1) + note, note ? "moved" : ""),
            node("code", result));
        }
        column.append(node("small", side.results.length + (side.results.length === 1 ? " result" : " results") +
          " · " + side.rejected + (side.rejected === 1 ? " rejected path" : " rejected paths"), "summary"));
        readings.append(column);
      }
    }
    for (const row of edit.comparisons) {
      const {sample:i, before, after} = row;
      const tr = body.insertRow();
      const cell = node("th", "");
      cell.scope = "row";
      const button = node("button", "");
      button.append(node("b", String(i+1)), node("code", JSON.stringify(report.samples[i].input)));
      button.title = "Input " + (i+1) + " · " + JSON.stringify(report.samples[i].input);
      if (weights) button.append(node("small", "×" + weights[i]));
      buttons.push(button);
      cell.append(button);
      const syntax = node("td", change(row));
      if (row.change !== "same" && row.change !== "both_reject") syntax.className = "moved";
      tr.append(cell, delta(before.first, after.first), delta(before.all, after.all), syntax);
      tr.onclick = () => select(i);
    }
    if (edit.weighted) {
      const {first, all} = edit.weighted;
      const tr = matrix.createTFoot().insertRow();
      tr.append(node("th", "Weighted"), delta(...first), delta(...all), node("td", ""));
    }
    table.replaceChildren(matrix);
    select(selected);
    const n = edit.comparisons.filter(row => row.first_changed).length;
    status.textContent = (report.search ? "Generated examples · " : "") +
      "First result changed on " + n + " of " + buttons.length +
      (buttons.length === 1 ? " input. " : " inputs. ") +
      (weights ? "Totals use your input counts." : "No workload assumed.");
    results.hidden = false;
  }

  function close() {
    if (page.hidden) return;
    task?.abort();
    task = target = undefined;
    picker.onchange = null;
    table.replaceChildren();
    readings.replaceChildren();
    page.hidden = true;
    home.hidden = $("profileStart").disabled = false;
    dialog.scrollTop = scroll;
    if (dialog.open) $("previewEdit")?.focus({preventScroll:true});
  }

  function open(context, report, list, weights, sample, occurrence) {
    close();
    scroll = dialog.scrollTop;
    page.hidden = false;
    home.hidden = $("profileStart").disabled = true;
    $("editFrom").textContent = list.before;
    $("editTo").textContent = list.after;
    const count = list.occurrences.length;
    $("editScope").hidden = count === 1;
    const place = o => "Line " + o.line + ", col " + (o.column + 1);
    picker.replaceChildren(new Option("All " + count + " occurrences", ""),
      ...list.occurrences.map((o,i) => new Option((i+1) + " · " + place(o), i+1)));
    picker.value = occurrence ?? "";
    if (picker.selectedIndex < 0) {
      close();
      throw Error("The requested occurrence is unavailable.");
    }
    async function refresh() {
      task?.abort();
      const controller = task = new AbortController();
      const occurrence = +picker.value || undefined;
      $("editAt").textContent = (occurrence || count === 1 ? place(list.occurrences[(occurrence ?? 1)-1]) :
        count + " occurrences") + " · Original unchanged";
      target = {preview:list.before, occurrence, previewSample:target?.previewSample ?? sample};
      results.hidden = true;
      dialog.scrollTop = 0;
      status.textContent = "Rebuilding the edited grammar and replaying every input…";
      try {
        const inputs = report.samples.map(s => s.input);
        const {preview} = await RustyLR.profile(context.source, inputs, report.start, weights, target, controller.signal);
        if (controller === task) show(report, context, preview, weights, target.previewSample);
      } catch (error) {
        if (controller === task) status.textContent = "Preview inconclusive. " + error.message;
      }
    }
    back.focus({preventScroll:true});
    picker.onchange = refresh;
    return refresh();
  }
  back.onclick = close;
  dialog.addEventListener("cancel", event => {
    if (!page.hidden) {
      event.preventDefault();
      close();
    }
  });
  dialog.addEventListener("close", () => { if (!dialog.open) close(); });
  return {open, close, destination: () => target};
})();
