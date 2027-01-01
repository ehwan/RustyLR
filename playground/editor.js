"use strict";

// Work in UTF-16 offsets, the unit used by textarea selection APIs.
const GrammarEditor = (() => {
  function lineIndex(text) {
    const starts = [0];
    for (let i = text.indexOf("\n"); i >= 0; i = text.indexOf("\n", i + 1)) starts.push(i + 1);
    return starts;
  }
  function lineAt(starts, offset) {
    let low = 0, high = starts.length;
    while (low + 1 < high) {
      const mid = (low + high) >> 1;
      if (starts[mid] <= offset) low = mid;
      else high = mid;
    }
    return low;
  }
  function windowFor(starts, length, top, height, pitch) {
    const first = Math.max(0, Math.min(starts.length - 1, Math.floor(top / pitch)) - 8);
    const last = Math.min(starts.length, Math.ceil((top + height) / pitch) + 9);
    return {first, last, from:starts[first], to:starts[last] ?? length};
  }

  let text, starts, marks, rendered;
  function metrics() {
    const style = getComputedStyle(grammar);
    // Layout engines can round fractional line heights at page zoom. Measure
    // the whole scroll range to keep the last visible row aligned as well.
    const padding = parseFloat(style.paddingTop) + parseFloat(style.paddingBottom);
    const pitch = grammar.scrollHeight > grammar.clientHeight + 1
      ? (grammar.scrollHeight - padding) / starts.length : parseFloat(style.lineHeight);
    return {pitch, size:parseFloat(style.fontSize)};
  }
  function colorize(from, to) {
    const fragment = document.createDocumentFragment();
    const slice = text.slice(from, to);
    const pieces = slice.split(/(\/\/[^\n]*|%%|%\w+|'(?:\\.|[^'\\\n])*')/g);
    let offset = from;
    pieces.forEach((piece, i) => {
      const style = piece[0] === "%" ? "directive" : piece[0] === "/" ? "comment" : "literal";
      const end = offset + piece.length;
      const plain = part => fragment.append(i % 2 ? element("span", style, part) : part);
      for (const {range:[a,b], kind} of marks) {
        if (a >= end) break;
        if (b <= offset) continue;
        if (a > offset) plain(text.slice(offset, a));
        fragment.append(element("mark", kind, text.slice(Math.max(a, offset), Math.min(end, b))));
        offset = Math.min(end, b);
      }
      if (offset < end) plain(text.slice(offset, end));
      offset = end;
    });
    $("color").replaceChildren(fragment);
  }

  function scrollEditor() {
    if (!starts || !grammar.clientHeight) return;
    const {pitch, size} = metrics();
    const {first, last, from, to} = windowFor(starts, text.length, grammar.scrollTop, grammar.clientHeight, pitch);
    const y = first * pitch - grammar.scrollTop;
    $("lines").style.transform = "translateY(" + y + "px)";
    $("color").style.transform = "translate(" + -grammar.scrollLeft + "px," + y + "px)";
    if (rendered?.first === first && rendered.last === last && rendered.size === size) return;
    rendered = {first, last, size};
    const gutter = Math.max(35, Math.ceil(String(starts.length).length * size * .65) + 17);
    grammar.parentElement.style.setProperty("--gutter", gutter + "px");
    const numbers = Array.from({length:last - first}, (_, n) => first + n + 1);
    const selected = marks.find(m => m.kind === "target");
    const row = selected ? lineAt(starts, selected.range[0]) - first : -1;
    if (row >= 0 && row < numbers.length)
      $("lines").replaceChildren(row ? numbers.slice(0, row).join("\n") + "\n" : "",
        element("span", "activeLine", numbers[row]), "\n" + numbers.slice(row + 1).join("\n"));
    else $("lines").textContent = numbers.join("\n");
    // A single line can be as large as the file. Let the native textarea
    // draw it, preserving tabs and Unicode widths without a second copy.
    const plain = to - from > 32768;
    grammar.parentElement.classList.toggle("plainText", plain);
    if (plain) $("color").replaceChildren();
    else colorize(from, to);
  }

  function reveal([a, b]) {
    const {pitch} = metrics();
    const top = lineAt(starts, a) * pitch, bottom = (lineAt(starts, b) + 1) * pitch + 24;
    if (top < grammar.scrollTop || bottom > grammar.scrollTop + grammar.clientHeight)
      grammar.scrollTop = top - Math.min(pitch * 2, Math.max(0, grammar.clientHeight - bottom + top));
  }
  function highlight(spans = [], show = false) {
    const source = grammar.value;
    if (text !== source) {
      text = source;
      starts = lineIndex(text);
    }
    rendered = null;
    marks = spans.slice().sort((a, b) => a.range[0] - b.range[0]);
    if (show && marks.length && grammar.clientHeight) reveal([marks[0].range[0], marks.at(-1).range[1]]);
    scrollEditor();
    if (show) {
      // Long lines use the native text layer. Measure a prefix only during
      // a jump, with the same shaping and tab stops as the textarea.
      const plain = grammar.parentElement.classList.contains("plainText") && marks.length;
      if (plain) {
        const a = marks[0].range[0];
        $("color").replaceChildren(text.slice(starts[lineAt(starts, a)], a), element("mark", "", "\u200b"));
      }
      const mark = $("color").querySelector("mark");
      if (mark && (mark.offsetLeft < grammar.scrollLeft ||
          mark.offsetLeft + mark.offsetWidth > grammar.scrollLeft + grammar.clientWidth)) {
        grammar.scrollLeft = mark.offsetLeft - 12;
        scrollEditor();
      }
      if (plain) $("color").replaceChildren();
    }
  }
  function target(range) {
    if (statePanel.open) statePanel.close();
    $("source").open = true;
    grammar.focus();
    grammar.setSelectionRange(...range);
    grammar.scrollLeft = 0;
    highlight([{range, kind:"target"}], true);
  }
  function selectLine(line, column, pattern) {
    const i = Math.max(0, Math.min(starts.length, line) - 1);
    const from = starts[i] + (column ?? 0);
    if (pattern && text.startsWith(pattern, from)) return target([from, from + pattern.length]);
    target([starts[i], i + 1 < starts.length ? starts[i + 1] - 1 : text.length]);
  }

  function declarations(source, rows, positions) {
    const bounds = Bindings.offsets(source);
    return rows.flatMap(row => {
      const range = bounds(...row.range);
      if (!range) return [];
      return [{...row, range, line:lineAt(positions, range[0]) + 1}];
    });
  }

  // Resolve only when requested. A stale promise can never target a new file.
  let lookup, request = 0;
  async function outline(source) {
    if (lookup?.source === source) return lookup.rows;
    const positions = starts;
    const sites = await engine().outline(source);
    const rows = declarations(source, sites, positions);
    if (source === text) lookup = {source, rows};
    return rows;
  }

  function insert(name) {
    const {selectionStart:a, selectionEnd:b, value} = input;
    const before = a && !/\s/.test(value[a - 1]) ? " " : "";
    const after = b < value.length && !/\s/.test(value[b]) ? " " : "";
    const token = before + name + after;
    input.focus();
    // Preserve the native undo stack where insertText is available.
    if (!document.execCommand?.("insertText", false, token)) {
      input.setRangeText(token, a, b, "end");
      input.dispatchEvent(new Event("input", {bubbles:true}));
    }
  }

  async function search(tokens, initial = "") {
    stop();
    const id = ++request, source = text, entry = active;
    const dialog = $("findDialog"), field = $("findTerm"), list = $("findResults");
    const current = () => id === request && entry === active && text === source && dialog.open;
    let rows = [], error, loading = true;
    $("findTitle").textContent = tokens ? "Insert token" : "Go to declaration or line";
    field.placeholder = tokens ? "Filter token names" : "Rule, %start, %token or line number";
    field.value = initial;
    function draw() {
      list.replaceChildren();
      const query = field.value.trim().toLowerCase();
      const numeric = !tokens && /^\d+$/.test(query);
      const matches = numeric ? (+query >= 1 && +query <= starts.length ? [{kind:"Line", line:+query}] : []) :
        rows.filter(row => (row.kind + " " + row.name).toLowerCase().includes(query));
      $("findSummary").textContent = numeric ? "Lines 1–" + starts.length : loading ? "Reading declarations…" :
        error || (matches.length ? matches.length + (matches.length === 1 ? " match" : " matches") +
          (tokens ? " · Inserts at the selection" : " · " + starts.length + " lines") :
          tokens ? "No matching token." : "No matching declaration. Enter a line number.");
      function result({kind, name, line, range}, i) {
        const button = element("button", "");
        const shown = name ?? text.slice(starts[line - 1], Math.min(starts[line] ?? text.length, starts[line - 1] + 120));
        button.append(element("span", "", kind), element("code", "", shown || "Blank line"),
          element("span", "", line ? "Line " + line : ""));
        button.tabIndex = i ? -1 : 0;
        button.onclick = () => {
          if (!current()) return;
          dialog.close();
          if (tokens) insert(name);
          else if (range) target(range);
          else selectLine(line);
        };
        list.append(button);
      }
      // A generated grammar can have many thousands of declarations.
      // Keep the initial result set small without limiting search.
      function page(start) {
        const end = Math.min(start + 80, matches.length);
        for (let i = start; i < end; i++) result(matches[i], i);
        if (end >= matches.length) return;
        const more = element("button", "more", "Show more (" + (matches.length - end) + " remaining)");
        more.tabIndex = -1;
        more.onclick = () => {
          more.remove();
          page(end);
          list.querySelector("[tabindex='0']")?.setAttribute("tabindex", "-1");
          list.children[end].tabIndex = 0;
          list.children[end].focus();
        };
        list.append(more);
      }
      page(0);
      list.scrollTop = 0;
    }
    field.oninput = draw;
    field.onkeydown = event => {
      if (event.isComposing || !["Enter", "ArrowDown"].includes(event.key)) return;
      // The action focuses a textarea. Consume the key before it can insert
      // a newline into the newly selected source range.
      event.preventDefault();
      if (event.key === "Enter") list.firstElementChild?.click();
      if (event.key === "ArrowDown") list.firstElementChild?.focus();
    };
    list.onkeydown = event => {
      const row = event.target;
      const next = {ArrowUp:row.previousElementSibling ?? field, ArrowDown:row.nextElementSibling,
        Home:list.firstElementChild, End:list.lastElementChild}[event.key];
      if (!next) return;
      event.preventDefault();
      row.tabIndex = -1;
      if (next !== field) next.tabIndex = 0;
      else list.firstElementChild.tabIndex = 0;
      next.focus();
    };
    draw();
    dialog.showModal();
    field.focus();
    field.select();
    try {
      rows = await outline(source);
      if (tokens) rows = [...rows.filter(row => row.kind === "%token"), {name:"<Others>", kind:"Fallback"}];
    } catch (err) {
      error = (tokens ? "" : "Enter a line number. ") + err.message;
    }
    loading = false;
    // A line jump is usable immediately. Keep its button and keyboard focus.
    if (current() && (tokens || !/^\d+$/.test(field.value.trim()))) draw();
  }
  async function showRule(name, dialog, current = () => $("railRule").value === name) {
    const source = text, entry = active, id = ++request;
    let match;
    try {
      match = (await outline(source)).find(row => row.kind === "Rule" && row.name === name);
    } catch { /* Keep line navigation available if declarations cannot be read. */ }
    if (request !== id || entry !== active || source !== text || !dialog.open || !current()) return;
    dialog.close();
    if (dialog === railroad && analysis.open) analysis.close();
    if (match) target(match.range);
    else search(false, name);
  }

  function draft() {
    return {grammar:grammar.value, input:input.value, start:startRule.value || selectedStart};
  }
  function modified(entry, current) {
    const normalize = value => (value ?? "").replace(/\r\n?/g,"\n");
    return normalize(entry.grammar) !== current.grammar || normalize(entry.input) !== current.input ||
      !!(current.start && current.start !== (entry.start ?? entry.defaultStart));
  }
  function status(edit = false) {
    if (!active) return;
    if (edit) delete active.undo;
    const reset = $("reset"), dirty = modified(active, draft());
    reset.classList.toggle("modified", dirty);
    reset.classList.toggle("undo", !!active.undo);
    reset.title = active.undo ? "Undo reset" : dirty ? "Reset edited grammar and input" : "Restore original grammar and input";
    reset.setAttribute("aria-label", active.undo ? "Undo reset" : dirty ? "Reset edited grammar and input" : "Reset");
    reset.querySelector("span").textContent = active.undo ? "Undo reset" : "Reset";
    $("lineCount").textContent = starts.length + (starts.length === 1 ? " line" : " lines");
    $("insertToken").hidden = mode !== "tokens";
    $("inputMode").textContent = mode === "tokens" ? "Token names" : mode === "u8" ? "UTF-8 bytes" : mode === "char" ? "Characters" : "";
  }
  function reset() {
    if (!active) return;
    if (active.undo) {
      active.draft = active.undo;
      active.diagramRule = active.undo.diagramRule;
      delete active.undo;
      loadExample();
    } else {
      const current = draft();
      if (modified(active, current)) active.undo = {...current, diagramRule:active.diagramRule};
      loadExample(true);
    }
  }

  function setupDivider() {
    const bar = $("editorDivider"), main = bar.parentElement;
    let preferred, measured, min, max, drag;
    function resize() {
      if (!bar.clientWidth) return;
      min = 305;
      max = Math.max(min, Math.floor(Math.min(main.clientWidth * .5, main.clientWidth - 695)));
      if (preferred == null) main.style.removeProperty("--editor-width");
      else main.style.setProperty("--editor-width", Math.round(Math.max(min, Math.min(max, preferred))) + "px");
      measured = $("settings").offsetWidth;
      bar.setAttribute("aria-valuemin", min);
      bar.setAttribute("aria-valuemax", max);
      bar.setAttribute("aria-valuenow", measured);
      bar.setAttribute("aria-valuetext", measured + " pixels");
    }
    bar.onpointerdown = event => {
      if (event.button !== 0) return;
      drag = {x:event.clientX, width:measured};
      bar.setPointerCapture(event.pointerId);
    };
    bar.onpointermove = event => {
      if (!drag || !bar.hasPointerCapture(event.pointerId)) return;
      preferred = drag.width + event.clientX - drag.x;
      resize();
    };
    bar.onlostpointercapture = () => { drag = null; };
    bar.ondblclick = () => { preferred = null; resize(); };
    bar.onkeydown = event => {
      const width = {Home:min, End:max, ArrowLeft:measured - 16, ArrowRight:measured + 16}[event.key];
      if (width == null) return;
      event.preventDefault();
      preferred = width;
      resize();
    };
    new ResizeObserver(resize).observe(bar);
    new ResizeObserver(resize).observe(main);
    resize();
  }

  function setup() {
    grammar.onscroll = scrollEditor;
    grammar.addEventListener("select", () => {
      const found = marks?.find(mark => mark.kind === "target");
      if (found && (found.range[0] !== grammar.selectionStart || found.range[1] !== grammar.selectionEnd)) highlight();
    });
    grammar.onkeydown = event => {
      if ((event.ctrlKey || event.metaKey) && event.key.toLowerCase() === "g" && !event.isComposing) {
        event.preventDefault();
        search(false);
      }
    };
    $("findRule").onclick = () => search(false);
    $("insertToken").onclick = () => search(true);
    $("reset").onclick = reset;
    new ResizeObserver(scrollEditor).observe(grammar);
    setupDivider();
  }

  return {setup, highlight, scrollEditor, selectLine, status, draft, showRule,
    lineIndex, lineAt, windowFor, declarations, modified};
})();
const {highlight, selectLine} = GrammarEditor;
if (typeof module !== "undefined") module.exports = GrammarEditor;
