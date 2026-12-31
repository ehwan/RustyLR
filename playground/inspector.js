"use strict";

// This view never mutates a trace. A selected node belongs to one visible
// stack. Every new step invalidates its ephemeral hover and pinned selection.
const Inspector = (() => {
  let model, selected, branch, pinned, preview, chosen, expanded, mapped, positions = false;
  const open = () => !!model && $("bindingToggle").getAttribute("aria-expanded") === "true";
  const canSelect = node => open() && !!node.children;
  const generated = node => Bindings.origin(trace, node)?.generated;
  const sep = node => node.label.startsWith("$sep(");
  const label = node => !node.children ? visible(node.label)
    : open() && generated(node) && sep(node) ? "$sep" : node.label;

  // Collapse generated spines only in the drawing. Keep the stack roots,
  // user productions, separated-list boundaries and empty reductions.
  function children(node) {
    if (!open()) return node.children ?? [];
    function add(child) {
      if (!child.children?.length || !generated(child) ||
          (sep(child) && !generated(node))) return [child];
      return child.children.flatMap(add);
    }
    return node.children?.flatMap(add) ?? [];
  }

  function syncInput() {
    $("inputMark").style.transform = "translate(" + -input.scrollLeft + "px," + -input.scrollTop + "px)";
  }

  function markInput(row, reveal) {
    const mirror = $("inputMark");
    mirror.replaceChildren();
    if (row?.range) {
      const [a, b] = row.range;
      const match = element("mark", a === b ? "empty" : "", row.raw);
      mirror.append(input.value.slice(0, a), match, input.value.slice(b));
      if (reveal && !input.matches(":focus")) {
        if (match.offsetLeft < input.scrollLeft || match.offsetLeft + match.offsetWidth > input.scrollLeft + input.clientWidth)
          input.scrollLeft = match.offsetLeft - 12;
        if (match.offsetTop < input.scrollTop || match.offsetTop + 20 > input.scrollTop + input.clientHeight)
          input.scrollTop = match.offsetTop - 10;
      }
    }
    syncInput();
    const tokens = $("tokens");
    for (const [i, chip] of [...tokens.children].entries()) {
      chip.classList.toggle("bound", !!row && row.from <= i && i < row.to);
      chip.classList.toggle("insertion", !!row && row.from === i && i === row.to);
    }
    if (row && reveal) {
      const first = tokens.children[row.from], last = tokens.children[Math.max(row.to - 1, row.from)];
      const x = first.offsetLeft - tokens.firstChild.offsetLeft;
      const end = last.offsetLeft + last.offsetWidth - tokens.firstChild.offsetLeft;
      if (x < tokens.scrollLeft || end > tokens.clientWidth + tokens.scrollLeft)
        tokens.scrollLeft = x - Math.max(0, (tokens.clientWidth - end + x) / 2);
    }
  }

  function paintTree(reveal = false) {
    const hits = new Set();
    function mark(node) {
      hits.add(node);
      node.children?.forEach(mark);
    }
    if (chosen?.node) mark(chosen.node);
    let target;
    for (const [node, {button, line}] of placed) {
      const active = hits.has(node);
      button.classList.toggle("scope", node === selected);
      button.classList.toggle("bound", active);
      line?.classList.toggle("bound", active && node !== selected);
      if (active && !target) target = button;
    }
    if (reveal && target) {
      const box = target.getBoundingClientRect(), view = viewport.getBoundingClientRect();
      if (box.left < view.left || box.right > view.right || box.top < view.top || box.bottom > view.bottom)
        viewport.scrollBy(box.left - view.left + (box.width - view.width) / 2, box.top - view.top - 8);
    }
  }

  function paint(row, reveal = false) {
    chosen = row;
    const excerpt = $("bindExcerpt");
    excerpt.hidden = true;
    excerpt.textContent = "";
    for (const [btn, item] of mapped ?? []) {
      btn.classList.toggle("active", row === item);
      btn.setAttribute("aria-pressed", item === pinned);
      if (pinned === item) {
        const raw = btn.querySelector(".bindRaw");
        if (raw.scrollWidth > raw.clientWidth || /[\t\n]/.test(item.raw)) {
          excerpt.textContent = item.raw;
          excerpt.hidden = false;
        }
      }
    }
    $("bindSource").hidden = !pinned?.marks.length;
    $("bindHint").textContent = pinned ? pinned.label + " pinned · Esc or tap again to clear"
      : row ? row.label + " · Select to pin" : selected ? "Hover or focus to preview · Select to pin" : "";
    highlight(row?.marks);
    if (reveal && $("source").open) {
      const marks = [...$("color").querySelectorAll("mark")];
      const mark = marks[0];
      if (mark) {
        const bottom = marks.at(-1).offsetTop + 24;
        if (mark.offsetTop < grammar.scrollTop || bottom > grammar.scrollTop + grammar.clientHeight)
          grammar.scrollTop = mark.offsetTop - Math.min(48, Math.max(0, grammar.clientHeight - bottom + mark.offsetTop));
        if (mark.offsetLeft < grammar.scrollLeft || mark.offsetLeft + mark.offsetWidth > grammar.scrollLeft + grammar.clientWidth)
          grammar.scrollLeft = mark.offsetLeft - 12;
        scrollEditor();
      }
    }
    markInput(row, reveal);
    paintTree(reveal);
    if (selected) {
      const { written, generated } = modelInfo;
      $("bindNote").textContent = !row?.range && row ? "Partial character · exact bytes shown"
        : row?.node === null ? "Omitted item · input boundary only"
        : row?.items === null ? "Item boundaries unavailable"
        : generated && modelInfo.rows[0].items ? "Generated list · matched items only"
        : generated ? "Generated reduction · input span only"
        : !written ? "Source mapping unavailable · input span only"
        : trace.explicit_location ? "Input only · custom location unavailable"
        : written.rewritten ? "Rewritten rule · verified matches only"
        : written.partial ? "Complex action · references omitted"
        : row?.untypedList ? "Input spans only · no list result type"
        : "Source text only · Rust actions are off";
    }
  }

  function button(row, list = false) {
    const btn = element("button", "bindRow");
    mapped.set(btn, row);
    const code = element("code", "", row.label);
    const count = row.items?.length;
    const range = element("span", "bindRange", row.span);
    const value = element("code", "bindRaw", row.raw || (row.level ? "Empty item" : "Empty"));
    if (!row.raw) value.classList.add("muted");
    btn.append(code, range, value);
    if (list && row.level > 1) btn.classList.add("nested");
    if (!list && row.items) {
      btn.append(icon("next"));
      btn.setAttribute("aria-controls", "bindList");
      btn.setAttribute("aria-expanded", expanded === row);
    }
    const title = row.label + " · " + row.span + " · " + (row.raw || "Empty match") +
      (count === undefined ? "" : " · " + count + (count === 1 ? " item" : " items"));
    btn.title = title;
    // Use the visible label, range and value as the accessible name.
    btn.setAttribute("aria-description", (row.level ? "List item. " : "") +
      (count == null ? "" : count + (count === 1 ? " item. " : " items. ")) + "Toggle pin");
    const show = () => {
      if (!pinned) {
        preview = row;
        paint(row, true);
      }
    };
    const hide = () => {
      if (preview === row) { preview = null; paint(pinned); }
    };
    btn.onpointerenter = event => { if (event.pointerType !== "touch") show(); };
    btn.onpointerleave = hide;
    btn.onfocus = () => { if (btn.matches(":focus-visible")) show(); };
    btn.onblur = hide;
    btn.onclick = () => {
      stop();
      preview = null;
      pinned = pinned === row ? null : row;
      if (!list && row.items && row !== expanded) {
        expanded = row;
        showItems();
      }
      paint(pinned, true);
    };
    btn.onkeydown = event => {
      if (!["ArrowUp", "ArrowDown", "Home", "End"].includes(event.key)) return;
      event.preventDefault();
      const buttons = [...$("bindGrid").querySelectorAll("button")];
      const i = buttons.indexOf(btn);
      const next = { ArrowUp: i - 1, ArrowDown: i + 1, Home: 0, End: buttons.length - 1 }[event.key];
      buttons[next]?.focus();
    };
    return btn;
  }

  function showItems() {
    const list = $("bindList");
    for (const [btn, row] of mapped) {
      if (list.contains(btn)) mapped.delete(btn);
      else if (row.items) btn.setAttribute("aria-expanded", expanded === row);
    }
    list.replaceChildren();
    list.hidden = !expanded;
    if (!expanded) return;
    const count = expanded.items.length;
    list.append(element("div", "listHead", expanded.label + " · " + count + (count === 1 ? " item" : " items")));
    if (!count) list.append(element("span", "emptyText", "Empty list at " + expanded.node.from));
    function append(row) {
      list.append(button(row, true));
      row.items?.forEach(append);
    }
    expanded.items.forEach(append);
    list.scrollTop = 0;
  }

  let modelInfo;
  function select(node) {
    selected = node;
    pinned = preview = expanded = null;
    mapped = new Map();
    const rows = $("bindRows"), step = $("bindStep");
    rows.replaceChildren();
    $("bindTitle").textContent = node ? label(node) : "Bindings";
    $("bindBranch").textContent = "Branch " + (branch + 1);
    $("bindUnit").textContent = ({char: "Unicode scalars", u8: "UTF-8 bytes", tokens: "Token names"})[trace.mode] + " · [start, end)";
    $("bindPositions").hidden = step.hidden = !node;
    step.onclick = null;
    modelInfo = null;
    $("bindNote").textContent = "";
    if (node) {
      const event = trace.steps[node.step];
      const kind = node.inline ? "Inlined" : node.bypass != null ? "Bypass" : event.fold != null ? "Fold" : "Reduce";
      step.textContent = kind + (kind === "Reduce" ? " " : " · Step ") + (node.step + 1);
      step.title = kind === "Inlined" ? "Jump to the enclosing production that uses this symbol"
        : kind === "Bypass" ? "Jump to the transition that bypasses this forced reduction"
        : kind === "Fold" ? "Jump to the shift that builds this list" : "Jump to this reduction";
      step.append(icon("next"));
      step.setAttribute("aria-label", step.textContent + " · " + step.title);
      step.onclick = () => {
        // A node in a shared prefix can have been created on an earlier
        // traversal segment. Preserve the selected path for token seeking.
        seek(node.step, false, branch);
        if (node !== selected) select(node);
        timeline.focus({preventScroll: true});
      };
      modelInfo = model.inspect(node, positions);
      const { rows: data, hidden } = modelInfo;
      $("bindPositions").hidden = !hidden && !positions;
      $("bindPositions").setAttribute("aria-pressed", positions);
      expanded = data.find(r => r.items);
      for (const row of data) rows.append(button(row));
    } else {
      rows.append(element("p", "", "Select a nonterminal or move to a Reduce step."));
    }
    showItems();
    rows.scrollTop = 0;
    paint(expanded ?? modelInfo?.rows.find(r => r.marks.length && r.label !== "@$"));
  }

  function follow(step, n) {
    if (!open()) return;
    branch = n;
    const top = step.stack.at(-1);
    select((step.type === "reduce" || step.type === "accept" || step.type === "shift") && top?.children ? top : null);
  }
  function reset() {
    model = selected = chosen = mapped = pinned = preview = expanded = modelInfo = null;
    $("bindingToggle").hidden = $("bindingPanel").hidden = true;
    $("bindRows").replaceChildren();
    $("bindList").replaceChildren();
    $("bindStep").onclick = null;
    $("inputMark").replaceChildren();
    highlight();
  }
  function load() {
    model = Bindings.model(trace, grammar.value, input.value);
    $("bindingToggle").hidden = false;
    $("bindingPanel").hidden = !open();
    positions = false;
  }
  function setOpen(value) {
    if (open() === value) return;
    $("bindingToggle").setAttribute("aria-expanded", value);
    $("bindingPanel").hidden = !value;
    if (value) follow(trace.steps[index], tokenRoute?.branch ?? trace.steps[index].branch);
    else {
      selected = pinned = preview = null;
      paint(null);
    }
    drawTree(undefined, true);
  }
  function setup() {
    input.onscroll = syncInput;
    $("bindSource").onclick = () => {
      $("source").open = true;
      grammar.scrollIntoView({block: "center"});
      grammar.focus({preventScroll: true});
      paint(pinned, true);
    };
    $("bindPositions").onclick = () => { positions = !positions; select(selected); };
    document.addEventListener("keydown", event => {
      if (!open() || document.querySelector("dialog[open]")) return;
      if (event.key === "Escape") {
        pinned = preview = null;
        paint(null);
      }
    });
    $("bindingPanel").addEventListener("focusin", () => { if (timer) stop(); });
  }
  return { setup, load, follow, reset, select, open, setOpen, canSelect, children, label, paintTree };
})();
