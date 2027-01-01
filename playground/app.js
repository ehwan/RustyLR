"use strict";

const $ = id => document.getElementById(id);
function element(tag, className, text) {
  const el = document.createElement(tag);
  if (className) el.className = className;
  if (text !== undefined) el.textContent = text;
  return el;
}

const icons = {
  search: "M17 10a7 7 0 1 1-14 0 7 7 0 1 1 14 0M15 15l6 6",
  bindings: "M8 4H4v16h4M16 4h4v16h-4M9 10h6M9 14h6",
  link: "M10 13a5 5 0 0 0 7 0l4-4a5 5 0 0 0-7-7l-2 2M14 11a5 5 0 0 0-7 0l-4 4a5 5 0 0 0 7 7l2-2",
  book: "M12 6Q7 3 2 5v15q5-2 10 1 5-3 10-1V5q-5-2-10 1v15",
  github: "M9 22v-3c-4 1-4-2-6-3m12 6v-4q0-2-1-2c4-.5 7-2 7-7q0-2-2-4 1-2 0-4l-4 2q-3-1-6 0L5 1Q4 3 5 5 3 7 3 9c0 5 3 6.5 7 7q-1 0-1 3",
  reset: "M3 5v6h6M3 11a9 9 0 1 1 2 7",
  code: "m6 7-5 5 5 5M18 7l5 5-5 5M14 3l-4 18",
  input: "M9 3h6m-3 0v18m-3 0h6M5 6H2v12h3M19 6h3v12h-3",
  down: "m6 9 6 6 6-6",
  open: "M3 18V5h7l2 3h8v3M2 19l3-8h17l-3 8z",
  save: "M12 3v12m-5-5 5 5 5-5M3 15v5h18v-5",
  compare: "M3 7h18m-5-5 5 5-5 5M21 17H3m5-5-5 5 5 5",
  analyze: "M9 6h10M9 12h10M9 18h10M2 5l2 2 3-4M2 11l2 2 3-4M2 17l2 2 3-4",
  rail: "M2 7h20M2 7c6 0 1 10 7 10h6c6 0 1-10 7-10M11 4l3 3-3 3",
  tree: "M9 2h6v5H9zM2 17h6v5H2zM16 17h6v5h-6zM12 7v5m-7 5v-5h14v5",
  fork: "M6 8v8m0-1c0-6 12-2 12-7M3 5a3 3 0 1 0 6 0 3 3 0 1 0-6 0M3 19a3 3 0 1 0 6 0 3 3 0 1 0-6 0M15 5a3 3 0 1 0 6 0 3 3 0 1 0-6 0",
  minus: "M5 12h14",
  plus: "M5 12h14M12 5v14",
  fit: "M9 3H3v6M15 3h6v6M9 21H3v-6M15 21h6v-6",
  first: "M4 4v16M20 5 9 12l11 7z",
  prev: "M6 5v14M18 5 8 12l10 7z",
  next: "M18 5v14M6 5l10 7-10 7z",
  play: "M6 4v16l13-8z",
  pause: "M6 5h4v14H6zM14 5h4v14h-4z",
  close: "M6 6l12 12M6 18 18 6",
  check: "m5 12 5 5L20 7",
};
function svg(tag, attrs) {
  const el = document.createElementNS("http://www.w3.org/2000/svg", tag);
  for (const [key, value] of Object.entries(attrs)) el.setAttribute(key, value);
  return el;
}
function icon(name) {
  const filled = ["play", "pause"].includes(name);
  const el = svg("svg", { "aria-hidden": true, width: 19, height: 19, viewBox: "0 0 24 24",
    stroke: "currentColor", "stroke-width": 1.9, "stroke-linecap": "round",
    "stroke-linejoin": "round", fill: filled ? "currentColor" : "none" });
  el.append(svg("path", { d: icons[name] }));
  return el;
}
for (const el of document.querySelectorAll("[data-icon]")) el.append(icon(el.dataset.icon));

let trace, index, zoom, actualScale, timer, resolution;
const grammar = $("grammar"), input = $("input"), timeline = $("timeline");
const whitespace = new Map([[" ", "␣"], ["\t", "⇥"], ["\n", "↵"], ["\r", "␍"]]);
const visible = char => whitespace.get(char) ?? String(char);
const token = (pos = trace.steps[index].pos) =>
  pos === trace.chars.length ? "EOF" : trace.mode === "tokens" ? trace.chars[pos] : "'" + visible(trace.chars[pos]) + "'";
const symbolLabel = s => s.startsWith("'") ? "'" + visible(s.slice(1, -1)) + "'" : s;
const expectedLabel = s => s === "eof" || s === "$" ? "EOF" : symbolLabel(s);
const production = rule => rule.lhs + " → " + (rule.rhs.map(symbolLabel).join(" ") || "ε");

// Reserve disjoint intervals so even asymmetric subtrees cannot overlap.
const collapsed = new Set();
const gap = () => Inspector.open() ? (viewWidth <= 580 ? 8 : 14) : viewWidth <= 540 ? 16 : 44;
const space = items => items.reduce((sum, c) => sum + c.span + gap(), -gap());
function measure(node, focus = false, skipped = false) {
  const all = node.children ?? [];
  const folded = !Inspector.open() && !focus && collapsed.has(node);
  const shown = folded ? [] : focus ? Recovery.paths(node) : Inspector.children(node);
  const children = shown.map(child => measure(child, focus, focus && !all.includes(child)));
  const depth = children.length ? 1 + Math.max(...children.map(child => child.depth)) : 0;
  const label = Inspector.label(node);
  const width = node.children ? Math.max(folded ? 154 : 74, label.length * 11 + 28) : Math.max(Inspector.open() ? 36 : 42, label.length * 11 + 22);
  const span = Math.max(width, space(children));
  const first = children[0], last = children.at(-1);
  // Center the parent over the outer child nodes, even if one subtree
  // stretches much further than the other.
  const mid = children.length ? (span + first.center - last.span + last.center) / 2 : span / 2;
  const center = Math.max(width / 2, Math.min(mid, span - width / 2));
  return { node, width, span, children, center, depth, skipped, folded };
}

function inspect(node, discarded = false) {
  $("inspect").hidden = !node;
  for (const [i, chip] of [...$("tokens").children].entries()) {
    chip.classList.toggle("selected", Boolean(node && i >= node.from && i < node.to));
  }
  if (!node) return;
  const step = trace.steps[node.step];
  const list = Bindings.listText(trace, node);
  $("inspect").textContent = (list ? node.label + " " + list : node.binding ? "Synthetic error · @error " + Recovery.range(node)
    : node.inline ? "Inlined " + node.label
    : node.bypass != null ? "Bypass " + production(trace.rules[node.bypass])
    : step.fold != null && node.children ? "Fold " + production(trace.rules[step.fold])
    : step.rule ? production(step.rule) : "Shift " + token(node.from))
    + "  ·  Step " + (node.step + 1) + (!discarded && Inspector.canSelect(node) ? "  ·  Select to inspect" : "  ·  Select to jump")
    + (Inspector.declaration(node) ? "  ·  D for diagram" : "");
}

// The Rust trace reuses the same node objects across steps. Match by identity
// so equal labels in different subtrees never move into each other's place.
const placed = new Map();
let movingToken, viewWidth, viewHeight;
function center(el) {
  const box = el.getBoundingClientRect();
  return { x: box.left + box.width / 2, y: box.top + box.height / 2, width: box.width };
}

function beforeStep(step, reverse) {
  const phase = step.phase;
  if ((!phase && !["shift", "reduce"].includes(step.type)) || !Element.prototype.animate ||
      matchMedia("(prefers-reduced-motion: reduce)").matches) return;
  const nodes = new Map();
  for (const [node, { button }] of placed) nodes.set(node, center(button));
  // A synthetic shift never draws a real token from the input. The same
  // animation on rewind would incorrectly send a synthetic symbol back.
  if (phase) return { nodes, phase, reverse };
  if (reverse) return { nodes, undo: step.stack.at(-1), scale: actualScale };
  const input = step.type === "shift" && center($("tokens").children[step.pos - 1]);
  return { nodes, input };
}

function animateStep(top, before) {
  const duration = 760 / Number($("speed").value);
  const slide = { duration: duration * .52, easing: "ease-in-out" };
  // Read all final positions before writing transforms to the diagram.
  const positions = new Map();
  for (const [node, { button }] of placed) positions.set(node, center(button));
  const target = positions.get(top);
  for (const [node, { button, line }] of placed) {
    const old = before.nodes.get(node);
    if (!old) continue;
    const now = positions.get(node);
    if (old.x === now.x && old.y === now.y && old.width === now.width) continue;
    const delta = (old.x - now.x) / actualScale + "px " + (old.y - now.y) / actualScale + "px";
    const move = [{ translate: delta, scale: String(old.width / now.width) }, { translate: "0px 0px", scale: "1" }];
    button.animate(move, slide);
    if (line && !line.classList.contains("hot")) {
      // The incoming edge travels with the existing subtree.
      line.style.transformOrigin = button.style.left + " " + button.style.top;
      line.animate(move, slide);
    }
  }
  if (before.phase) {
    // Moving the detached nodes above keeps the whole removed subtree
    // visible on unwind. Distinguish insertion from a real input shift.
    const button = placed.get(top)?.button;
    if (!before.reverse && before.phase === "insert")
      button?.animate([{ opacity: 0, translate: "0 -16px" }, { opacity: 1, translate: "0 0" }], slide);
    if (!before.reverse && before.phase === "absorb")
      button?.animate([{ boxShadow: "0 0 0 10px #b089ed99" }, { boxShadow: "0 0 0 5px #e5d9fc" }], slide);
    return;
  }
  if (before.undo) {
    // Undo a shift by returning the leaf to its input position. Undo a
    // reduction by removing the parent as the child roots spread apart.
    const node = before.undo, from = before.nodes.get(node);
    const ghost = element("span", "node moving" + (node.children ? "" : " leaf"), visible(node.label));
    movingToken = ghost;
    ghost.setAttribute("aria-hidden", "true");
    ghost.style.left = from.x + "px";
    ghost.style.top = from.y + "px";
    ghost.style.width = from.width / before.scale + "px";
    const destination = node.children ? from : center($("tokens").children[node.from]);
    const offset = (destination.x - from.x) + "px " + (destination.y - from.y) + "px";
    document.body.append(ghost);
    ghost.animate([{ scale: String(before.scale), opacity: 1 },
      { translate: offset, scale: node.children ? ".45" : ".72", opacity: 0 }],
      { duration: duration * (node.children ? .45 : .8), easing: "ease-in" }
    ).onfinish = () => ghost.remove();
    return;
  }
  const current = placed.get(top).button;
  if (top.children) {
    // Draw the new edges from the previous stack roots up to the parent.
    for (const child of Inspector.children(top)) {
      if (!placed.has(child)) continue; // The parent can still be collapsed on replay.
      const { button, line } = placed.get(child);
      button.animate([{ boxShadow: "0 0 0 5px #f48e52" }, { boxShadow: "0 0 0 4px #f9bb9480" }], { duration });
      line.setAttribute("pathLength", 1);
      line.animate([{ strokeDasharray: "1", strokeDashoffset: "-1" },
        { strokeDasharray: "1", strokeDashoffset: "0" }],
        { delay: duration * .45, duration: duration * .35, fill: "backwards" });
    }
  } else {
    // A fixed overlay can cross the boundary of the scrollable tree.
    const chip = element("span", "node leaf moving", visible(top.label));
    chip.setAttribute("aria-hidden", "true");
    chip.style.left = target.x + "px";
    chip.style.top = target.y + "px";
    chip.style.width = current.style.width;
    document.body.append(chip);
    movingToken = chip;
    const offset = (before.input.x - target.x) + "px " + (before.input.y - target.y) + "px";
    const flight = chip.animate([{ translate: offset, scale: ".72" },
      { translate: "0px 0px", scale: String(actualScale) }],
      { duration: duration * .76, easing: "ease-in-out" });
    flight.onfinish = () => chip.remove();
  }
  const reveal = top.children?.length === 0 ? .16 : .67;
  current.animate([{ opacity: 0, scale: ".7" }, { opacity: 0, scale: ".7", offset: reveal },
    { opacity: 1, scale: "1.1", offset: .87 }, { opacity: 1, scale: "1" }], { duration });
}

function showStackChange(step) {
  if (Recovery.stack(step)) return;
  const bar = $("stackChange");
  bar.hidden = step.type !== "reduce" && step.type !== "shift";
  if (bar.hidden) return;
  const top = step.stack.at(-1);
  bar.replaceChildren();
  // Source aliases can wrap the result. The stack change must show
  // the symbols consumed by this table, including the final fold token.
  const folded = step.fold != null;
  const production = folded ? trace.rules[step.fold] : step.rule;
  if (production) {
    const width = production.rhs.length - Number(folded);
    const previous = trace.steps[index - 1].stack;
    bar.append(folded ? "Stack + input" : "Stack");
    if (!production.rhs.length) bar.append("ε");
    for (const node of previous.slice(previous.length - width)) {
      bar.append(element("code", node.children ? "" : "leaf", visible(node.stackLabel ?? node.label)));
    }
    if (folded) bar.append(element("code", "leaf", visible(trace.chars[step.pos - 1])));
    bar.append("→");
  } else {
    bar.append("Input", element("code", "leaf", visible(trace.chars[step.pos - 1])), "→ Stack");
  }
  bar.append(element("code", "result", visible(top.stackLabel ?? top.label)));
  bar.scrollLeft = bar.scrollWidth;
}

function centerNode(node, force = false) {
  const button = placed.get(node)?.button;
  if (!button) return;
  const box = button.getBoundingClientRect(), view = $("viewport");
  const bounds = view.getBoundingClientRect();
  if (force || box.right > bounds.right || box.left < bounds.left ||
      box.top < bounds.top || box.bottom > bounds.bottom) {
    view.scrollBy(box.left + box.width / 2 - bounds.left - view.clientWidth / 2,
      box.top + box.height / 2 - bounds.top - view.clientHeight / 2);
  }
}

function toggleSubtree(node) {
  if (collapsed.has(node)) collapsed.delete(node);
  else collapsed.add(node);
  drawTree();
  placed.get(node).button.focus({ preventScroll: true });
  centerNode(node, true);
}

function drawTree(before, follow = false) {
  movingToken?.remove();
  movingToken = null;
  placed.clear();
  const view = $("viewport"), tree = $("tree");
  const { scrollLeft, scrollTop, clientWidth, clientHeight } = view;
  viewWidth = clientWidth;
  viewHeight = clientHeight;
  tree.replaceChildren();
  view.tabIndex = -1;
  $("centerTree").hidden = true;
  inspect(null);
  tree.style.width = tree.style.height = "";
  if (!trace) return;
  const { stack, type, repair } = trace.steps[index];
  const discarded = trace.steps[index].discarded ?? repair?.ghosts ?? [];
  for (const id of ["fit", "plus", "minus"]) $(id).disabled = !stack.length && !discarded.length;
  if (!stack.length && !discarded.length) {
    tree.append(element("p", "", type === "reject" ? "No matching transition" : "Empty stack · next " + token()));
    $("scale").textContent = "100%";
    if (before?.undo) animateStep(null, before);
    return;
  }
  const focus = trace.canFocus && $("focusErrors").getAttribute("aria-pressed") === "true" &&
    (trace.steps[index].ranges.length || repair?.from != null);
  const forest = stack.map(node => measure(node, focus));
  const ghosts = discarded.map(node => measure(node, focus));
  const live = Math.max(space(forest), repair ? 50 : 0) + 48;
  const history = ghosts.length ? Math.max(126, space(ghosts) + 46) : 0;
  const width = live + (history ? history + 36 : 0);
  const depth = Math.max(...[...forest, ...ghosts].map(t => t.depth));
  const compact = depth > 0 && !focus && !repair && !Inspector.open() && (depth * 90 + 78) * .76 > clientHeight;
  const pitch = focus ? 74 : Inspector.open() ? 72 :
    compact ? Math.min(90, Math.max(56, (clientHeight / .76 - 56) / depth)) : 90;
  const height = depth * pitch + (repair ? 132 : compact ? 56 : 78);
  const fit = Math.min(1, clientWidth / width, clientHeight / height);
  // Auto-size short traces for reading. Explicit Fit can shrink further to
  // show a complete overview. Manual zoom remains stable across steps.
  const scale = zoom === "fit" ? fit : zoom ?? Math.max(Inspector.open() ? .43 : focus ? .44 : repair ? .55 : .76, fit);
  const overflow = width * scale > clientWidth + 1 || height * scale > clientHeight + 1;
  $("centerTree").hidden = !overflow;
  const ratio = zoom && actualScale ? scale / actualScale : 1;
  actualScale = scale;
  $("minus").disabled = scale <= Math.min(.4, fit);
  $("plus").disabled = scale >= 4;
  $("scale").textContent = Math.round(scale * 100) + "%";
  tree.style.width = Math.ceil(width * scale) + "px";
  tree.style.height = Math.ceil(height * scale) + "px";
  const box = element("div", "");
  box.style.width = width * scale + "px";
  box.style.height = height * scale + "px";
  const diagram = element("div", "diagram");
  diagram.style.transform = "scale(" + scale + ")";
  const edges = svg("svg", { width, height, "aria-hidden": true });
  diagram.append(edges);
  const active = stack.at(-1);
  const operands = new Set(active ? Inspector.children(active) : []);
  const first = active ?? discarded[0];
  let tabStop;
  // Folding only affects the ordinary tree. Recovery and Bindings always
  // need their complete set of targets, including discarded subtrees.
  const canFold = !Inspector.open() && !trace.attempts.length && !focus &&
    (fit < .76 || collapsed.size > 0);
  function place(items, left, y, parentX, ghost = false, parent) {
    for (const [i, { node, children, width, span, center, skipped, depth, folded }] of items.entries()) {
      // Center an infix token on its parent when its neighbors allow it.
      let x = left + center;
      if (items.length === 3 && items[1].node === node && !node.children && parentX !== undefined) {
        const [a, , b] = items;
        const low = left - gap() - a.span + a.center + (a.width + width) / 2 + Math.min(18, gap());
        const high = left + span + gap() + b.center - (b.width + width) / 2 - Math.min(18, gap());
        x = Math.max(low, Math.min(parentX, high));
      }
      let line;
      if (parentX !== undefined) {
        const mid = y - pitch / 2;
        line = svg("path", { d: "M " + parentX + " " + (y - pitch)
          + " C " + parentX + " " + (mid + 22) + " " + x + " " + (mid - 22) + " " + x + " " + y });
        if (ghost) line.classList.add("lost");
        else if (operands.has(node)) line.classList.add("hot");
        if (skipped) line.classList.add("skipped");
        edges.append(line);
      }
      const label = Inspector.label(node);
      const btn = element("button", "node" + (node.children ? "" : " leaf")
        + (node === active ? " current" : ""), label);
      if (node.inline || node.bypass != null) btn.classList.add("substituted");
      if (skipped) btn.title = "Dotted edge · Intermediate symbols hidden";
      if (ghost) btn.classList.add("lost");
      if (node.binding && (!ghost || trace.steps[index].ranges.some(row => row.node === node))) {
        btn.classList.add("synthetic");
        btn.append(element("small", "", Recovery.range(node)));
      } else if (!ghost && repair?.resumed === node.from && !node.children) btn.classList.add("synced");
      placed.set(node, { button: btn, line });
      if (type === "reduce" && line?.classList.contains("hot")) btn.classList.add("operand");
      btn.style.left = x + "px";
      btn.style.top = y + "px";
      btn.style.width = width + "px";
      btn.setAttribute("aria-label", (ghost ? "Discarded " : "") +
        (node.binding ? "Synthetic " : node.children ? "Nonterminal " : "Token ") + btn.textContent
        + ", positions [" + node.from + ", " + node.to + "), " + (!ghost && Inspector.canSelect(node) ? "inspect at step " : "jump to step ") + (node.step + 1));
      function preview(selected) {
        inspect(selected ? node : null, ghost);
        for (const { line } of placed.values()) line?.classList.remove("traced");
        function mark(part) {
          placed.get(part)?.line?.classList.add("traced");
          part.children?.forEach(mark);
        }
        if (selected) mark(node);
      }
      btn.tabIndex = node === first ? 0 : -1;
      if (node === first) tabStop = btn;
      btn.onfocus = () => {
        tabStop.tabIndex = -1;
        tabStop = btn;
        btn.tabIndex = 0;
        preview(true);
      };
      btn.onpointerenter = () => preview(true);
      btn.onpointerleave = btn.onblur = () => preview(false);
      btn.onclick = () => {
        if (ghost || !Inspector.canSelect(node)) return jumpTo(node.step);
        stop();
        preview(false);
        Inspector.select(node);
      };
      diagram.append(btn);
      const foldable = canFold && (depth > 1 || folded);
      if (foldable) {
        const toggle = element("button", "treeFold", folded ? "+" : "−");
        toggle.style.left = x + width / 2 - 5 + "px";
        toggle.style.top = y - 15 + "px";
        toggle.tabIndex = -1;
        toggle.title = (folded ? "Expand " : "Collapse ") + label + " (C)";
        toggle.setAttribute("aria-label", toggle.title);
        btn.setAttribute("aria-expanded", !folded);
        btn.setAttribute("aria-keyshortcuts", "c");
        if (folded) {
          const count = node => Inspector.children(node).reduce((n, child) => n + 1 + count(child), 0);
          const caption = count(node) + " hidden · " + node.from + ".." + node.to;
          btn.append(element("small", "", caption));
          btn.setAttribute("aria-label", btn.getAttribute("aria-label") + ", " + caption);
        }
        toggle.onclick = () => toggleSubtree(node);
        diagram.append(toggle);
      }
      const declaration = Inspector.declaration(node);
      if (declaration) btn.setAttribute("aria-keyshortcuts", "D");
      btn.onkeydown = event => {
        if (event.ctrlKey || event.metaKey || event.altKey) return;
        if (declaration && event.key.toLowerCase() === "d") {
          event.preventDefault();
          if (!event.repeat) Diagrams.open(declaration);
          return;
        }
        if (foldable && event.key.toLowerCase() === "c") return toggleSubtree(node);
        const moves = { ArrowUp: parent, ArrowDown: children[0]?.node,
          ArrowLeft: items[i - 1]?.node ?? (!parent && ghost ? active : undefined),
          ArrowRight: items[i + 1]?.node ?? (!parent && !ghost ? discarded[0] : undefined), Home: first };
        if (!Object.hasOwn(moves, event.key)) return;
        event.preventDefault();
        const next = moves[event.key];
        placed.get(next)?.button.focus({ preventScroll: true });
        centerNode(next);
      };
      place(children, left + (span - space(children)) / 2, y + pitch, x, ghost, node);
      left += span + gap();
    }
  }
  const y = repair ? 58 : compact ? 28 : 39;
  place(forest, (live - space(forest)) / 2, y);
  if (history) {
    // Show the removed forest as a sibling outside the active tree. It
    // never becomes a child of the synthetic terminal or part of Context.
    const left = live + 18;
    const box = element("div", "discarded");
    box.style.left = left + "px";
    box.style.width = history + "px";
    box.style.height = (focus ? 124 : 102) + pitch * Math.max(...ghosts.map(n => n.depth)) + "px";
    box.append(element("span", "", "Discarded"));
    diagram.prepend(box);
    place(ghosts, left + (history - space(ghosts)) / 2, y, undefined, true);
  }
  box.append(diagram);
  tree.append(box);
  // Clearing the diagram can reset scroll offsets during layout.
  view.scrollTo((scrollLeft + clientWidth / 2) * ratio - clientWidth / 2,
    (scrollTop + clientHeight / 2) * ratio - clientHeight / 2);
  if (follow) centerNode(first);
  $("centerTree").onclick = () => centerNode(first, true);
  // Focused paths can omit operands of a reduction. Animate moves only
  // with the full operand set or a non-reducing recovery step.
  if (before && (!focus || before.phase)) animateStep(active, before);
  Inspector.paintTree();
}

// Each path enters 32px below its top. Nested choices and loops can make
// consecutive paths different heights. The browser sizes the labels.
function junction(entries, height, repeat) {
  const side = svg("svg", { "aria-hidden": true, width: entries.length === 1 ? 16 : 36, height,
    viewBox: "0 0 36 " + height, preserveAspectRatio: "none" });
  const end = entries.at(-1);
  let d = "M0 32H36";
  if (entries.length > 1) {
    d += "M0 32q14 0 14 14V" + (end - 14) + "q0 14 14 14h8";
    for (const y of entries.slice(1, -1)) d += "M14 " + (y - 14) + "q0 14 14 14h8";
  }
  side.append(svg("path", { d }));
  if (repeat) {
    side.append(svg("path", { class: "return", d: "M36 " + (height - 12)
      + "h-8q-14 0-14-14V" + (end + 14) + "q0-14 14-14h8" }));
  }
  return side;
}

function drawTracks(name, model) {
  const { definitions, sources } = model;
  const alternatives = definitions.get(name);
  const view = $("railView"), picker = $("railRule");
  const drawing = element("div", "railDrawing");
  const tracks = Playground.tracks(name, alternatives);
  const hints = new Set();

  function symbolNode(symbol) {
    // Empty string literals match the same path as an empty alternative.
    if (symbol === '""' || symbol === 'b""') return element("span", "empty", "ε");
    if (symbol === name) {
      const self = element("span", "self", symbol);
      self.setAttribute("role", "img");
      self.setAttribute("aria-label", "Recursive reference to " + symbol);
      self.prepend(icon("reset"));
      return self;
    }
    if (definitions.has(symbol)) {
      const link = element("button", "", symbol);
      link.setAttribute("aria-label", "Open rule " + symbol);
      link.onclick = () => {
        picker.value = symbol;
        picker.focus();
        picker.onchange();
      };
      return link;
    }
    if (symbol === "error") hints.add("error marks recovery.");
    return element("span", "terminal", symbol);
  }

  function drawGroup({ paths, repeat }, parent) {
    // A rule consisting of just one group needs only the group's junctions.
    if (!repeat && paths.length === 1 && paths[0].length === 1 && typeof paths[0][0] === "object")
      return drawGroup(paths[0][0], parent);
    const routes = element("div", "routes");
    const entries = [];
    let height = 0;
    for (const [i, path] of paths.entries()) {
      entries.push(height + 32);
      let rowHeight = 64;
      const row = element("div", "railRow");
      row.setAttribute("role", "group");
      let label = "Alternative " + (i + 1) + " of " + paths.length;
      if (repeat) label = path.length ? "Repeatable sequence" : "Skip repetition";
      else if (paths.length === 1) label = "Required once";
      row.setAttribute("aria-label", label);
      if (!path.length) row.append(element("span", "empty", "ε"));
      for (const symbol of path) {
        if (typeof symbol === "string") {
          row.append(symbolNode(symbol));
        } else {
          const group = element("div", "railGroup");
          rowHeight = Math.max(rowHeight, drawGroup(symbol, group));
          row.append(group);
        }
      }
      height += rowHeight;
      routes.append(row);
    }
    if (repeat) {
      const back = element("div", "return");
      back.append(element("span", "", "← " + (repeat === true ? "Repeat" : repeat)));
      routes.append(back);
      height += 24;
      if (repeat === true) hints.add("The loop can repeat zero or more times.");
    }
    const side = junction(entries, height, repeat);
    parent.append(side, routes, side.cloneNode(true));
    return height;
  }

  for (const track of tracks) drawGroup(track, drawing);
  if (drawing.querySelector(".empty")) hints.add("ε consumes nothing.");
  if (drawing.querySelector(".self")) hints.add("Dashed boxes call this rule again.");
  if (drawing.querySelector("button")) hints.add("Select a rule to follow it.");
  $("railHint").textContent = [...hints].join(" ");
  $("railHint").hidden = !hints.size;
  const labels = sources.get(name);
  $("railSource").textContent = name + "\n  : " + labels.join("\n  | ") + " ;";
  view.replaceChildren(drawing);
  view.scrollLeft = view.scrollTop = 0;
}

// The diagram's rule picker is the only selection. The graph and the
// railroad both navigate through it, including when previewing a local file.
function drawDependencies(model, graph, selected, choose) {
  const { names, calls, left } = graph;
  const { references, helpers, nullable, roots } = model.dependencies;
  const mode = $("graphModes").querySelector('[aria-pressed=true]').dataset.view;
  const view = Dependencies.view(graph, names.indexOf($("graphStart").value), selected, mode);
  const { members, route, cycle, leftCycle } = view;
  const info = $("ruleInfo");
  const expanded = info.querySelector(".ruleDetails")?.open;
  const direct = calls.out[selected].has(selected), leftDirect = left.out[selected].has(selected);
  const tags = element("div", "ruleTags");
  if (direct) tags.append(element("span", "cycle", "Direct recursion"));
  if (cycle.length) tags.append(element("span", "cycle", "Indirect recursion"));
  if (leftDirect) tags.append(element("span", "left", "Direct left recursion"));
  if (leftCycle.length) tags.append(element("span", "left", "Indirect left recursion"));
  if (!leftDirect && !leftCycle.length)
    tags.append(element("span", "", direct || cycle.length ? "No left recursion" : "Nonrecursive"));
  if (nullable[selected]) tags.append(element("span", "", "Nullable (ε)"));
  const heading = element("h3", "", names[selected]);
  heading.tabIndex = -1;
  info.replaceChildren(heading, tags);

  function rule(id, label = names[id]) {
    const button = element("button", "", label);
    button.onclick = () => {
      choose(id);
      info.querySelector("h3").focus();
    };
    return button;
  }

  function list(title, ids, arrows = false, container = info) {
    const row = element("div", "ruleList");
    for (const id of ids) {
      if (arrows && row.childElementCount) row.append(" → ");
      row.append(rule(id));
    }
    if (!row.childElementCount) return;
    if (row.childElementCount <= 6) container.append(element("h4", "", title), row);
    else {
      const more = element("details");
      more.append(element("summary", "", title + " (" + row.childElementCount + ")"), row);
      container.append(more);
    }
  }

  if (route.length) list("Shortest path from start", route, true);
  else info.append(element("p", "", "Unreachable from " + $("graphStart").value + "."));
  if (mode === "fold" && members.length > 1) list("Inside this component", members);
  list("References", calls.out[selected]);
  list("Referenced by", calls.incoming[selected]);
  const details = element("details", "ruleDetails");
  const alternatives = model.sources.get(names[selected]);
  const count = alternatives.length;
  const hasCycle = cycle.length || leftCycle.length;
  details.open = expanded ?? !matchMedia("(max-width: 1010px)").matches;
  details.append(element("summary", "", (hasCycle ? "Cycles and alternatives" : "Alternatives") + " (" + count + ")"));
  info.append(details);
  if (cycle.length) list("Indirect cycle", cycle, true, details);
  if (leftCycle.length && leftCycle.join() !== cycle.join())
    list("Left-recursive cycle", leftCycle, true, details);

  // Link the exact occurrence, not a name also found in an alias, comment,
  // terminal, or precedence label. Use text nodes for all file contents.
  if (hasCycle) details.append(element("h4", "", "Alternatives"));
  let skipped = false, corners = false;
  for (const [i, label] of alternatives.entries()) {
    const line = element("div", "ruleLine");
    let offset = 0;
    for (const { target, start, end, left } of references[selected][i]) {
      const button = rule(target, label.slice(start, end));
      line.append(label.slice(offset, start), button);
      if (left === null) {
        skipped = true;
        button.className = "unused";
        button.title = "Zero repetitions";
      } else if (left) {
        corners = true;
        button.className = "corner";
        button.title = "Can be reached before consuming a token";
      }
      offset = end;
    }
    line.append(label.slice(offset) || (!label ? "ε" : ""));
    details.append(line);
  }
  if (corners) details.append(element("p", "", "Underlined calls can come before the first token."));
  if (skipped) details.append(element("p", "", "Crossed-out calls repeat zero times and add no edge."));
  const internal = new Set(roots[selected]);
  for (const id of internal) for (const child of helpers[id].children) internal.add(child);
  if (internal.size) {
    const details = element("details");
    details.append(element("summary", "", "Generated helpers (" + internal.size + ")"),
      element("p", "", "Only written rules appear on the graph. These helpers implement patterns."));
    for (const id of internal) {
      const { pattern, children } = helpers[id];
      details.append(element("div", "ruleLine", "#" + (id + 1) + " " + pattern
        + (children.includes(id) ? " · self-reference" : "")));
    }
    info.append(details);
  }
  info.append(element("p", "compactStats", $("graphStats").textContent));
  info.scrollTop = 0;

  const hints = {
    path: members.length > 1 ? "The start path and all rules in the selected rule’s recursive component."
      : "The start path and the rules referenced by the selected rule.",
    near: "Incoming arrows show callers. Outgoing arrows show the rules used here.",
    all: "Every source rule, including rules unreachable from this start.",
    fold: "Mutually recursive rules form one group (SCC). Select a +N group to expand it.",
    left: graph.edges.some(e => e.leftRecursive)
      ? "Only calls possible before the first token. Purple cycles show left recursion, which LR permits."
      : "Only calls possible before the first token. No left recursion in this grammar.",
  };
  $("graphHint").textContent = hints[mode];
  $("graphCount").textContent = view.nodes.size + (mode === "fold" ? (view.nodes.size === 1 ? " component" : " components")
    : " of " + names.length + (names.length === 1 ? " rule" : " rules"))
    + " · " + view.edges.length + (view.edges.length === 1 ? " edge" : " edges");
  drawNetwork(graph, view, choose);
}

let fitNetwork;
// Zooming may add a scrollbar. Only refit when the viewport itself changes.
new ResizeObserver(() => fitNetwork?.()).observe($("graphView"), { box: "border-box" });

function drawNetwork(graph, view, choose) {
  fitNetwork = null;
  const box = $("graphView");
  const { calls, left, names } = graph;
  // Keep an oversized view from blocking the tab. Analysis and the rule
  // picker are still complete, and other views may be much smaller.
  if (view.nodes.size > 500 || view.edges.length > 1500) {
    box.replaceChildren(element("p", "", "This view exceeds 500 nodes or 1,500 edges. Try Direct or Group recursive rules."));
    for (const button of $("graphTools").querySelectorAll(".zoom button")) button.disabled = true;
    return;
  }
  for (const button of $("graphTools").querySelectorAll(".zoom button")) button.disabled = false;

  const folded = id => view.mode === "fold" && calls.group[id].length > 1;
  const labels = new Map();
  const metrics = document.createElement("canvas").getContext("2d");
  if (metrics) metrics.font = "600 15px " + getComputedStyle(box).getPropertyValue("--mono");
  // A direct view only needs one caller and one callee column around
  // the selection. Trim the padding before shrinking the labels.
  const narrow = view.mode === "near" && box.clientWidth < 600;
  let width = narrow ? 90 : 110;
  for (const id of view.nodes) {
    const extra = folded(id) ? " +" + (calls.group[id].length - 1) : "";
    const name = names[folded(id) && id === view.selected ? $("railRule").selectedIndex : id];
    const chars = Array.from(name);
    const label = (chars.length > 23 ? chars.slice(0, 22).join("") + "…" : name) + extra;
    labels.set(id, label);
    // A fallback font for a Unicode identifier can be wider than the
    // monospace font's ASCII advance. Measure once per node, not per edge.
    width = Math.max(width, Math.ceil(metrics?.measureText(label).width ?? label.length * 15) + (narrow ? 22 : 34));
  }
  const layout = Dependencies.layout(view, width);
  const canvas = svg("svg", { viewBox: "0 0 " + layout.width + " " + layout.height });
  const defs = svg("defs", {});
  for (const type of ["route", "left", "cycle", "link"]) {
    const marker = svg("marker", { id: "arrow-" + type, markerWidth: 11, markerHeight: 11,
      refX: 10, refY: 5, markerUnits: "userSpaceOnUse", orient: "auto" });
    marker.append(svg("path", { d: "M0 0 10 5 0 10 2 5Z", class: type }));
    defs.append(marker);
  }
  canvas.append(defs);
  for (const { from, to, type } of view.edges) {
    const arrow = svg("path", { d: layout.line({ from, to }), class: type,
      "marker-end": "url(#arrow-" + type + ")" });
    const title = svg("title", {});
    title.textContent = labels.get(from) + " → " + labels.get(to);
    arrow.append(title);
    canvas.append(arrow);
  }
  const focusOrder = [];
  for (const [id, { x, y }] of layout.points) {
    const active = id === view.selected;
    const title = svg("title", {});
    title.textContent = folded(id) ? "Expand " + calls.group[id].map(n => names[n]).join(", ") : names[id];
    if (id === view.start) title.textContent += " (start)";
    const tint = left.group[id].length > 1 || left.out[id].has(id) ? "left"
      : view.mode !== "left" && (calls.group[id].length > 1 || calls.out[id].has(id)) ? "cycle" : "";
    const label = labels.get(id);
    const accessible = folded(id) ? label + " · Expand recursive group" + (id === view.start ? " (start)" : "")
      : label === names[id] ? title.textContent : label + " · " + title.textContent;
    const node = svg("g", { transform: "translate(" + x + " " + y + ")", tabindex: -1,
      role: "button", "aria-label": accessible, "aria-pressed": active,
      class: folded(id) ? "component" : id === view.start ? "entry" : tint });
    const text = svg("text", { "text-anchor": "middle", y: 5 });
    text.textContent = label;
    node.append(title, svg("rect", { x: -width/2, y: -22, width, height: 44, rx: 9 }), text);
    node.onclick = () => choose(active && folded(id) ? $("railRule").selectedIndex : id, folded(id));
    focusOrder.push({x, y, node});
    canvas.append(node);
  }
  Diagrams.keyboard(focusOrder);
  box.replaceChildren(canvas);

  function resize(scale) {
    const ratio = Math.min(box.offsetWidth / layout.width, box.offsetHeight / layout.height, 1.25);
    const size = Math.min(3, Math.max(.01, scale ?? ratio));
    canvas.setAttribute("width", layout.width * size);
    canvas.setAttribute("height", layout.height * size);
    const { x, y } = layout.points.get(view.selected);
    box.scrollTo(x * size - box.clientWidth / 2, y * size - box.clientHeight / 2);
    $("graphMinus").onclick = () => resize(size / 1.25);
    $("graphPlus").onclick = () => resize(size * 1.25);
    $("graphFit").onclick = () => resize();
  }
  fitNetwork = () => {
    if (!box.offsetWidth) return;
    // Keep names legible by default. Fit remains an explicit overview
    // even for graphs thousands of pixels wide.
    resize(Math.max(.78, Math.min(1.25, box.offsetWidth / layout.width, box.offsetHeight / layout.height)));
  };
  fitNetwork();
}

const railroad = $("railroad");
Diagrams.setup();
function showDiagram(model, message = "", filename = "", requested) {
  stop();
  const picker = $("railRule");
  const from = $("graphStart");
  const graphTab = $("showGraph"), railTab = $("showRail");
  picker.replaceChildren();
  from.replaceChildren();
  fitNetwork = null;
  picker.onchange = from.onchange = graphTab.onclick = railTab.onclick = null;
  $("graphModes").onclick = null;
  $("ruleBack").onclick = null;
  $("backToAnalysis").hidden = !analysis.open;
  $("graphStats").hidden = true;
  $("graphView").replaceChildren();
  $("ruleInfo").replaceChildren();
  for (const id of ["graphPlus", "graphMinus", "graphFit"]) $(id).onclick = null;
  $("railView").replaceChildren();
  $("railSource").textContent = "";
  $("railError").textContent = message;
  $("railError").hidden = !message;
  $("railContent").hidden = !model;
  // The diagram picker can preview a different file from the editor.
  // Share only once the editor contains the previewed grammar.
  railroad.querySelector(".shareView").hidden = !model || !!filename;
  $("ruleSource").hidden = !model || !!filename;
  $("ruleSource").onclick = () => {
    const rule = picker.value, request = selection;
    GrammarEditor.showRule(rule, railroad, () => request === selection && picker.value === rule);
  };
  $("useFile").hidden = !model || !filename;
  $("useFile").onclick = null;
  $("railFile").textContent = filename || active?.file || "or drop a file to preview it";
  $("railIntro").textContent = "Rust actions are skipped. Your file stays in this tab.";
  if (model) {
    let graph;
    const preferred = !filename && (startRule.value || selectedStart);
    for (const name of model.starts) from.add(new Option(name));
    from.value = model.starts.includes(preferred) ? preferred : model.start;
    const saved = requested ?? (!filename && active?.diagramRule);
    const starts = new Set(model.starts);
    for (const name of model.definitions.keys()) {
      const start = starts.has(name) && (filename || model.starts.length > 1);
      picker.add(new Option(start ? name + "  ·  start" : name, name));
    }
    picker.value = model.definitions.has(saved) ? saved : from.value;
    const remember = Diagrams.history(picker);
    const setMode = mode => {
      $("graphMode").value = mode;
      for (const button of $("graphModes").children)
        button.setAttribute("aria-pressed", button.dataset.view === mode);
    };
    function choose(id, expand) {
      if (expand) setMode("path");
      picker.selectedIndex = id;
      picker.focus({ preventScroll: true });
      picker.onchange();
    }
    picker.onchange = () => {
      remember();
      if (!filename && active) active.diagramRule = picker.value;
      if ($("graphPanel").hidden) return drawTracks(picker.value, model);
      if (!graph) {
        graph = Dependencies.graph(model);
        const direct = graph.calls.out.filter((out, i) => out.has(i)).length;
        const indirect = graph.calls.group.filter(group => group.length > 1).length;
        const left = graph.left.group.filter((group, i) => group.length > 1 || graph.left.out[i].has(i)).length;
        $("graphStats").textContent = "Recursive rules · " + direct + " direct · " + indirect
          + " indirect · " + left + " left-recursive";
      }
      drawDependencies(model, graph, picker.selectedIndex, choose);
    };
    from.onchange = picker.onchange;
    $("graphModes").onclick = event => {
      const button = event.target.closest("button");
      if (!button) return;
      setMode(button.dataset.view);
      picker.onchange();
    };
    function switchDiagram(network) {
      railTab.setAttribute("aria-pressed", !network);
      graphTab.setAttribute("aria-pressed", network);
      $("graphPanel").hidden = $("graphStats").hidden = !network;
      $("railPanel").hidden = network;
      from.parentElement.hidden = from.labels[0].hidden = !network || model.starts.length < 2;
      $("railIntro").textContent = network
        ? "A → B means A references B. Select a node to follow it."
        : "Read the alternatives from left to right. The parse tree shows one branch for your input.";
      if (filename) $("railIntro").textContent += " Your file stays in this tab.";
      picker.onchange();
    }
    graphTab.onclick = () => switchDiagram(true);
    railTab.onclick = () => switchDiagram(false);
    setMode("path");
  }
  // A diagnostic keeps its selected case and scroll offset behind the
  // native dialog. Closing it returns focus to the exact action.
  for (const other of [$("guide"), $("statePanel")]) if (other.open) other.close();
  if (!railroad.open) railroad.showModal();
  else (model ? picker : $("openAnother")).focus();
  // Reset scroll offsets once the viewport has a layout box.
  if (model) (graphTab.getAttribute("aria-pressed") === "true" ? graphTab : railTab).onclick();
  railroad.scrollTop = 0;
}

// The same dialog can be opened from the editor, the file picker or a drop.
// Only the latest request may publish results, including after a close.
let selection = 0;
function engine() {
  if (typeof RustyLR === "undefined")
    throw Error("RustyLR could not load. Keep engine.js and engine.wasm.js beside index.html.");
  return RustyLR;
}

async function openDiagram(files, loaded, requested) {
  const request = ++selection;
  // A close event can arrive *after* the next file selection. Check the
  // dialog directly only for requests made while it was already open.
  const replacing = railroad.open;
  const report = analysis.open ? analysisRequest : null;
  const current = () => request === selection && (!replacing || railroad.open) &&
    (report === null || analysis.open && analysisRequest === report);
  const file = files?.[0];
  stop();
  try {
    const source = loaded ?? (files ? await Playground.readFile(files) : grammar.value);
    if (!current()) return;
    const model = await engine().diagram(source);
    if (!current()) return;
    if (requested && !model.definitions.has(requested))
      throw Error("This rule is unavailable in the current grammar.");
    showDiagram(model, "", file?.name, requested);
    if (file) {
      $("useFile").onclick = () => {
        const rule = $("railRule").value;
        const start = model.starts.includes(rule) ? rule : $("graphStart").value;
        railroad.close();
        addExample(file.name, { grammar: source, starts: model.starts, mode: model.mode, start,
          diagramRule: rule, file: file.name });
        input.focus();
      };
    } else {
      configureInput(model, startRule.value || selectedStart);
    }
  } catch (error) {
    if (current()) showDiagram(null, error.message, file?.name);
  }
}

// The main picker opens the source even when it has syntax errors. Only
// the diagram dialog previews files without changing the current editor.
async function openFile(files) {
  const preview = railroad.open;
  const request = ++selection;
  stop();
  try {
    const file = files[0];
    const source = await Playground.readFile(files);
    if (request !== selection) return;
    if (preview && !source.startsWith(PlaygroundLinks.header)) {
      if (railroad.open) return openDiagram(files, source);
      return;
    }
    for (const dialog of document.querySelectorAll("dialog[open]")) dialog.close();
    if (await Navigation.drop(file.name, source, request)) return;
    addExample(file.name, { file: file.name, grammar: source });
    $("source").open = true;
    grammar.focus();
  } catch (error) {
    if (request === selection) showDiagram(null, error.message);
  }
}

$("diagram").onclick = () => openDiagram();
$("openGrammar").onclick = $("openAnother").onclick = () => {
  $("grammarFile").value = "";
  $("grammarFile").click();
};
$("grammarFile").onchange = event => {
  if (event.target.files.length) openFile(event.target.files);
};
document.addEventListener("dragover", event => {
  if (!event.dataTransfer.types.includes("Files")) return;
  event.preventDefault();
  event.dataTransfer.dropEffect = "copy";
  document.body.classList.add("dropping");
});
document.addEventListener("dragleave", event => {
  if (!event.relatedTarget) document.body.classList.remove("dropping");
});
document.addEventListener("drop", event => {
  document.body.classList.remove("dropping");
  if (!event.dataTransfer.types.includes("Files")) return;
  event.preventDefault();
  openFile(event.dataTransfer.files);
});

function grouping(node, root = true) {
  if (!node.children) return visible(node.label);
  if (!node.children.length) return "ε";
  const body = node.children.map(child => grouping(child, false)).join(trace.mode === "tokens" ? " " : "");
  // Avoid grouping each letter of a word around an internal list append.
  return root || node.children.length === 1 || Bindings.origin(trace, node)?.generated ? body : "(" + body + ")";
}

// A list and its suffix can divide the same input in different ways.
// Keep the item boundaries visible in the branch picker as well.
function branchText(root) {
  if (root.children?.length > 1 && !trace.attempts.length && !Bindings.origin(trace, root)?.generated) {
    const lists = root.children.map(node => Bindings.listText(trace, node));
    if (lists.some(Boolean)) {
      return root.children.map((node, i) => lists[i] ?? grouping(node, false)).join(" ");
    }
  }
  return grouping(root);
}

// Show the operator structure of the two actual arithmetic trees in miniature.
function miniature(root) {
  const tree = svg("svg", { viewBox: "0 0 50 40", "aria-hidden": true });
  const left = root.children[0].children.length === 3;
  const links = svg("g", { fill: "none", stroke: "#98a5b7", "stroke-width": 1.7 });
  const dots = svg("g", { fill: "#20947d" });
  function draw(node, x, y) {
    if (node.children.length === 1) {
      dots.append(svg("circle", { cx: x, cy: y, r: 3.5 }));
      return;
    }
    dots.append(svg("circle", { cx: x, cy: y, r: 4.5, fill: "#e36336" }));
    const dx = y === 6 ? 13 : 8;
    for (const side of [-1, 1]) {
      const childX = x + side * dx;
      links.append(svg("line", { x1: x, y1: y, x2: childX, y2: y + 14 }));
      draw(node.children[side + 1], childX, y + 14);
    }
  }
  draw(root, left ? 29 : 21, 6);
  tree.append(links, dots);
  return tree;
}

function showGroupings(options) {
  if (!options.length) return;
  const group = $("groupings");
  $("precedence").hidden = false;
  $("directive").textContent = options.find(option => option.trace === trace)?.declaration || "No directive";
  const split = options[0].trace.steps.find(step => step.type === "fork");
  for (const option of options) {
    const selected = option.trace === trace;
    const button = element("button", "");
    button.setAttribute("aria-pressed", selected);
    if (option.directive) {
      const code = element("code", "", option.directive);
      code.append(element("span", "", option.declaration.slice(option.directive.length)));
      const { branches, steps } = option.trace;
      const root = steps[branches[0].end].stack[0];
      const result = grouping(root);
      if (selected) {
        const action = option.directive === "%left" ? " reduces before " : " shifts ";
        resolution = "Equal precedence. " + option.directive + action + token(split.pos) + ".";
      }
      button.setAttribute("aria-label", option.declaration + " " + result);
      button.append(miniature(root), code, element("span", "", result));
    } else {
      button.append(icon("fork"), element("strong", "", "Both trees"), element("span", "", "No directive"));
    }
    button.onclick = async () => {
      grammar.value = option.grammar;
      highlight();
      GrammarEditor.status(true);
      if (!await run()) return;
      group.querySelector('[aria-pressed="true"]').focus({ preventScroll: true });
    };
    group.append(button);
  }
}

function choiceLabel(action, split) {
  if (action.type === "shift") return "Shift " + (split.on_error != null ? "error" : token(split.pos));
  const rule = trace.rules[action.id];
  const shared = split.actions.some(other => other !== action && other.type === "reduce" &&
    trace.rules[other.id].lhs === rule.lhs);
  return "Reduce " + (shared ? production(rule) : rule.lhs);
}

// In a long list, compare each path to the first result. Use this same
// reference for both the caption and the links to the split and restore.
function pathSplit(n) {
  if (trace.split) return trace.split;
  if ($("branchPanel").classList.contains("many")) return Playground.divergence(trace, 0, n || 1);
}

function makePaths() {
  const results = trace.multi && trace.results.length;
  // Recovery has its own candidate and result navigation. Keep that panel
  // separate from comparisons of ordinary DFS paths.
  const side = trace.branches.length > 1 && !trace.multi && !trace.attempts.length && trace.blocked < 0;
  const panel = $("branchPanel");
  if (side) $("stage").append(panel);
  else if (trace.branches.length > 1) $("recoveryPanel").append(panel);
  $("paths").replaceChildren();
  $("pathTitle").removeAttribute("title");
  const pair = trace.pair;
  trace.split = pair && Playground.divergence(trace, ...pair);
  $("comparePaths").hidden = !side || trace.branches.length < 3;
  $("comparePaths").textContent = pair ? "Change pair" : "Compare";
  panel.classList.toggle("many", side && !pair && trace.branches.length > 2);
  panel.hidden = trace.branches.length === 1;
  $("branchMeta").hidden = !side;
  const outcome = Playground.outcome(trace);
  statusLabel(outcome.label, outcome.kind);
  $("outcomes").hidden = !side;
  $("outcomes").textContent = side ? outcome.count + (outcome.count === 1 ? " success" : " successes") +
    " · " + trace.branches.length + " branches" : "";
  const comparison = side && Playground.compareBranches(trace, pair);
  trace.comparison = comparison;
  $("pathTitle").textContent = pair ? "Pinned" : results ? "Results" : "Branches";
  if (comparison) {
    const prefix = trace.chars.slice(0, comparison.pos).map(visible).join(trace.mode === "char" ? "" : " ");
    $("pathTitle").replaceChildren("After ", element("code", "", prefix || "ε"));
    $("pathTitle").title = prefix;
  }
  $("total").hidden = Boolean(comparison || pair);
  $("total").textContent = results || trace.branches.length;
  const ids = pair ?? trace.branches.map((_, n) => n);
  ids.forEach((n, i) => {
    const { path, end, accepted, result: rank } = trace.branches[n];
    if (results && !accepted) return;
    const held = trace.steps[end].phase === "hold" && trace.steps[end].group != null;
    const { stack } = trace.steps[end];
    const limited = trace.branches[n].limited;
    const btn = element("button", "path");
    btn.dataset.branch = n;
    btn.append(element("span", "title", results ? "Result " + rank : "Branch " + (n + 1)));
    const badge = element("span", "outcome " + (limited ? "limited" : accepted ? "good" : "bad"));
    badge.append(held ? "↺" : limited ? "?" : icon(accepted ? "check" : "close"));
    badge.setAttribute("role", "img");
    badge.setAttribute("aria-label", held ? "Saved stack" : limited ? "Unresolved" : accepted ? "Syntax accepted" : "Rejected");
    if (side) badge.append(accepted ? "Accept" : "Reject");
    btn.append(badge);
    if (comparison) {
      const target = comparison.targets[i];
      const step = trace.steps[target];
      const symbols = step.stack.slice(comparison.shared).map(node => visible(node.stackLabel ?? node.label));
      const expected = step.expected.map(expectedLabel).join(", ") || "∅";
      const code = element("code", "", symbols.join(" ") + " • ");
      code.append(element("b", step.type === "reject" ? "bad" : "good", expected));
      const detail = "Expected " + expected + ", saw " + token(comparison.pos);
      btn.append(code, element("small", "", detail));
      btn.title = code.textContent + " · " + detail + " · Step " + (target + 1);
      btn.onclick = () => seek(target, false, n);
      $("paths").append(btn);
      return;
    }
    const result = results && stack[0]?.children ? stack[0].children.map(n => visible(n.label)).join(" ") :
      stack.map(branchText).join(" ") || "∅";
    let choices;
    const split = pathSplit(n);
    if (split) {
      const step = trace.steps[split.fork];
      const action = step.actions[split.choices[pair ? i : n ? 1 : 0]];
      choices = (pair ? "" : "vs " + (n ? 1 : 2) + " · ") + "Token " + step.pos + " · " + choiceLabel(action, step);
    }
    choices ??= path.map(({ fork, choice }) => {
      const split = trace.steps[fork];
      return choiceLabel(split.actions[choice], split);
    }).join(" → ");
    const node = trace.steps[end].repair?.node;
    const summary = held ? "Saved stack" : limited ? "Recovery unresolved" : choices ||
      (accepted && node ? "Recovered · @error " + trace.steps[end].ranges
        .filter(row => row.removed == null).map(row => Recovery.range(row.node)).join(", ") :
      accepted ? "No split" : "Rejected");
    btn.append(element("code", "", result), element("small", "", summary));
    btn.title = result + " · " + summary;
    btn.onclick = () => seek(end);
    $("paths").append(btn);
  });
}

// A branch owns the trace segment from its restoration to the next leaf.
// Earlier checkpoints can be shared with branches already visited.
function showBranch(n) {
  const branch = trace.branches[n];
  const side = !$("branchMeta").hidden;
  const shared = side && !tokenRoute && (index <= trace.branches[0].path[0]?.fork || index === trace.split?.fork);
  const outside = trace.pair && !trace.pair.includes(n);
  $("currentBranch").textContent = shared ? "Shared prefix" :
    (tokenRoute ? "Following branch " : "Branch ") + (n + 1) + (outside ? " · Outside pair" : "");
  const step = trace.steps[index];
  $("currentState").textContent = "State " + step.state;
  const item = trace.comparison && trace.single_items?.[step.state];
  const caption = $("branchItem");
  caption.hidden = !item || step.type === "accept";
  if (!caption.hidden) {
    const [id, dot] = item;
    const rule = trace.rules[id], rhs = rule.rhs.map(symbolLabel);
    rhs.splice(dot, 0, "•");
    caption.textContent = caption.title = rule.lhs + " → " + rhs.join(" ");
  }
  for (const button of $("paths").children) {
    const selected = !shared && Number(button.dataset.branch) === n;
    button.setAttribute("aria-pressed", selected);
    if (selected) {
      const container = $("paths");
      const box = button.getBoundingClientRect(), bounds = container.getBoundingClientRect();
      if (box.left < bounds.left || box.right > bounds.right) container.scrollLeft += box.left - bounds.left - 5;
      if (box.top < bounds.top || box.bottom > bounds.bottom) container.scrollTop += box.top - bounds.top - 5;
    }
  }
  $("jump").replaceChildren();
  if ($("branchPanel").hidden) return;
  function jump(label, target, symbol) {
    const btn = element("button", "");
    btn.append(icon(symbol), label);
    btn.onclick = () => jumpTo(target);
    $("jump").append(btn);
  }
  if (trace.decisions.length) jump("First error", trace.steps[trace.decisions[0]].sources[0], "reset");
  else if (trace.attempts.length && !branch.path.length) jump("First error", trace.attempts[0].at, "reset");
  if (branch.path.length) {
    // A recovery candidate can start a new segment without a fork restore.
    const split = pathSplit(n);
    const restore = split ? Playground.choiceStep(trace.steps, split.fork,
      Math.max(...split.choices)) : branch.start || trace.branches[1]?.start;
    const fork = split?.fork ?? trace.steps[restore]?.fork ?? branch.path.at(-1).fork;
    jump("Show split" + (side ? " · " + token(trace.steps[fork].pos) : ""), fork, "fork");
    if (!trace.decisions.length && trace.steps[restore]?.type === "restore")
      jump("Backtrack", restore, "reset");
  }
}

function describe(step, n) {
  const recovery = Recovery.describe(step);
  if (recovery) return recovery;
  const { type, pos, rule, expected, fork, action, number } = step;
  switch (type) {
    case "start": return ["Start", "Next token is " + token() + "."];
    case "shift":
      if (step.fold != null) return ["Shift + fold", token(pos - 1) + " · " + production(trace.rules[step.fold])];
      if (step.chain) return ["Shift", token(pos - 1) + " · Chain " + step.chain.join("/")];
      return ["Shift", "Read " + token(pos - 1) + " onto the stack."];
    case "reduce": return ["Reduce", production(rule)];
    case "fork": return ["Split " + number, "On " + (step.on_error != null ? "synthetic error" : token()) + " choose "];
    case "restore": return ["Backtrack", "Restore split " + trace.steps[fork].number + " at token " + pos + " · " + (trace.steps[fork].on_error != null ? "synthetic error" : token())
      + ". Try " + choiceLabel(action, trace.steps[fork]) + "."];
    case "accept": return ["Accept", resolution ?? "Branch " + (n + 1) + " matched the entire input."];
    case "reject": return ["Reject", "Unexpected " + token() + ". Expected "
      + expected.map(expectedLabel).join(", ") + "."];
  }
}

function statusLabel(label, kind = "") {
  $("status").className = kind;
  $("status").replaceChildren(label);
  if (kind) $("status").prepend(icon(kind === "good" ? "check" : "close"));
}

const analysis = $("analysis");
let analysisRequest = 0;
function comparisonTable(parent, level, heading, rows) {
  const table = element("table", "comparison");
  const header = table.createTHead().insertRow();
  for (const text of [heading, "none", level]) {
    const column = element("th", "", text);
    column.scope = "col";
    header.append(column);
  }
  const body = table.createTBody();
  for (const [name, first, last] of rows) {
    const row = body.insertRow();
    const label = element("th");
    label.scope = "row";
    label.append(name);
    row.append(label);
    for (const entry of [first, last]) row.insertCell().append(entry);
    if (first !== last && typeof first !== "object" && typeof last !== "object") row.className = "changed";
  }
  parent.append(table);
}

function renderComparison({ level, before, after, rules, decisions }) {
  const summary = $("tableSummary"), changes = $("tableChanges");
  $("analysisSummary").textContent = "Final LR tables · Entry counts can differ from runtime event counts.";
  comparisonTable(summary, level, "Table", [
    ["Productions", "rules"], ["States", "states"], ["Shift entries", "shifts"],
    ["Reduce entries", "reductions"], ["Shift chains", "chains"], ["Folded shifts", "folded_shifts"],
    ["Conflict cells", "conflicts"], ["Layout", "layout"],
  ].map(([name, key]) => [name, before[key], after[key]]));

  const selector = $("stateLevel");
  selector.replaceChildren(new Option("none"), new Option(level));
  selector.value = level;
  selector.onchange = () => {
    StateExplorer.reset();
    const max = (selector.value === "none" ? before : after).states - 1;
    $("stateNumber").max = max;
    $("stateNumber").value = 0;
    $("stateRange").textContent = "0–" + max;
  };
  selector.onchange();
  $("inspectState").hidden = false;
  const visits = (mode, states) => {
    if (!states.length) return "—";
    const cell = element("div", "states");
    for (const n of states) {
      const button = element("button", "", n);
      button.setAttribute("aria-label", "Inspect " + mode + " state " + n);
      button.onclick = () => {
        selector.value = mode;
        selector.onchange();
        $("stateNumber").value = n;
        StateExplorer.open(button);
      };
      cell.append(button);
    }
    return cell;
  };
  changes.append(element("h3", "", "Competing actions"));
  if (decisions.length) {
    changes.append(element("p", "hint", "Select a state to inspect it. Each table has its own numbering. A dash means this action group is absent. Merging token classes can regroup the same choices."));
    comparisonTable(changes, level, "Lookahead & actions", decisions.map(d => {
      const name = element("div", "decision");
      name.append(element("strong", "", expectedLabel(d.lookahead)));
      for (const action of d.actions) name.append(element("code", "", action));
      return [name, visits("none", d.before), visits(level, d.after)];
    }));
  } else {
    changes.append(element("p", "hint", "Neither table has a cell with multiple actions."));
  }
  changes.append(element("h3", "", "Changed productions"));
  if (rules.length) {
    comparisonTable(changes, level, "Production count", rules.map(r =>
      [element("code", "", r.production), r.before, r.after]));
  } else {
    changes.append(element("p", "hint", "Both tables use the same production labels and counts."));
  }
}

// The engine supplies both walks, alignment and feed boundaries. A held
// column keeps its stack and cursor without emitting another action.
let replayData, frame = 0, replayTimer;
const replayTime = $("replayTime");
function pauseReplay() {
  clearTimeout(replayTimer);
  replayTimer = null;
  $("replayPlay").replaceChildren(icon("play"));
  $("replayPlay").setAttribute("aria-label", "Play comparison");
  $("replayPlay").title = "Play comparison";
}
analysis.addEventListener("close", pauseReplay);

function replayColumn(track, side, animate) {
  const { frames, tokens } = replayData;
  const index = frames[frame][side], row = track.steps[index];
  const held = frame > 0 && frames[frame - 1][side] === index;
  const panel = element("article", held ? "held" : "");
  const heading = element("div", "row");
  heading.append(element("strong", "", track.level), element("span", "", "Step " + (index + 1) + " / " + track.steps.length));
  if (!replayData.planning) {
    const inspect = element("button", "inspectReplay", "Inspect step");
    inspect.setAttribute("aria-label", "Inspect step " + (index + 1) + " on the " + track.level + " table");
    const selectedStart = replayData.start;
    inspect.onclick = async () => {
      analysis.close();
      $("treeLevel").value = track.level;
      $("bindingToggle").setAttribute("aria-expanded", "true");
      // Replay skips recovery. Keep exactly the same sequence of steps.
      if (await run(undefined, false)) {
        if (!ReplayDiff.matches(trace, selectedStart, track, index)) {
          Navigation.notice("The replay step changed. Showing the full syntax trace with recovery off.");
          return;
        }
        jumpTo(index);
        timeline.focus();
      }
    };
    heading.append(inspect);
  }
  const count = (n, name) => n + " " + name + (n === 1 ? "" : "s");
  const totals = element("div", "totals", count(track.shifts, "shift") + " · " + count(track.reductions, "reduction")
    + " · " + count(track.restores, "restore") + (track.folds ? " · " + count(track.folds, "fold") : "") + (track.pruned != null ? " · " + track.pruned + " pruned" : "")
    + " · " + track.accepted + " accepted");
  const action = element("div", "operation " + row.kind);
  action.append(element("strong", "", held ? "Hold" : row.kind), element("code", "", held ? "—" : row.detail));
  const state = element("div", "cursor", "State " + row.state + " · Branch " + (row.branch + 1)
    + " · " + row.checkpoints + " saved");
  const tape = element("div", "tape");
  // Bound the moving window even for the long-prefix samples.
  const begin = Math.max(0, row.pos - 4);
  if (begin) tape.append("…");
  const end = Math.min(tokens.length, Math.max(row.pos + 4, row.blocked_at ?? 0));
  for (let i = begin; i <= end; i++) {
    const chip = element("code", i === row.pos ? "ahead" : i < row.pos ? "past" : "", tokens[i] ?? "EOF");
    if (i === row.pos) chip.setAttribute("aria-current", "step");
    if (i === row.blocked_at && !held) {
      chip.classList.add("evidence");
      chip.title = "Blocks this choice at token " + i;
    }
    tape.append(chip);
  }
  if (end < tokens.length) tape.append("…");
  const stack = element("div", "pile");
  if (!row.stack.length) stack.append("Empty");
  for (const n of row.stack) stack.append(element("code", "", visible(track.symbols[n])));
  for (const [part, name] of [[tape,"Input"], [stack,"Stack"], [action,"Action"]]) {
    part.setAttribute("role","group");
    part.setAttribute("aria-label", track.level + " · " + name);
  }
  panel.append(heading, totals, action, state, element("small", "", "Input · " + row.pos), tape,
    element("small", "", "Stack · " + row.stack.length), stack);
  $("replayTracks").append(panel);
  const focus = tape.querySelector(".evidence") ?? tape.querySelector(".ahead");
  if (!held && animate && !matchMedia("(prefers-reduced-motion: reduce)").matches) {
    const shift = row.kind === "Restore" ? "translateX(14px)" : "translateY(7px)";
    for (const el of [action, stack.lastElementChild, focus]) {
      el?.animate([{opacity: 0.4, transform: shift}, {opacity: 1, transform: "none"}], {duration: 210});
    }
  }
}

function centerReplay() {
  for (const field of $("replayTracks").querySelectorAll(".tape, .pile")) {
    const focus = field.querySelector(".evidence") ?? field.querySelector(".ahead") ?? field.lastElementChild;
    if (focus) field.scrollLeft = focus.offsetLeft - Math.max(0, (field.clientWidth - focus.offsetWidth) / 2);
    field.tabIndex = field.scrollWidth > field.clientWidth ? 0 : -1;
  }
  for (const action of $("replayTracks").querySelectorAll(".operation"))
    action.tabIndex = action.scrollHeight > action.clientHeight ? 0 : -1;
}
new ResizeObserver(centerReplay).observe($("replayTracks"));
for (const id of ["replayTracks", "replayLog"]) $(id).addEventListener("focusin", pauseReplay);

function drawReplay(at, animate = false) {
  const { frames, before, after } = replayData;
  frame = Math.max(0, Math.min(at, frames.length - 1));
  replayTime.value = frame;
  $("eventPicker").value = String(frame);
  if ($("eventPicker").selectedIndex < 0) $("eventPicker").selectedIndex = 0;
  const paths = $("modePaths");
  paths.querySelector("[aria-current]")?.removeAttribute("aria-current");
  paths.querySelector('[data-frame="' + replayData.planning?.mode + '-' + frame + '"]')?.setAttribute("aria-current", "step");
  $("replayFrame").textContent = (frame + 1) + " / " + frames.length;
  ReplayDiff.mark(frame);
  replayTime.setAttribute("aria-valuetext", "Frame " + $("replayFrame").textContent);
  $("replayFirst").disabled = $("replayPrev").disabled = frame === 0;
  $("replayNext").disabled = frame === frames.length - 1;
  $("replayTracks").replaceChildren();
  replayColumn(before, 0, animate);
  replayColumn(after, 1, animate);
  centerReplay();
  const log = $("replayLog");
  log.replaceChildren();
  const start = Math.max(0, Math.min(frame - 2, frames.length - 5));
  for (let i = start; i < Math.min(start + 5, frames.length); i++) {
    const link = element("button");
    if (frame === i) link.setAttribute("aria-current", "step");
    link.append(element("span", "", i + 1));
    for (const [col, track] of [before, after].entries()) {
      const idx = frames[i][col], op = track.steps[idx];
      const label = i && frames[i - 1][col] === idx ? "—" : op.kind + " " + op.detail;
      const text = element("code", op.kind, label);
      text.dataset.level = track.level;
      text.title = label;
      link.append(text);
    }
    link.onclick = () => { seekReplay(i); log.querySelector("[aria-current]").focus({preventScroll: true}); };
    log.append(link);
  }
}

function seekReplay(at) {
  pauseReplay();
  drawReplay(at, at === frame + 1);
  $("replayAnnouncement").textContent = "Frame " + (frame + 1) + " · " +
    [...$("replayTracks").querySelectorAll("article")].map(row =>
      row.querySelector(".row strong").textContent + " " + row.querySelector(".operation strong").textContent).join(" · ");
}
function playReplay(feed) {
  if (replayTimer) return pauseReplay();
  const last = replayData.frames.length - 1;
  if (frame === last) drawReplay(0);
  const end = feed ? replayData.stops.find(i => i > frame) ?? last : last;
  $("replayPlay").replaceChildren(icon("pause"));
  $("replayPlay").setAttribute("aria-label", "Pause comparison");
  $("replayPlay").title = "Pause comparison";
  function tick() {
    if (!analysis.open || !replayData) return pauseReplay();
    drawReplay(frame + 1, true);
    if (frame >= end) return pauseReplay();
    replayTimer = setTimeout(tick, 950 / Number($("replaySpeed").value));
  }
  tick();
}
$("replayFirst").onclick = () => seekReplay(0);
$("replayPrev").onclick = () => seekReplay(frame - 1);
$("replayNext").onclick = () => seekReplay(frame + 1);
$("replayPlay").onclick = () => playReplay(false);
$("replayFeed").onclick = () => { pauseReplay(); playReplay(true); };
replayTime.oninput = () => seekReplay(Number(replayTime.value));

$("eventPicker").onchange = e => {
  if (e.target.value) seekReplay(+e.target.value);
};

function isDecision(op) {
  return ["Fork","Prune","Restore","Reject","Accept"].includes(op.kind);
}

// Build the alternate input mode only on request. Each button retains the
// actual aligned frame for its own replay, even when the other column holds.
$("modeEvents").ontoggle = async () => {
  const paths = $("modePaths");
  if (!$("modeEvents").open || !replayData || paths.hasChildNodes()) return;
  const request = analysisRequest, current = replayData;
  const level = current.after.level;
  paths.textContent = "Comparing decisions…";
  try {
    const rows = [];
    for (const mode of ["incremental","batch"]) {
      const data = mode === current.planning?.mode ? current :
        await engine().replay(grammar.value, input.value, level, current.start, mode);
      if (request !== analysisRequest || !analysis.open) return;
      const row = element("div", "modePath");
      row.append(element("strong", "", mode === "batch" ? "Batch" : "Token by token"));
      for (const [at, [, i]] of data.frames.entries()) {
        const op = data.after.steps[i];
        if (!at || data.frames[at-1][1] === i || !isDecision(op)) continue;
        const button = element("button", ["Prune","Restore","Reject"].includes(op.kind) ? "change" : "");
        button.dataset.frame = mode + "-" + at;
        button.append(element("small", "", "Frame " + (at+1) + " "), element("span", "", op.kind));
        const label = op.kind + " " + op.detail + " at token " + op.pos;
        button.title = label;
        button.setAttribute("aria-label", "Frame " + (at+1) + " " + label + " · " + mode);
        if (data === replayData && frame === at) button.setAttribute("aria-current", "step");
        button.onclick = () => {
          pauseReplay();
          $("replayMode").value = mode;
          if (data !== replayData) renderReplay(data);
          seekReplay(at);
          replayTime.focus({preventScroll:true});
          $("replayTracks").scrollIntoView({block:"start"});
        };
        row.append(button);
      }
      rows.push(row);
    }
    paths.replaceChildren("Decisions in the " + level + " table. Select a frame to switch modes.", ...rows);
  } catch (error) {
    if (request === analysisRequest) paths.textContent = error.message;
  }
};

function renderReplay(data) {
  replayData = data;
  ReplayDiff.setup(data);
  const events = $("eventPicker");
  events.replaceChildren(new Option("Select a frame", ""));
  for (const [at, indices] of data.frames.entries()) {
    const labels = [];
    for (const [col, track] of [data.before, data.after].entries()) {
      const i = indices[col], op = track.steps[i];
      if (at && data.frames[at-1][col] !== i &&
          (isDecision(op) || op.fold != null))
        labels.push({level:track.level, text:op.kind + " " + op.detail + " @" + op.pos});
    }
    if (labels.length) {
      const text = labels.length === 2 && labels[0].text === labels[1].text
        ? "Both · " + labels[0].text
        : labels.map(label => label.level + " · " + label.text).join("  /  ");
      events.add(new Option("Frame " + (at+1) + "  /  " + text, String(at)));
    }
  }
  const plan = data.planning;
  const policy = !plan ? ""
    : plan.mode === "incremental" ? "Plan reductions with the current token only."
    : plan.window ? "Check up to " + plan.window + " following tokens at a fork."
    : "The error token disables future lookahead.";
  $("analysisSummary").replaceChildren(
    element("strong", "replayPolicy", "Recovery off · Rust actions off"),
    element("span", "", "Start " + data.start + " · " + data.tokens.length + (data.tokens.length === 1 ? " token" : " tokens")));
  if (plan) $("analysisSummary").append(element("span", "planningPolicy", policy
    + (plan.mode === "first" ? " Stop at the first match." : "")
    + (plan.merges ? " Merge actions are skipped. Preview stops at reductions." : "")));
  $("replay").hidden = false;
  replayTime.max = data.frames.length - 1;
  drawReplay(0);
}

let artifact;
function clearCertificate() {
  artifact = undefined;
  $("certificateResult").replaceChildren();
  $("certificateLevel").value = "";
}
analysis.addEventListener("close", () => {
  if (analysis.open) return;
  StateExplorer.reset();
  clearCertificate();
});

function showInspection(name, report) {
  const result = $("certificateResult");
  const facts = element("dl");
  for (const [key, value] of report.details) {
    facts.append(element("dt", "", key), element("dd", "", value));
  }
  result.replaceChildren(element("small", "", name), element("h3", "", report.title),
    element("p", "", report.summary), facts, element("p", "hint", report.scope));
}

async function inspectCertificate(file) {
  const request = ++analysisRequest;
  const result = $("certificateResult");
  const current = () => request === analysisRequest && analysis.open;
  result.textContent = "Comparing with the current grammar…";
  try {
    if (file) {
      artifact = undefined;
      if (file.size > 4 * 1024 * 1024) throw Error("Use a certificate up to 4 MiB.");
      const text = await file.text();
      if (!current()) return;
      artifact = { name: file.name, text };
    }
    const report = await engine().certificate(grammar.value, artifact.text,
      $("certificateLevel").value || undefined);
    if (current()) showInspection(artifact.name, report);
  } catch (error) {
    if (current()) result.replaceChildren(element("strong", "", "Could not match this document."),
      element("p", "", error.message));
  }
}
$("openCertificate").onclick = () => $("certificateFile").click();
$("certificateFile").onchange = e => {
  const [file] = e.target.files;
  e.target.value = "";
  if (file) inspectCertificate(file);
};
$("certificateLevel").onchange = () => { if (artifact) inspectCertificate(); };

let analysisLevel = "none", beforeCompression = false, selectedPair, inspectedState;
function setInspector(pre, state, count) {
  StateExplorer.reset();
  beforeCompression = pre;
  $("stateNumber").labels[0].textContent = pre ? "Analysis state" : "LR state";
  $("stateRange").textContent = pre ? "Before compression" : "0–" + (count - 1);
  if (pre) $("stateNumber").removeAttribute("max");
  else $("stateNumber").max = count - 1;
  $("stateNumber").value = state;
}

async function showAnalysis(compare, replay = false, certificate = false, table = "none", pre = false, pair) {
  StateExplorer.reset();
  selectedPair = null;
  $("lookahead").hidden = true;
  $("lookahead").replaceChildren();
  analysisLevel = table;
  beforeCompression = pre;
  $("stateNumber").labels[0].textContent = pre ? "Analysis state" : "LR state";
  pauseReplay();
  replayData = null;
  $("replayAnnouncement").textContent = "";
  $("modeEvents").open = false;
  $("modePaths").replaceChildren();
  $("replay").hidden = true;
  $("compareInput").setAttribute("aria-pressed", replay);
  analysis.querySelector(".shareView").hidden = replay || certificate;
  $("compareTables").setAttribute("aria-pressed", !replay && !certificate);
  $("compareCertificate").setAttribute("aria-pressed", certificate);
  $("certificatePanel").hidden = !certificate;
  $("optimizationLevel").parentElement.hidden = certificate;
  $("optimizationLevel").labels[0].hidden = certificate;
  clearCertificate();
  stop();
  ++selection;
  const request = ++analysisRequest;
  $("analysisTitle").replaceChildren(icon(compare ? "compare" : "analyze"),
    compare ? "Optimization" : "Grammar analysis");
  $("compareLevel").hidden = !compare;
  $("modePicker").hidden = !replay;
  $("stateTable").hidden = !compare || certificate;
  $("analysisState").hidden = $("inspectState").hidden = true;
  $("reports").hidden = false;
  $("reports").replaceChildren();
  $("tableSummary").replaceChildren();
  $("tableChanges").replaceChildren();
  $("analysisSummary").textContent = compare ? "Building both tables…" : "Checking grammar…";
  if (!analysis.open) analysis.showModal();
  analysis.scrollTop = 0;
  if (certificate) {
    $("analysisSummary").textContent = "Compare this grammar and its final LR table with a generator v2 certificate from rustylr --emit-certificate.";
    return;
  }
  try {
    const level = $("optimizationLevel").value;
    const result = replay ? await engine().replay(grammar.value, input.value, level, startRule.value || undefined, $("replayMode").value)
      : compare ? await engine().optimization(grammar.value, level) : await engine().analyze(grammar.value, table, true);
    if (request !== analysisRequest || !analysis.open) return;
    if (replay) {
      renderReplay(result);
      analysis.querySelector(".shareView").hidden = false;
      return;
    }
    if (compare) return renderComparison(result);
    const { algorithm, states, diagnostics } = result;
    const count = diagnostics.length;
    $("analysisSummary").textContent = algorithm + " · " + states + " states · " + (table === "none" ? "Unoptimized" : table) + " · "
      + (count ? count + (count === 1 ? " diagnostic" : " diagnostics") : "No diagnostics");
    // Trace states belong to one final table, never to its analysis table.
    const sameTable = !pre && (trace?.level ?? "none") === table;
    const initialState = sameTable ? (trace?.steps[index]?.state ?? 0) : 0;
    setInspector(pre, initialState, states);
    $("inspectState").hidden = false;
    let match;
    if (pair) {
      try { match = PlaygroundLinks.findPair(diagnostics, pair); }
      catch (error) { $("analysisSummary").textContent = error.message; }
    }
    let linked;
    function inspectCell(cell, button) {
      setInspector(true, cell.state);
      StateExplorer.open(button, cell, () => {
        if (selectedPair) setInspector(true, selectedPair.selection.state);
        else setInspector(pre, initialState, states);
      });
    }
    // Keep the actual input's conflicts together. Preserve the generator's
    // order within both groups and each report's original case numbers.
    const first = [], rest = [];
    for (const report of diagnostics) {
      const options = report.conflict ? Diagnostics.cases(report, trace, table) : [];
      (options.some(c => c.visit) ? first : rest).push({report, options});
    }
    if (first.length) $("analysisSummary").append(element("span", "caseSummary",
      first.length + " reached on this input · Rust actions off"));
    for (const {report, options} of [...first, ...rest]) {
      const compare = (initial, restore) => {
        $("reports").hidden = true;
        compareLookahead(report, initial, current => {
          selectedPair = current;
          setInspector(true, current.selection.state);
        }, (_, button) => inspectCell(selectedPair.selection, button), () => {
          const previous = selectedPair;
          selectedPair = null;
          $("lookahead").hidden = true;
          $("reports").hidden = false;
          setInspector(pre, initialState, states);
          restore(previous);
        });
      };
      const show = Diagnostics.render(report, table, compare, inspectCell, options);
      if (report === match?.report) linked = () => show(match.pair);
    }
    linked?.();
    return true;
  } catch (error) {
    if (request !== analysisRequest || !analysis.open) return;
    $("analysisSummary").textContent = replay ? "Could not replay this input." : "Could not build the grammar.";
    const match = /^Line (\d+) · /.exec(error.message);
    Diagnostics.render({ level: "error", line: match && Number(match[1]),
      message: match ? error.message.slice(match[0].length) : error.message });
  }
}
$("analyze").onclick = () => showAnalysis(false);
$("optimize").onclick = () => showAnalysis(true, !!trace);
$("compareTables").onclick = () => showAnalysis(true);
$("compareCertificate").onclick = () => showAnalysis(true, false, true);
$("compareInput").onclick = () => showAnalysis(true, true);
$("replayMode").onchange = () => showAnalysis(true, true);
$("optimizationLevel").onchange = () => showAnalysis(true, $("compareInput").getAttribute("aria-pressed") === "true");

StateExplorer.setup();

const breakpoints = new Set();
let breakpointSource, breakpointTable;
const statePanel = $("statePanel");
function markTimeline() {
  $("marks").replaceChildren();
  for (const {kind, count, position} of Playground.timelineMarks(trace.steps, breakpoints, $("marks").clientWidth)) {
    const tick = element("b", kind);
    if (count > 1) {
      tick.classList.add("cluster");
      tick.textContent = count;
    }
    tick.style.left = 100 * position + "%";
    $("marks").append(tick);
  }
}
function showStateButton(state) {
  const button = $("stateButton");
  button.hidden = false;
  button.replaceChildren("Context", element("span", "", "· State " + state));
  button.classList.toggle("pause", breakpoints.has(state));
  button.setAttribute("aria-label", "Context · State " + state + (breakpoints.has(state) ? ", breakpoint set" : ""));
}
// Keep the buttons mounted so a click, keyboard focus or tap survives
// the intervening reductions and the user can change destinations mid-play.
function makeTokens() {
  const tokens = $("tokens");
  [...trace.chars, "EOF"].forEach((char, i) => {
    const chip = element("button", "", visible(char));
    if (trace.attempts.length) chip.dataset.position = i;
    const label = i === trace.chars.length ? "EOF · Play to branch result" : "Play to " + token(i) + " at position " + i;
    chip.title = label;
    chip.tabIndex = i === 0 ? 0 : -1;
    chip.setAttribute("aria-label", label);
    // Keep long inputs a single Tab stop. Arrows choose a destination
    // without starting playback until Enter or Space is pressed.
    chip.onfocus = () => {
      tokens.querySelector('[tabindex="0"]').tabIndex = -1;
      chip.tabIndex = 0;
    };
    chip.onkeydown = event => {
      const at = { ArrowLeft: i - 1, ArrowRight: i + 1, Home: 0, End: trace.chars.length }[event.key];
      if (at === undefined || event.altKey || event.ctrlKey || event.metaKey) return;
      event.preventDefault();
      tokens.children[at]?.focus();
    };
    chip.onclick = () => playToToken(i);
    tokens.append(chip);
  });
}

function render(forward = false, undo) {
  const step = trace.steps[index], n = tokenRoute?.branch ?? step.branch;
  const before = (forward || undo) && beforeStep(undo ?? step, !!undo);
  Recovery.stages(step);
  Recovery.coverage(step);
  showStackChange(step);
  showStateButton(step.state);
  timeline.value = index;
  $("step").textContent = "Step " + (index + 1) + " / " + trace.steps.length;
  $("step").setAttribute("aria-label", $("step").textContent + " · Open trace navigator");
  timeline.setAttribute("aria-valuetext", $("step").textContent);
  for (const id of ["prev", "first"]) limitControl(id, index === 0);
  for (const id of ["next", "feed", "nextEvent"]) limitControl(id, index === trace.steps.length - 1);
  const [action, detail] = describe(step, n);
  const title = action === "Reject" && trace.branches.length > 1 ? "Branch " + (n + 1) + " rejected" : action;
  const kind = step.type === "accept" && trace.actionExample ? "reject" : step.phase || (step.resume ? "resume" : step.type);
  $("message").replaceChildren(element("strong", kind, title), detail);
  if (undo) $("message").prepend(element("span", "rewind", "◀ Rewind"));
  if (step.type === "fork") {
    // Jump to the exact occurrence in the DFS trace, so subsequent steps
    // and the time slider keep their original order.
    step.actions.forEach((choice, i) => {
      const btn = element("button", "choice", choiceLabel(choice, step));
      const target = Playground.choiceStep(trace.steps, index, i);
      btn.disabled = target < 0;
      btn.onclick = () => jumpTo(target);
      $("message").append(btn);
    });
  }
  const tokens = $("tokens");
  for (const [i, chip] of [...tokens.children].entries()) {
    Recovery.markToken(chip, i, step);
    chip.classList.toggle("read", i < step.pos);
    chip.classList.toggle("look", i === step.pos);
    chip.classList.remove("matched");
    if (step.type === "reduce" && i >= step.stack.at(-1).from && i < step.stack.at(-1).to) chip.classList.add("matched");
    if (i === step.pos) chip.setAttribute("aria-current", "step");
    else chip.removeAttribute("aria-current");
  }
  tokens.scrollLeft = tokens.children[step.pos].offsetLeft - tokens.firstChild.offsetLeft - tokens.clientWidth / 2;
  showBranch(n);
  Inspector.follow(step, n);
  Inspection.follow(step);
  highlightCase();
  drawTree(before, true);
}

// Native disabled buttons drop focus when keyboard playback reaches a boundary.
function limitControl(id, disabled) {
  const button = $(id);
  button.disabled = disabled && document.activeElement !== button;
  button.setAttribute("aria-disabled", disabled || id === "feed" && $("message").hasAttribute("aria-busy"));
}

let playbackEnd, tokenRoute;
function idlePlayButton() {
  const replay = trace && index === trace.steps.length - 1;
  $("play").replaceChildren(icon(replay ? "reset" : "play"));
  $("play").setAttribute("aria-label", replay ? "Replay from start" : "Play from current step");
  $("play").title = $("play").getAttribute("aria-label");
}
function stop() {
  clearTimeout(timer);
  timer = null;
  $("tokens").querySelector(".destination")?.classList.remove("destination");
  $("message").querySelector(".rewind")?.remove();
  $("message").removeAttribute("aria-busy");
  if (trace) limitControl("feed", index === trace.steps.length - 1);
  idlePlayButton();
}
function seek(target, forward = false, branch) {
  stop();
  tokenRoute = branch != null && branch !== trace.steps[target].branch ? Playground.tokenRoute(trace, branch) : null;
  index = target;
  idlePlayButton();
  render(forward);
}
function jumpTo(target) {
  seek(target, target === index + 1);
  timeline.focus({ preventScroll: true });
}
function scheduleStep() {
  clearTimeout(timer);
  timer = setTimeout(advance, 950 / Number($("speed").value));
}
function advance() {
  const direction = Math.sign(playbackEnd - index);
  const previous = trace.steps[index];
  if (tokenRoute) {
    const path = tokenRoute.indices;
    index = path[path.indexOf(index) + direction];
  } else index++;
  render(direction > 0, direction < 0 ? previous : undefined);
  if (breakpoints.has(trace.steps[index].state)) {
    $("message").prepend(element("strong", "reject", "Breakpoint · State " + trace.steps[index].state));
    stop();
  } else if (index === playbackEnd) stop();
  else scheduleStep();
}
function playToToken(position) {
  stop();
  // Retain the chosen branch even when rewinding into its shared prefix.
  tokenRoute ??= Playground.tokenRoute(trace, trace.steps[index].branch);
  playbackEnd = tokenRoute.targets[position];
  if (playbackEnd === index) return;
  $("tokens").children[position].classList.add("destination");
  startPlayback();
}
function play(oneToken = false) {
  if (timer) return stop();
  const end = trace.steps.length - 1;
  if (index === end) seek(0);
  if (!end) return;
  tokenRoute = null;
  playbackEnd = oneToken ? Playground.feedTarget(trace.steps, index) : end;
  startPlayback();
}
function startPlayback() {
  $("message").setAttribute("aria-busy", "true");
  $("play").replaceChildren(icon("pause"));
  $("play").setAttribute("aria-label", "Pause");
  $("play").title = "Pause";
  advance();
}

function showProblem(message) {
  const issue = Playground.problem(message);
  statusLabel(issue.label, issue.limit ? "" : "bad");
  const panel = element("div", "problem");
  panel.setAttribute("role", "alert");
  panel.append(element("strong", "", issue.limit ? "No complete trace" : issue.label),
    element("p", "", message));
  if (issue.limit) panel.append(element("small", "", issue.input ?
    "Shorten the input or simplify the grammar to get a complete result." :
    "Simplify the grammar before running the analysis again."));
  if (issue.token != null) {
    panel.append(element("small", "", "Enter space-separated %token names without Rust payloads."));
    if (active?.path && grammar.value === active.grammar && active.input)
      panel.append(element("code", "", active.input));
  }
  if (!issue.engine) {
    const fix = element("button", "", issue.input ? "Edit input" : issue.line ? "Go to line " + issue.line : "Edit grammar");
    fix.onclick = () => {
      if (!issue.input) return selectLine(issue.line ?? 1);
      input.focus();
      if (issue.token != null) {
        const part = [...input.value.matchAll(/\S+/g)][issue.token];
        if (part) input.setSelectionRange(part.index, part.index + part[0].length);
      }
    };
    panel.append(fix);
  }
  $("tree").append(panel);
}

function clearTrace(label, message) {
  InputCases.reset();
  // Hash navigation or a dropped file can replace the document underneath
  // the modal. Discard its report, source links and pending state request.
  if (analysis.open) {
    ++analysisRequest;
    analysis.close();
  }
  clearCase();
  stop();
  Inspection.reset();
  Inspector.reset();
  trace = tokenRoute = null;
  collapsed.clear();
  // Editing only the sample input does not renumber the parser states.
  if (grammar.value !== breakpointSource || treeLevel.value !== breakpointTable) breakpoints.clear();
  $("branchPanel").hidden = $("branchMeta").hidden = $("branchItem").hidden = $("outcomes").hidden = true;
  $("branchPanel").closest("main").append($("branchPanel"));
  $("pathTitle").removeAttribute("title");
  $("stateButton").hidden = true;
  $("stackChange").hidden = true;
  $("focusErrors").hidden = $("ranges").hidden = $("cohort").hidden = $("recovery").hidden = $("coverage").hidden = true;
  $("pathTitle").textContent = "Branches";
  resolution = null;
  $("precedence").hidden = true;
  $("groupings").replaceChildren();
  zoom = null;
  statusLabel(label);
  drawTree();
  $("message").textContent = label === "Error" ? "" : message;
  $("total").textContent = "";
  for (const id of ["paths", "jump", "tokens", "marks", "step", "scale"]) $(id).replaceChildren();
  $("step").removeAttribute("aria-label");
  timeline.value = 0;
  timeline.removeAttribute("aria-valuetext");
  for (const el of document.querySelectorAll(".viewer button, #timeline")) el.disabled = true;
  if (label === "Error") showProblem(message);
  else $("tree").append(element("p", "", "No active parse"));
}
const startRule = $("startRule"), examplePicker = $("example");
let mode, selectedStart, revision = 0;

function inputInfo() {
  const units = mode === "u8" ? "byte" : "token";
  const length = mode === "u8" ? new TextEncoder().encode(input.value).length
    : mode === "tokens" ? (input.value.match(/\S+/g) ?? []).length : [...input.value].length;
  input.style.height = input.value.includes("\n") ? "82px" : "";
  $("count").textContent = mode ? length + " " + units + (length === 1 ? "" : "s") : "";
  GrammarEditor.status();
}

function configureInput(model, start) {
  mode = model?.mode;
  const starts = model?.starts ?? [];
  startRule.replaceChildren();
  for (const name of starts) startRule.add(new Option(name));
  if (starts.includes(start)) startRule.value = start;
  if (model) selectedStart = startRule.value;
  if (model && active) active.defaultStart ??= starts[0];
  $("entry").hidden = starts.length < 2;
  $("inputLabel").textContent = mode === "tokens" ? "Token names" : mode === "u8" ? "UTF-8 input" : "Input";
  input.placeholder = mode === "tokens" ? "Space-separated names" : mode === "u8" ? "UTF-8 text" : "Empty input";
  inputInfo();
}

let lastEdit;
function edited(event) {
  // A single multiline insertion can fire thousands of input events, all
  // exposing the final value. Invalidate and redraw once per actual edit.
  // A run or document switch advances revision even for identical text.
  const field = event.target;
  if (lastEdit?.revision === revision && lastEdit.field === field && lastEdit.value === field.value) return;
  lastEdit = {revision:++revision, field, value:field.value};
  selection++;
  if (event.target === grammar) {
    highlight();
    selectedStart = startRule.value || selectedStart;
    configureInput(null);
  } else inputInfo();
  GrammarEditor.status(true);
  clearTrace("Edited", "Run the parser to update the trace.");
}

const treeLevel = $("treeLevel");
treeLevel.onchange = () => run();

// A linked CLI trace remains syntax-only on reruns and table changes.
async function run(initialStart, recovery = active?.recovery !== false) {
  const request = ++revision;
  selection++;
  const source = grammar.value, text = input.value;
  clearTrace("Running", "Building the trace…");
  let options;
  try {
    const runtime = engine();
    // Resolve all entry points before parsing an edited grammar. The engine
    // requires an explicit start for a grammar with more than one.
    if (!mode) {
      const model = await runtime.diagram(source);
      if (request !== revision) return;
      configureInput(model, initialStart ?? selectedStart ?? model.start);
      if (initialStart && !model.starts.includes(initialStart))
        throw Error("Unknown start symbol “" + initialStart + "”.");
    }
    const parse = (source, text, start) => (recovery ? runtime.recover : runtime.parse)(source, text, start, treeLevel.value);
    options = await Playground.compareArithmetic(source, text, { parse });
    if (request !== revision) return;
    const result = options.find(option => option.grammar === source)?.trace
      ?? await parse(source, text, startRule.value || undefined);
    if (request !== revision) return;
    trace = Recovery.prepare(result, source, recovery ? recoveryCases : []);
    if (!recovery) trace.recovery = false;
    treeLevel.options[0].textContent = treeLevel.value === "grammar" ? "Auto · " + (trace.level ?? "none") : "Auto";
    Inspector.load();
    configureInput(trace, trace.start);
  } catch (error) {
    if (request === revision) clearTrace("Error", error.message);
    return;
  }
  for (const el of document.querySelectorAll(".viewer button, #timeline")) el.disabled = false;
  breakpointSource = source;
  breakpointTable = treeLevel.value;
  timeline.max = trace.steps.length - 1;
  markTimeline();
  Recovery.setup();
  showGroupings(options);
  makePaths();
  Inspection.load();
  makeTokens();
  seek((trace.branches.find(b => b.accepted) ?? trace.branches.find(b => trace.steps[b.end].type === "reject") ?? trace.branches[0]).end);
  const c = active?.caseData;
  if (c && treeLevel.value === "none" && source === active.grammar.replace(/\r\n?/g, "\n") && text === c.input && trace.start === c.start) showCase(c);
  return true;
}

// Drafts live only in this tab. Opening another file, even one with the
// same basename, must not destroy the current grammar or its test input.
const entries = [], recoveryCases = [];
let active;
function addExample(name, example) {
  const copies = example.file && entries.filter(entry => entry.file === example.file).length;
  entries.push(example);
  examplePicker.add(new Option(copies ? name + " (" + (copies + 1) + ")" : name));
  examplePicker.selectedIndex = entries.length - 1;
  return loadExample();
}

async function loadExample(reset = false) {
  selection++;
  const request = ++revision;
  const next = entries[examplePicker.selectedIndex];
  if (active !== next) {
    if (active && !reset) active.draft = GrammarEditor.draft();
    // A case copy temporarily selects its resolved table. Restore Auto or
    // the editor's previous choice before applying a new link or copy.
    if (active?.returnLevel) treeLevel.value = active.returnLevel;
    if (next?.caseLevel) {
      next.returnLevel = treeLevel.value;
      treeLevel.value = next.caseLevel;
    } else if (next?.initialLevel && !next.draft) treeLevel.value = next.initialLevel;
  }
  active = next;
  if (!active) return;
  $("bindingToggle").setAttribute("aria-expanded", BindingExamples.includes(active));
  $("precedence").open = false;
  if (reset) {
    delete active.draft;
    delete active.diagramRule;
  }
  const example = active.draft ?? active;
  selectedStart = example.start;
  $("sourceLabel").textContent = active.file ? "File" : active.path ? active.group : "Example";
  examplePicker.title = active.path || active.file || active.name || "Example";
  grammar.value = example.grammar;
  input.value = example.input ?? "";
  grammar.scrollTop = grammar.scrollLeft = 0;
  if (active.jsonDiagnostics && example.grammar === active.grammar) {
    // Open the long JSON example near the actual recovery production.
    const line = grammar.value.split("\n").findIndex(s => s.includes("@error"));
    grammar.scrollTop = Math.max(0, line - 6) * parseFloat(getComputedStyle(grammar).lineHeight);
  }
  highlight();
  configureInput(null);
  if (!active.file || example.input || active.parse) return run(active.draft ? undefined : example.start);

  clearTrace("Opening", "Reading grammar…");
  try {
    const model = example.mode ? example : await engine().diagram(grammar.value);
    if (request !== revision) return;
    configureInput(model, example.start);
    clearTrace("Ready", mode === "tokens" ? "Enter space-separated %token names and run the parser."
      : "Enter input and run the parser.");
  } catch (error) {
    if (request === revision) clearTrace("Error", error.message);
  }
}

function saveGrammar() {
  const text = Playground.downloadText(active?.grammar ?? "", grammar.value);
  downloadGrammar(text, PlaygroundCommands.filename(active));
}
function downloadGrammar(text, filename) {
  const url = URL.createObjectURL(new Blob([text], { type: "text/plain;charset=utf-8" }));
  const link = document.createElement("a");
  link.href = url;
  link.download = filename;
  link.click();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
}

$("source").open = !matchMedia("(max-width: 780px)").matches;
async function addSamples() {
  const samples = await engine().samples();
  // Only samples shipped with the native engine support --sample.
  for (const sample of samples) sample.nativeSample = true;
  const afterGuided = samples.findIndex(entry => entry.group !== "Guided");
  recoveryCases.push(...recoveryExamples(samples.find(sample => sample.id === "json").grammar));
  samples.splice(afterGuided < 0 ? samples.length : afterGuided, 0, ...BindingExamples, ...recoveryCases);
  let group;
  for (const entry of samples) {
    if (group?.label !== entry.group) {
      group = document.createElement("optgroup");
      group.label = entry.group;
      examplePicker.append(group);
    }
    const option = new Option(entry.name, entry.id);
    option.title = entry.path || entry.name;
    group.append(option);
    entries.push(entry);
  }
}
examplePicker.onchange = () => loadExample();
$("saveGrammar").onclick = saveGrammar;
startRule.onchange = () => {
  selectedStart = startRule.value;
  if (active) active.diagramRule = selectedStart;
  GrammarEditor.status(true);
  run();
};
grammar.oninput = input.oninput = edited;
GrammarEditor.setup();
InputCases.setup();
$("run").onclick = () => run();
$("profile").onclick = () => openProfile();
function openProfile(target) {
  stop();
  const guided = active?.id === "guided/profile" && grammar.value === active.grammar && input.value === active.input;
  return DfsProfile.open({
    source: grammar.value, text: input.value, entry: startRule.value || selectedStart,
    starts: [...startRule.options].map(o => o.value), find: guided || !input.value,
    document: active, selectLine, target,
    openCopy(label, source, text, start) {
      const file = "profile-" + label.toLowerCase() + ".rustylr";
      addExample(file, {file, grammar:source, input:text, start, caseLevel:"none", parse:true, recovery:false});
      examplePicker.focus();
    },
  });
}
if (/Mac/.test(navigator.platform)) document.querySelector("kbd").textContent = "⌘ ↵";
document.addEventListener("keydown", event => {
  if (event.isComposing || !(event.ctrlKey || event.metaKey) || event.altKey || event.shiftKey || document.querySelector("dialog:modal")) return;
  const key = event.key.toLowerCase();
  if (!["enter", "s", "o"].includes(key)) return;
  event.preventDefault();
  if (key === "enter") run();
  else if (key === "s") saveGrammar();
  else $("openGrammar").click();
});
// Do not replace a focused node, split action or checkpoint control on a tick.
document.addEventListener("focusin", event => {
  if (timer && event.target.closest("#tree, #message, #jump")) stop();
});
$("play").onclick = () => play();
$("play").onkeydown = e => {
  if (e.repeat && (e.key === " " || e.key === "Enter")) e.preventDefault();
};
$("feed").onclick = () => { if (!timer && index < trace.steps.length - 1) play(true); };
$("speed").onchange = () => { if (timer) scheduleStep(); };
$("first").onclick = () => seek(0);
$("prev").onclick = () => { if (index) seek(index - 1); };
$("next").onclick = () => { if (index < trace.steps.length - 1) seek(index + 1, true); };
$("nextEvent").onclick = () => seek(Playground.nextEvent(trace.steps, index, breakpoints));
timeline.oninput = () => {
  const target = Number(timeline.value);
  seek(target, target === index + 1 && !timeline.matches(":active"));
};
$("focusErrors").onclick = () => {
  const button = $("focusErrors");
  button.setAttribute("aria-pressed", button.getAttribute("aria-pressed") !== "true");
  zoom = null;
  $("viewport").scrollTo(0, 0);
  drawTree(undefined, true);
};
$("fit").onclick = () => { zoom = "fit"; drawTree(); };
$("plus").onclick = () => { zoom = Math.min(4, actualScale * 1.25); drawTree(); };
$("minus").onclick = () => { zoom = actualScale / 1.25; drawTree(); };
const viewport = $("viewport");
new ResizeObserver(() => {
  // The message can wrap between steps. A redraw at the same dimensions
  // would discard the animation just started by render().
  if (trace && (viewWidth !== viewport.clientWidth || viewHeight !== viewport.clientHeight)) drawTree(undefined, true);
}).observe(viewport);
Discovery.setup();
Inspector.setup();
Inspection.setup();
TraceNavigator.setup();
clearTrace("Opening", "Loading examples…");
Navigation.start().catch(error => clearTrace("Error", error.message));
