"use strict";

const $ = id => document.getElementById(id);
function element(tag, className, text) {
  const el = document.createElement(tag);
  el.className = className;
  if (text !== undefined) el.textContent = text;
  return el;
}

const icons = {
  book: "M12 6Q7 3 2 5v15q5-2 10 1 5-3 10-1V5q-5-2-10 1v15",
  github: "M9 22v-3c-4 1-4-2-6-3m12 6v-4q0-2-1-2c4-.5 7-2 7-7q0-2-2-4 1-2 0-4l-4 2q-3-1-6 0L5 1Q4 3 5 5 3 7 3 9c0 5 3 6.5 7 7q-1 0-1 3",
  reset: "M3 5v6h6M3 11a9 9 0 1 1 2 7",
  code: "m6 7-5 5 5 5M18 7l5 5-5 5M14 3l-4 18",
  input: "M9 3h6m-3 0v18m-3 0h6M5 6H2v12h3M19 6h3v12h-3",
  down: "m6 9 6 6 6-6",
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
const visible = char => ({ " ": "␣", "\t": "⇥", "\n": "↵", "\r": "␍" })[char] ?? char;
const token = (pos = trace.steps[index].pos) =>
  pos === trace.chars.length ? "EOF" : "'" + visible(trace.chars[pos]) + "'";
const symbolLabel = s => s.startsWith("'") ? "'" + visible(s.slice(1, -1)) + "'" : s;
const production = rule => rule.lhs + " → " + (rule.rhs.map(symbolLabel).join(" ") || "ε");

function scrollEditor() {
  // A textarea has an extra line box after a final newline. Translate the
  // overlay directly so its own scroll bounds cannot clamp that last line.
  $("lines").style.transform = "translateY(" + -grammar.scrollTop + "px)";
  $("color").style.transform = "translate(" + -grammar.scrollLeft + "px," + -grammar.scrollTop + "px)";
}
function highlight() {
  const value = grammar.value;
  if (value.length > 4096) {
    $("lines").textContent = "";
    $("color").textContent = value;
    scrollEditor();
    return;
  }
  const lineCount = value.split("\n").length;
  $("lines").textContent = Array.from({ length: lineCount }, (_, n) => n + 1).join("\n");
  const pieces = value.split(/(\/\/[^\n]*|%%|%\w+|'(?:\\.|[^'\\\n])*')/g);
  $("color").replaceChildren();
  pieces.forEach((piece, i) => {
    const style = piece[0] === "%" ? "directive" : piece[0] === "/" ? "comment" : "literal";
    $("color").append(i % 2 ? element("span", style, piece) : piece);
  });
  scrollEditor();
}

// Reserve disjoint intervals so even asymmetric subtrees cannot overlap.
const space = items => items.reduce((sum, c) => sum + c.span + 44, -44);
function measure(node) {
  const children = (node.children ?? []).map(measure);
  const width = node.children ? Math.max(74, node.label.length * 11 + 28) : 42;
  const span = Math.max(width, space(children));
  const first = children[0], last = children.at(-1);
  // Center the parent over the outer child nodes, even if one subtree
  // stretches much further than the other.
  const mid = children.length ? (span + first.center - last.span + last.center) / 2 : span / 2;
  const center = Math.max(width / 2, Math.min(mid, span - width / 2));
  return { node, width, span, children, center };
}

function inspect(node) {
  $("inspect").hidden = !node;
  for (const [i, chip] of [...$("tokens").children].entries()) {
    chip.classList.toggle("selected", Boolean(node && i >= node.from && i < node.to));
  }
  if (!node) return;
  const step = trace.steps[node.step];
  $("inspect").textContent = (step.rule ? production(step.rule) : "Shift " + token(node.from))
    + "  ·  Step " + (node.step + 1) + "  ·  Select to jump";
}

function drawTree() {
  const view = $("viewport"), tree = $("tree");
  const { scrollLeft, scrollTop, clientWidth, clientHeight } = view;
  tree.replaceChildren();
  inspect(null);
  tree.style.width = tree.style.height = "";
  if (!trace) return;
  const { stack, type } = trace.steps[index];
  for (const id of ["fit", "plus", "minus"]) $(id).disabled = !stack.length;
  if (!stack.length) {
    tree.append(element("p", "", type === "reject" ? "No matching transition" : "Empty stack · next " + token()));
    $("scale").textContent = "100%";
    return;
  }
  const forest = stack.map(measure);
  const width = space(forest) + 48;
  const height = Math.max(...stack.map(t => t.depth ?? 0)) * 90 + 78;
  const fit = Math.min(1, clientWidth / width, clientHeight / height);
  // Auto-size short traces for reading. Explicit Fit can shrink further to
  // show a complete overview. Manual zoom remains stable across steps.
  const scale = zoom === "fit" ? fit : zoom ?? Math.max(.55, fit);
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
  const lines = new Map();
  function place(items, left, y, parentX) {
    for (const { node, children, width, span, center } of items) {
      // Center an infix token on its parent when its neighbors allow it.
      let x = left + center;
      if (items.length === 3 && items[1].node === node && !node.children && parentX !== undefined) {
        const [a, , b] = items;
        const low = left - 44 - a.span + a.center + (a.width + width) / 2 + 18;
        const high = left + span + 44 + b.center - (b.width + width) / 2 - 18;
        x = Math.max(low, Math.min(parentX, high));
      }
      if (parentX !== undefined) {
        const mid = y - 45;
        const path = svg("path", { d: "M " + parentX + " " + (y - 90)
          + " C " + parentX + " " + (mid + 22) + " " + x + " " + (mid - 22) + " " + x + " " + y });
        if (active.children?.includes(node)) path.classList.add("hot");
        edges.append(path);
        lines.set(node, path);
      }
      const label = node.children ? node.label : visible(node.label);
      const btn = element("button", "node" + (node.children ? "" : " leaf")
        + (node === active ? " current" : ""), label);
      btn.style.left = x + "px";
      btn.style.top = y + "px";
      btn.style.width = width + "px";
      btn.setAttribute("aria-label", (node.children ? "Nonterminal " : "Token ") + label
        + ", characters [" + node.from + ", " + node.to + "), jump to step " + (node.step + 1));
      function preview(selected) {
        inspect(selected ? node : null);
        for (const line of lines.values()) line.classList.remove("traced");
        function mark(part) {
          lines.get(part)?.classList.add("traced");
          part.children?.forEach(mark);
        }
        if (selected) mark(node);
      }
      btn.onpointerenter = btn.onfocus = () => preview(true);
      btn.onpointerleave = btn.onblur = () => preview(false);
      btn.onclick = () => jumpTo(node.step);
      diagram.append(btn);
      place(children, left + (span - space(children)) / 2, y + 90, x);
      left += span + 44;
    }
  }
  place(forest, 24, 39);
  box.append(diagram);
  tree.append(box);
  // Clearing the diagram can reset scroll offsets during layout.
  view.scrollTo((scrollLeft + clientWidth / 2) * ratio - clientWidth / 2,
    (scrollTop + clientHeight / 2) * ratio - clientHeight / 2);
}

// Let the browser size each track to its labels. Only the two junctions
// depend on the number of paths, so fonts and long names need no JS sizing.
function junction(count, repeat) {
  const end = 32 + (count - 1) * 64;
  const height = end + (repeat ? 48 : 32);
  const side = svg("svg", { "aria-hidden": true, width: count === 1 ? 16 : 36, height,
    viewBox: "0 0 36 " + height, preserveAspectRatio: "none" });
  let d = "M0 32H36";
  if (count > 1) {
    d += "M0 32q14 0 14 14V" + (end - 14) + "q0 14 14 14h8";
    for (let y = 96; y < end; y += 64) d += "M14 " + (y - 14) + "q0 14 14 14h8";
  }
  side.append(svg("path", { d }));
  if (repeat) {
    side.append(svg("path", { class: "return", d: "M36 140h-8q-14 0-14-14v-16q0-14 14-14h8" }));
  }
  return side;
}

function drawTracks(name, definitions) {
  const alternatives = definitions.get(name);
  const view = $("railView"), picker = $("railRule");
  const drawing = element("div", "railDrawing");
  const tracks = Playground.tracks(name, alternatives);
  const hints = [];
  for (const { paths, repeat } of tracks) {
    const routes = element("div", "routes");
    paths.forEach((path, i) => {
      const row = element("div", "railRow");
      row.setAttribute("role", "group");
      let label = "Alternative " + (i + 1) + " of " + paths.length;
      if (repeat) label = i ? "Repeatable sequence" : "Skip repetition";
      else if (tracks.length > 1) label = "Required once";
      row.setAttribute("aria-label", label);
      if (!path.length) row.append(element("span", "empty", "ε"));
      for (const symbol of path) {
        if (symbol === name) {
          const self = element("span", "self", symbol);
          self.setAttribute("role", "img");
          self.setAttribute("aria-label", "Recursive reference to " + symbol);
          self.prepend(icon("reset"));
          row.append(self);
        } else if (definitions.has(symbol)) {
          const link = element("button", "", symbol);
          link.setAttribute("aria-label", "Open rule " + symbol);
          link.onclick = () => {
            picker.value = symbol;
            picker.focus();
            drawTracks(symbol, definitions);
          };
          row.append(link);
        } else {
          row.append(element("span", "terminal", symbol));
        }
      }
      routes.append(row);
    });
    if (repeat) {
      const back = element("div", "return");
      back.append(element("span", "", "← Repeat"));
      back.setAttribute("aria-hidden", "true");
      routes.append(back);
      hints.push("The loop can repeat zero or more times.");
    }
    const side = junction(paths.length, repeat);
    drawing.append(side, routes, side.cloneNode(true));
  }
  if (drawing.querySelector(".empty")) hints.push("ε consumes nothing.");
  if (drawing.querySelector(".self")) hints.push("Dashed boxes call this rule again.");
  if (drawing.querySelector("button")) hints.push("Select a rule to follow it.");
  const hint = $("railHint");
  hint.textContent = hints.join(" ");
  hint.hidden = !hints.length;
  $("railSource").textContent = name + "\n  : " + alternatives.map(rhs => rhs.join(" ")).join("\n  | ") + " ;";
  view.replaceChildren(drawing);
  view.scrollLeft = view.scrollTop = 0;
}

$("diagram").onclick = () => {
  stop();
  const picker = $("railRule"), error = $("railError"), dialog = $("railroad");
  picker.replaceChildren();
  picker.onchange = null;
  $("railView").replaceChildren();
  $("railSource").textContent = "";
  error.textContent = "";
  try {
    const { start, definitions } = Playground.diagram(grammar.value);
    for (const name of definitions.keys()) picker.add(new Option(name));
    picker.value = start;
    picker.onchange = () => drawTracks(picker.value, definitions);
  } catch (err) {
    error.textContent = err.message;
  }
  error.hidden = !error.textContent;
  $("railContent").hidden = !error.hidden;
  dialog.showModal();
  // Reset scroll offsets once the viewport has a layout box.
  picker.onchange?.();
  dialog.scrollTop = 0;
};

function grouping(node, root = true) {
  if (!node.children) return visible(node.label);
  if (!node.children.length) return "ε";
  const body = node.children.map(child => grouping(child, false)).join("");
  return root || node.children.length === 1 ? body : "(" + body + ")";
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
  group.hidden = false;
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
    button.onclick = () => {
      grammar.value = option.grammar;
      run();
      group.querySelector('[aria-pressed="true"]').focus({ preventScroll: true });
    };
    group.append(button);
  }
}

function choiceLabel(action, split) {
  if (action.type === "shift") return "Shift " + token(split.pos);
  const rule = trace.rules[action.id];
  const shared = split.actions.some(other => other !== action && other.type === "reduce" &&
    trace.rules[other.id].lhs === rule.lhs);
  return "Reduce " + (shared ? production(rule) : rule.lhs);
}

function makePaths() {
  $("total").textContent = trace.branches.length;
  trace.branches.forEach(({ path, end, accepted }, n) => {
    const { stack } = trace.steps[end];
    const btn = element("button", "path");
    btn.append(element("span", "title", "Branch " + (n + 1)));
    const badge = element("span", "outcome " + (accepted ? "good" : "bad"));
    badge.append(icon(accepted ? "check" : "close"));
    badge.setAttribute("role", "img");
    badge.setAttribute("aria-label", accepted ? "Accepted" : "Rejected");
    btn.append(badge);
    const result = stack.map(node => grouping(node)).join(" ") || "∅";
    const choices = path.map(({ fork, choice }) => {
      const split = trace.steps[fork];
      return choiceLabel(split.actions[choice], split);
    });
    const summary = choices.join(" → ") || (accepted ? "No split" : "Rejected");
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
  for (const [i, button] of [...$("paths").children].entries()) {
    const selected = i === n;
    button.setAttribute("aria-pressed", selected);
    if (selected) {
      const container = $("paths");
      const offset = button.getBoundingClientRect().left - container.getBoundingClientRect().left;
      if (offset < 0 || offset + button.offsetWidth > container.clientWidth)
        container.scrollLeft += offset - 5;
    }
  }
  $("jump").replaceChildren();
  function jump(label, target, symbol) {
    const btn = element("button", "");
    btn.append(icon(symbol), label);
    btn.onclick = () => jumpTo(target);
    $("jump").append(btn);
  }
  if (branch.path.length) {
    const restore = branch.start || trace.branches[1].start;
    jump("Show split", trace.steps[restore].fork, "fork");
    jump("Backtrack", restore, "reset");
  }
}

function describe(step, n) {
  const { type, pos, rule, expected, fork, action, number } = step;
  switch (type) {
    case "start": return ["Start", "Next token is " + token() + "."];
    case "shift": return ["Shift", "Read " + token(pos - 1) + " onto the stack."];
    case "reduce": return ["Reduce", production(rule)];
    case "fork": return ["Split " + number, "On " + token() + " choose "];
    case "restore": return ["Backtrack", "Restore split " + trace.steps[fork].number + " at " + token()
      + ". Try " + choiceLabel(action, trace.steps[fork]) + "."];
    case "accept": return ["Accept", resolution ?? "Branch " + (n + 1) + " matched the entire input."];
    case "reject": return ["Reject", "Unexpected " + token() + ". Expected "
      + expected.map(s => s === "$" ? "EOF" : symbolLabel(s)).join(", ") + "."];
  }
}

function statusLabel(label, kind = "") {
  $("status").className = kind;
  $("status").replaceChildren(label);
  if (kind) $("status").prepend(icon(kind === "good" ? "check" : "close"));
}

function render() {
  const step = trace.steps[index], n = trace.branches.findIndex(b => index <= b.end);
  timeline.value = index;
  $("step").textContent = "Step " + (index + 1) + " / " + trace.steps.length;
  timeline.setAttribute("aria-valuetext", $("step").textContent);
  $("prev").disabled = $("first").disabled = index === 0;
  $("next").disabled = index === trace.steps.length - 1;
  if (step.type === "accept") statusLabel("Accepted", "good");
  else if (step.type === "reject") statusLabel("Rejected", "bad");
  else statusLabel("Branch " + (n + 1));
  const [action, detail] = describe(step, n);
  $("message").replaceChildren(element("strong", step.type, action), detail);
  if (step.type === "fork") {
    // Jump to the exact occurrence in the DFS trace, so subsequent steps
    // and the time slider keep their original order.
    step.actions.forEach((choice, i) => {
      const btn = element("button", "choice", choiceLabel(choice, step));
      const target = i === 0 ? index + 1 :
        trace.steps.findIndex(s => s.fork === index && s.action === choice);
      btn.onclick = () => jumpTo(target);
      $("message").append(btn);
    });
  }
  const tokens = $("tokens");
  tokens.replaceChildren();
  [...trace.chars, "EOF"].forEach((char, i) => {
    const chip = element("span", i < step.pos ? "read" : i === step.pos ? "look" : "", visible(char));
    if (i === step.pos) chip.setAttribute("aria-current", "step");
    tokens.append(chip);
  });
  tokens.scrollLeft = tokens.children[step.pos].offsetLeft - tokens.firstChild.offsetLeft - tokens.clientWidth / 2;
  showBranch(n);
  drawTree();
}

function stop() {
  clearInterval(timer);
  timer = null;
  $("play").replaceChildren(icon("play"));
  $("play").setAttribute("aria-label", "Play");
  $("play").title = "Play";
}
function seek(target) {
  stop();
  index = target;
  render();
}
function jumpTo(target) {
  seek(target);
  timeline.focus({ preventScroll: true });
}
function play() {
  if (timer) return stop();
  if (index === trace.steps.length - 1) index = 0;
  $("play").replaceChildren(icon("pause"));
  $("play").setAttribute("aria-label", "Pause");
  $("play").title = "Pause";
  render();
  timer = setInterval(() => {
    index++;
    render();
    if (index === trace.steps.length - 1) stop();
  }, 900 / Number($("speed").value));
}

function clearTrace(label, message) {
  stop();
  trace = null;
  resolution = null;
  $("groupings").hidden = true;
  $("groupings").replaceChildren();
  zoom = null;
  statusLabel(label);
  drawTree();
  $("tree").append(element("p", "", label === "Error" ? "Check the grammar and input." : "No active parse"));
  $("message").textContent = message;
  $("total").textContent = "0";
  for (const id of ["paths", "jump", "tokens", "marks", "step", "scale"]) $(id).replaceChildren();
  timeline.value = 0;
  timeline.removeAttribute("aria-valuetext");
  for (const el of document.querySelectorAll(".viewer button, #timeline")) el.disabled = true;
}
function edited() {
  highlight();
  const length = [...input.value].length;
  input.style.height = input.value.includes("\n") ? "82px" : "";
  $("count").textContent = length + (length === 1 ? " token" : " tokens");
  clearTrace("Edited", "Run the parser to update the trace.");
}
function run() {
  edited();
  let options;
  try {
    options = Playground.compareArithmetic(grammar.value, input.value);
    trace = options.find(option => option.grammar === grammar.value)?.trace
      ?? Playground.parse(grammar.value, input.value);
  } catch (error) {
    clearTrace("Error", error.message);
    return;
  }
  for (const el of document.querySelectorAll(".viewer button, #timeline")) el.disabled = false;
  timeline.max = trace.steps.length - 1;
  trace.steps.forEach(({ type }, i) => {
    if (type !== "fork" && type !== "restore") return;
    const tick = element("b", type);
    tick.style.left = 100 * i / timeline.max + "%";
    $("marks").append(tick);
  });
  showGroupings(options);
  makePaths();
  seek((trace.branches.find(b => b.accepted) ?? trace.branches[0]).end);
}
function loadExample() {
  const example = Playground.examples[$("example").selectedIndex];
  grammar.value = example.grammar;
  input.value = example.input;
  run();
}

$("source").open = !matchMedia("(max-width: 780px)").matches;
for (const { name } of Playground.examples) $("example").add(new Option(name));
$("example").onchange = $("reset").onclick = loadExample;
grammar.oninput = input.oninput = edited;
grammar.onscroll = scrollEditor;
$("run").onclick = run;
if (/Mac/.test(navigator.platform)) document.querySelector("kbd").textContent = "⌘ ↵";
document.addEventListener("keydown", event => {
  if (event.key === "Enter" && (event.ctrlKey || event.metaKey) && !document.querySelector("dialog[open]")) {
    event.preventDefault();
    run();
  }
});
// Do not replace a focused node, split action or checkpoint control on a tick.
document.addEventListener("focusin", event => {
  if (timer && event.target.closest("#tree, #message, #jump")) stop();
});
$("play").onclick = play;
$("speed").onchange = () => { if (timer) { stop(); play(); } };
$("first").onclick = () => seek(0);
$("prev").onclick = () => seek(index - 1);
$("next").onclick = () => seek(index + 1);
timeline.oninput = () => seek(Number(timeline.value));
$("fit").onclick = () => { zoom = "fit"; drawTree(); };
$("plus").onclick = () => { zoom = Math.min(4, actualScale * 1.25); drawTree(); };
$("minus").onclick = () => { zoom = actualScale / 1.25; drawTree(); };
new ResizeObserver(() => { if (trace) drawTree(); }).observe($("viewport"));
$("help").onclick = $("subset").onclick = event => {
  stop();
  const guide = $("guide");
  guide.showModal();
  guide.scrollTop = event.currentTarget === $("subset") ? $("syntax").offsetTop : 0;
};
loadExample();
