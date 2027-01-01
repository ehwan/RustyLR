"use strict";

const Diagrams = (() => {
  const open = rule => openDiagram(undefined, undefined, rule);

  // A single shift may originate in multiple written rules. The diagnostic
  // supplies their names directly, independent of the abbreviated text.
  function action(container, {label, production, sources = []}) {
    const heading = element("div", "diagramAction");
    heading.append(element("strong", "", label));
    const many = sources.length > 1;
    const links = many ? element("details", "diagramOptions") : heading;
    if (many) links.append(element("summary", "", "Diagrams (" + sources.length + ")"));
    for (const name of sources) {
      const button = element("button", "diagramLink", many ? name : "Diagram");
      button.setAttribute("aria-label", many ? name + " diagram" : "Diagram for " + name);
      button.setAttribute("aria-haspopup", "dialog");
      button.title = "Open the diagram for " + name;
      button.onclick = () => open(name);
      links.append(button);
    }
    if (many) heading.append(links);
    container.append(heading, element("code", "", production));
  }

  function history(picker) {
    const previous = [], back = $("ruleBack");
    let rule = picker.value;
    function select() {
      if (rule !== picker.value) previous.push(rule);
      rule = picker.value;
      back.disabled = !previous.length;
      back.title = previous.length ? "Back to " + previous.at(-1) : "No previous rule";
      back.setAttribute("aria-label", previous.length ? back.title : "Previous rule");
    }
    back.onclick = () => {
      rule = picker.value = previous.pop();
      picker.onchange();
      if (back.disabled) picker.focus();
    };
    select();
    return select;
  }

  // One tab stop for all graph nodes. Traverse in visual row order even
  // for cycles, overlapping routes and components with no outgoing edge.
  function keyboard(points) {
    const ordered = points.sort((a,b) => a.y - b.y || a.x - b.x).map(p => p.node);
    let current = ordered.find(node => node.getAttribute("aria-pressed") === "true") ?? ordered[0];
    if (!current) return;
    current.tabIndex = 0;
    for (const [i,node] of ordered.entries()) {
      node.onfocus = () => {
        current.tabIndex = -1;
        current = node;
        node.tabIndex = 0;
      };
      node.onkeydown = event => {
        if (event.ctrlKey || event.metaKey || event.altKey) return;
        if (event.key === "Enter" || event.key === " ") {
          event.preventDefault();
          if (event.repeat) return;
          node.onclick();
          // Expansion can hit the graph size limit and show only a notice.
          const box = $("graphView");
          (box.querySelector('[aria-pressed="true"]') ?? box).focus();
          return;
        }
        const next = {ArrowLeft:i-1, ArrowUp:i-1, ArrowRight:i+1, ArrowDown:i+1,
          Home:0, End:ordered.length-1};
        if (!Object.hasOwn(next, event.key)) return;
        event.preventDefault();
        ordered[next[event.key]]?.focus();
      };
    }
  }

  function setup() {
    const selector = $("graphMode");
    const modes = [...$("graphModes").children];
    for (const button of modes) selector.add(new Option(button.textContent, button.dataset.view));
    selector.onchange = () => modes[selector.selectedIndex].click();
    $("backToAnalysis").onclick = () => railroad.close();
  }

  return {open, action, history, keyboard, setup};
})();
