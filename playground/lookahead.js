"use strict";

// Show the analyzer's own evidence. A viable prefix can contain nonterminals,
// and a representative next token can still lead to a dead end.
function compareLookahead(report, initial, select, inspect, close) {
  const panel = $("lookahead");
  const title = element("div", "pairTitle");
  const heading = element("h3", "", "Compare lookahead");
  heading.tabIndex = -1;
  const state = element("button", "pairState");
  const back = element("button", "pairBack", "Back to report");
  back.onclick = close;
  title.append(heading, state, back);
  const choices = element("div", "pairChoices");
  choices.setAttribute("role", "group");
  choices.setAttribute("aria-label", "Action pairs in this diagnostic");
  const content = element("div", "pairContent");
  panel.replaceChildren(title, element("p", "pairSource", report.level + " · " +
    (report.line ? "Line " + report.line + " · " : "") + report.message.split("\n")[0]), choices, content);
  panel.hidden = false;
  let showTraces = false;

  function draw(pair) {
    select(pair);
    const {actions, token, prefix, shared, next, result, selection} = pair;
    const infinite = result.kind === "unbounded";
    const bounded = result.kind === "bounded";
    const verdict = bounded ? "k ≤ " + result.tokens : infinite ? "No fixed bound" : "Unknown";
    state.textContent = "Inspect analysis state " + selection.state;
    state.onclick = () => inspect(selection.state, state);
    for (const [i, b] of [...choices.children].entries())
      b.setAttribute("aria-pressed", String(report.lookahead[i] === pair));

    const label = element("div", "pairVerdict");
    label.setAttribute("role", "status");
    label.append(element("strong", result.kind, verdict), element("span", "", "Token 1"),
      element("code", "", token));
    const context = element("div", "pairPrefix");
    if (infinite) {
      const {entry, repeat} = result;
      context.append("Input before the conflict  ");
      if (repeat) {
        const [from, to] = repeat;
        context.append(element("code", "", entry.slice(0,from).join(" ")),
          element("code", "repeat", "(" + entry.slice(from,to).join(" ") + ")ⁿ"),
          element("code", "", entry.slice(to).join(" ")), "  n ≥ 1");
      } else context.append(element("code", "", entry.join(" ") || "ε"));
    } else {
      context.append("Example stack prefix  ", element("code", "", prefix.join(" ") || "ε"));
    }
    const scroller = element("div", "pairScroll");
    scroller.tabIndex = 0;
    scroller.setAttribute("role", "region");
    scroller.setAttribute("aria-label", "Lookahead tokens by action");
    const note = element("p", "pairNote", bounded ?
      "This upper bound covers all incoming stacks for this pair in this cell. The rows show one example." :
      infinite ? "Both paths can share arbitrarily long prefixes and still finish. Their endings may differ." :
      result.reason + " For this pair the bound and ambiguity remain undecided.");
    const rules = element("div", "pairRules");
    if (pair.incomplete) note.append(" Some other pairs could not be checked.");
    if (pair.lalr_merge) note.append(" This group also includes conflicts caused by LALR state merging.");
    for (const a of actions) {
      const row = element("div");
      row.append(element("strong", "", a.label), element("code", "", a.production));
      rules.append(row);
    }
    content.replaceChildren(label, note, context, scroller, rules);
    if (actions.some(a => a.backtrace.length)) {
      const details = element("details", "pairTraces");
      const columns = element("div");
      details.open = showTraces;
      details.ontoggle = () => { if (details.isConnected) showTraces = details.open; };
      for (const a of actions) {
        const column = element("section");
        column.append(element("strong", "", a.label));
        for (const line of a.backtrace)
          column.append(element("code", "", line.trim()));
        if (!a.backtrace.length) column.append("No backtrace available.");
        columns.append(column);
      }
      details.append(element("summary", "", "Compare production backtraces"),
        element("p", "", "The dot marks the parser position in each LR item. Rows show grammar context for each action."), columns);
      content.append(details);
    }

    const showNext = !infinite && next.some(tokens => tokens.length);
    const overlap = next[0].some(token => next[1].includes(token));
    function drawTable(count) {
      const table = element("table");
      const head = table.createTHead().insertRow();
      const titles = ["Action", ...Array.from({length: count}, (_,i) => i+1)];
      if (showNext) titles.push("Next · " + (count+1));
      for (const name of titles) head.append(element("th", "", name));
      const body = table.createTBody();
      for (const [i,a] of actions.entries()) {
        const row = body.insertRow();
        const name = element("th", "", a.label);
        name.scope = "row";
        row.append(name);
        const tokens = infinite ? result.head[i] : [token, ...shared];
        for (let j=0; j<count; j++) {
          const repeated = j >= tokens.length;
          const text = repeated ? result.cycle[i][(j-tokens.length) % result.cycle[i].length] : tokens[j];
          const cell = row.insertCell();
          cell.className = j === 0 ? "current" : repeated ? "repeat" : "shared";
          cell.append(element("code", "", text));
        }
        if (showNext) {
          const cell = row.insertCell();
          cell.className = overlap ? "shared" : "next";
          cell.append(element("code", "", next[i].join(" · ") || "—"));
        }
      }
      scroller.replaceChildren(table);
    }
    if (infinite) {
      const control = element("label", "pairRange", "Shared tokens");
      const slider = element("input");
      slider.type = "range";
      slider.min = 1;
      slider.max = 32;
      slider.value = 6;
      const length = element("output");
      control.append(slider, length);
      scroller.before(control);
      slider.oninput = () => {
        length.textContent = slider.value;
        drawTable(+slider.value);
      };
      slider.oninput();
      for (const [i,cycle] of result.cycle.entries()) {
        const row = element("div", "pairPrefix", "Path " + (i+1) + "  ");
        row.append(element("code", "", result.head[i].join(" ")),
          element("code", "repeat", "(" + cycle.join(" ") + ")…"));
        rules.before(row);
      }
    } else {
      drawTable(1 + shared.length);
      scroller.after(element("p", "pairNote", showNext ?
        "Next shows representative possibilities. A token may still lead to a dead end." :
        "No next-token comparison is available for this example."));
    }
  }
  for (const pair of report.lookahead) {
    const b = element("button", "", "Case " + pair.number + " · " + pair.actions.map(a => a.label).join(" / "));
    b.onclick = () => draw(pair);
    choices.append(b);
  }
  draw(initial);
  heading.focus({preventScroll:true});
  panel.scrollIntoView({block:"nearest"});
}
