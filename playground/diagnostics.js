"use strict";

const Diagnostics = (() => {
  // Cells come from the inverse of the actual pruning pass. A state
  // number in the trace or a token's display spelling is not a key.
  function visits(t, level, selection) {
    if (!selection || !t?.cells || level !== "none" || t.level || t.multi ||
        t.attempts?.length || t.blocked >= 0 || t.branches.some(b => b.limited)) return [];
    const found = [];
    for (const [key, [state, terminal]] of Object.entries(t.cells)) {
      if (selection.state !== state || selection.terminal !== terminal) continue;
      const fork = +key, step = t.steps[fork];
      if (step?.type !== "fork" || step.on_error != null) continue;
      // An LR cell has at most one shift. The diagnostic encodes its
      // originating productions, the runtime action its transition target.
      const choices = selection.actions.map(id => step.actions.findIndex(a =>
        a.type === "shift" ? id.startsWith("s") : a.type === "reduce" && id === "r" + a.id));
      if (choices.includes(-1) || choices[0] === choices[1]) continue;
      const paths = choices.map(choice => {
        // A later fork can reject the first descendant but accept another.
        const all = t.branches.flatMap((b, id) => {
          if (!b.path.some(p => p.fork === fork && p.choice === choice)) return [];
          const last = t.steps[b.end];
          const accept = b.accepted && last.type === "accept" && last.pos === t.chars.length;
          return accept || !b.accepted && last.type === "reject" ? [{id, accept}] : [];
        });
        return all.find(p => p.accept) ?? all[0];
      });
      if (paths.every(Boolean)) found.push({fork, paths, ambiguous:paths.every(p => p.accept)});
    }
    return found;
  }

  function cases(report, t, level) {
    const options = (report.lookahead ?? []).map(pair => ({...pair, pair}));
    for (const data of report.conflict.ambiguous)
      options.push({...data, ...data.cell});
    return options.sort((a,b) => a.number - b.number).flatMap(item => {
      const matches = visits(t, level, item.selection);
      if (!matches.length) return [item];
      return matches.map(visit => ({...item, visit}));
    });
  }

  function verdict(item) {
    const result = item.pair?.result;
    if (!result) return "Ambiguity evidence";
    if (result.kind === "bounded") return "Lookahead k ≤ " + result.tokens;
    if (result.kind === "unbounded") return "No fixed lookahead bound";
    return "Lookahead unknown";
  }

  function reportText(message, open, title = "Original report", label = "Copy report") {
    const section = element("details", "rawReport");
    section.open = open;
    const text = element("pre", "", message);
    text.tabIndex = 0;
    const copy = element("button", "", label);
    const status = element("span");
    status.setAttribute("role", "status");
    copy.onclick = async () => {
      try {
        await navigator.clipboard.writeText(message);
        status.textContent = "Copied";
      } catch {
        section.open = true;
        text.focus();
        document.getSelection().selectAllChildren(text);
        status.textContent = "Text selected. Use Copy.";
      }
    };
    const controls = element("div", "reportCopy");
    controls.append(copy, status);
    section.append(element("summary", "", title), controls, text);
    return section;
  }

  function render(report, level, onCompare, onInspect, options = []) {
    const {line, conflict, message} = report;
    const item = element("article");
    const top = element("div", "row");
    top.append(element("span", "level " + report.level, report.level));
    if (line) {
      const jump = element("button", "", "Line " + line);
      jump.onclick = () => { analysis.close(); selectLine(line); };
      top.append(jump);
    }
    item.append(top);
    $("reports").append(item);
    if (!conflict) {
      const [title, ...more] = message.split("\n");
      item.append(element("h3", "", title));
      if (more.length || report.level !== "error") item.append(reportText(message, report.level === "error"));
      return;
    }
    const result = trace, current = revision;
    const heading = element("h3", "", conflict.kind);
    heading.append(element("code", "", conflict.tokens.join(" · ")));
    top.append(heading);
    const picker = element("select");
    picker.setAttribute("aria-label", "Conflict case and visit on " + conflict.tokens.join(", "));
    if (options.length > 1) {
      for (const option of options) {
        const step = option.visit && result.steps[option.visit.fork];
        picker.add(new Option("Case " + option.number + " · " + option.actions.map(a => a.label).join(" / ") +
          (step ? " · Split " + step.number : "")));
      }
      const box = element("div", "picker");
      box.append(picker, icon("down"));
      item.append(box);
    }
    const caption = element("div", "caseCaption"), body = element("div", "caseBody");
    caption.setAttribute("role", "status");
    item.append(caption, body);
    const notes = [];
    if (conflict.incomplete) notes.push("Some action pairs could not be checked.");
    if (conflict.lalr_merge) notes.push("This group includes conflicts from LALR merging.");
    if (!options.length) notes.push("No pair example is available. See the original report.");
    if (notes.length) item.append(element("p", "caseNote", notes.join(" ")));
    item.append(reportText(message, false));
    if (!options.length) return;

    function draw(option) {
      const {visit, selection, actions, pair} = option;
      picker.selectedIndex = options.indexOf(option);
      item.classList.toggle("visited", !!visit);
      body.replaceChildren();
      caption.replaceChildren(element("strong", "", verdict(option)));
      if (option.token && conflict.tokens.length > 1) caption.append(element("code", "", option.token));
      if (visit) {
        const step = result.steps[visit.fork];
        caption.append(element("span", "matchedCase", "At " + token(step.pos) + " · Position " + step.pos +
          (visit.ambiguous ? " · Both branches accept" : " · Split reached")));
      } else caption.append(element("span", "", !selection ? "No exact cell available" :
        !result ? "Run an input to find this split" :
        result.level || level !== "none" ? "Split links require the none table" :
        result.blocked >= 0 || result.branches.some(b => b.limited) ? "Incomplete search · No split links" :
        result.multi || result.attempts?.length ? "Recovery trace · No split links" :
        "No matching pair to compare on this input"));

      function follow(at, branch) {
        if (current !== revision || result !== trace) return showAnalysis(false);
        analysis.close();
        if (trace.branches.length > 2) {
          trace.pair = visit.paths.map(p => p.id);
          makePaths();
        }
        seek(at, false, branch);
        timeline.focus({preventScroll:true});
        $("timeline").scrollIntoView({block:"nearest"});
      }
      const columns = element("div", "actionPair");
      for (const [i, action] of actions.entries()) {
        const column = element("div");
        column.append(element("strong", "", action.label), element("code", "", action.production));
        if (visit) {
          const {id, accept} = visit.paths[i], end = result.branches[id].end;
          const go = element("button", accept ? "acceptedPath" : "rejectedPath", "Branch " + (id+1) +
            " · " + (accept ? "Accept" : "Reject at " + token(result.steps[end].pos)) + " · Step " + (end+1));
          go.onclick = () => follow(end);
          column.append(go);
        }
        columns.append(column);
      }
      body.append(columns);
      const links = element("div", "caseLinks");
      body.append(links);
      if (visit) {
        const split = element("button", "visitSplit", "Show split · Step " + (visit.fork+1));
        split.onclick = () => follow(visit.fork);
        links.append(split);
        const ids = visit.paths.map(p => p.id);
        const comparison = Playground.compareBranches(result, ids);
        if (comparison) {
          const {pos, targets} = comparison;
          const open = element("button", "comparePosition", "Compare at " + token(pos) +
            " · Steps " + targets.map(i => i+1).join(" / "));
          const i = Math.max(0, targets.findIndex(at => result.steps[at].type !== "reject"));
          open.onclick = () => follow(targets[i], ids[i]);
          links.append(open);
        }
      }
      if (pair) {
        const compare = element("button", "compareLookahead", "Compare lookahead");
        compare.onclick = () => onCompare(pair, selected => {
          if (selected !== pair) selectPair(selected);
          body.querySelector(".compareLookahead")?.focus();
        });
        links.append(compare);
      }
      if (selection) {
        const inspect = element("button", "inspectCell", "Analysis state " + selection.state);
        inspect.onclick = () => onInspect(selection, inspect);
        links.append(inspect);
      }
      if (pair?.result.kind === "unknown") body.append(element("p", "caseNote", pair.result.reason));
    }
    picker.onchange = () => draw(options[picker.selectedIndex]);
    const preferred = items => items.find(o => o.visit?.ambiguous) ?? items.find(o => o.visit) ?? items[0];
    function selectPair(first) {
      const linked = preferred(options.filter(o => o.pair?.number === first.number));
      if (linked) draw(linked);
      return linked;
    }
    draw(preferred(options));
    return first => {
      if (selectPair(first)) body.querySelector(".compareLookahead").click();
    };
  }
  return {render, visits, cases, reportText};
})();
if (typeof module !== "undefined") module.exports = Diagnostics;
