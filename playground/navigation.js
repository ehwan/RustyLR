"use strict";

// Verify both accepted paths against the table rebuilt in this browser.
function verifyCase(t, c) {
  const f = t.steps[c.fork];
  const text = t.mode === "u8" ? Array.from(new TextEncoder().encode(c.input),
    b => "0x" + b.toString(16).toUpperCase().padStart(2,"0")) :
    t.mode === "tokens" ? c.input.split(" ").filter(Boolean) : [...c.input];
  if (t.start !== c.start || t.mode !== (c.mode ?? "char") ||
      t.chars.length !== text.length || t.chars.some((s,i) => s !== text[i]) ||
      f?.type !== "fork" || f.pos !== c.pos || c.choices[0] === c.choices[1] ||
      c.branches[0] === c.branches[1]) return false;
  return [0,1].every(i => {
    const choice = c.choices[i], a = f.actions[choice], b = t.branches[c.branches[i]];
    return b?.accepted && t.steps[b.end].type === "accept" &&
      b.path.some(p => p.fork === c.fork && p.choice === choice) &&
      (a?.type === "shift" ? c.actions[i] === null :
        a?.type === "reduce" && a.id === c.actions[i]);
  });
}

function clearCase() {
  $("evidence").hidden = true;
  $("evidence").replaceChildren();
}
function highlightCase() {
  if (index === active?.caseData?.fork && !$("evidence").hidden)
    statusLabel("Split " + trace.steps[index].number);
  for (const b of $("evidence").querySelectorAll("button"))
    b.setAttribute("aria-pressed", String(+b.dataset.step === index));
}
function showCase(c) {
  if (!verifyCase(trace, c)) {
    clearTrace("Mismatch", "Could not verify both branches. Analyze the current grammar again.");
    return;
  }
  const f = trace.steps[c.fork], panel = $("evidence");
  const header = element("div", "evTitle");
  header.append(element("strong", "", "Start " + c.start + "  ·  " +
    (f.pos === trace.chars.length ? "EOF" : "Token " + (f.pos + 1) + " of " + trace.chars.length + "  ·  " + JSON.stringify(trace.chars[f.pos]))),
    element("span", "", "Analysis state " + c.analysis + "   /   Playground state " + f.state));
  const actions = element("div", "evActions");
  function button(title, detail, target) {
    const b = element("button", "");
    b.append(element("strong", "", title), element("code", "", detail));
    b.dataset.step = target;
    b.onclick = () => seek(target);
    actions.append(b);
  }
  button("Split " + f.number, "Step " + (c.fork+1), c.fork);
  const trees = c.branches.map(i => trace.steps[trace.branches[i].end].stack);
  function named(node) {
    if (!node.children) return visible(node.label);
    return node.label + "(" + node.children.map(named).join(" ") + ")";
  }
  const labels = trees.map(stack => stack.map(node => grouping(node)).join(" "));
  c.branches.forEach((n, i) => {
    const tree = labels[0] !== labels[1] ? labels[i] : trees[i].map(named).join(" ");
    button("Branch " + (n+1) + "  ·  " + (c.actions[i] === null ? "Shift" : "Reduce " + trace.rules[c.actions[i]].lhs), tree, trace.branches[n].end);
  });
  panel.append(header, actions);
  panel.hidden = false;
  seek(c.fork);
}

const Navigation = (() => {
  const links = PlaygroundLinks;
  let cached, pending, generation = 0;

  function notice(message = "", choose = false) {
    $("linkText").textContent = message;
    $("pickLinked").hidden = !choose;
    $("linkNotice").hidden = !message;
  }

  function current() {
    if (railroad.open) {
      const diagram = {op:"diagram", rule:$("railRule").value};
      if (!$("graphPanel").hidden) {
        diagram.graph = $("graphModes").querySelector('[aria-pressed="true"]').dataset.view;
        diagram.start = $("graphStart").value;
      }
      return diagram;
    }
    if (analysis.open) {
      if (!$("certificatePanel").hidden) throw Error("Certificate files must be opened separately.");
      const compare = !$("compareLevel").hidden;
      const level = compare ? $("optimizationLevel").value : analysisLevel;
      if (replayData) return {op:"replay", input:input.value, start:replayData.start,
        level, mode:$("replayMode").value, frame:frame+1, frameKey:links.frameKey(replayData, frame)};
      if (!$("analysisState").hidden) return {op:"state", index:$("stateNumber").valueAsNumber,
        level:compare ? $("stateLevel").value : level, analysis:beforeCompression};
      if (selectedPair) return {op:"lookahead", level, selection:selectedPair.selection};
      return {op:compare ? "optimization" : "analyze", level};
    }
    if (!trace) return input.value ? {op:"parse",input:input.value,start:startRule.value || undefined} : {op:"grammar"};
    const target = {op:"parse", input:input.value, start:trace.start, ...links.position(trace, index),
      level:treeLevel.value, context:statePanel.open, recovery:trace.recovery};
    if (!$("evidence").hidden) {
      const {start, input, ...conflict} = active.caseData;
      target.conflict = conflict;
    }
    return target;
  }

  async function open(name, source, target, sampleId) {
    pending = null;
    notice();
    for (const dialog of document.querySelectorAll("dialog[open]")) dialog.close();
    const entry = {file:name, grammar:source, sampleId};
    if (target.op === "parse") {
      treeLevel.value = target.level ?? "none";
      entry.parse = true;
      entry.recovery = target.recovery;
      entry.input = target.input;
      entry.start = target.start;
      if (target.conflict) entry.caseData = {...target.conflict, start:target.start, input:target.input};
    }
    const ready = await addExample(name, entry);
    if (active !== entry) return;
    switch (target.op) {
      case "parse":
        if (!ready || !trace) return;
        if (target.step || target.result) {
          try { seek(links.resolve(trace, target)); }
          catch (error) { clearTrace("Unavailable", error.message); throw error; }
        }
        if (target.context) $("stateButton").click();
        return;
      case "diagram":
        await openDiagram();
        if (railroad.open && target.rule) {
          if (![...$("railRule").options].some(o => o.value === target.rule)) {
            railroad.close();
            throw Error("This rule is unavailable.");
          }
          $("railRule").value = target.rule;
          $("railRule").onchange();
          if (target.graph) {
            if (![...$("graphStart").options].some(o => o.value === target.start)) {
              railroad.close();
              throw Error("This start symbol is unavailable.");
            }
            $("graphStart").value = target.start;
            $("showGraph").click();
            for (const mode of $("graphModes").children)
              if (mode.dataset.view === target.graph) mode.click();
          } else $("showRail").click();
        }
        return;
      case "analyze":
      case "lookahead":
      case "state":
        await showAnalysis(false, false, false, target.level, target.analysis === true, target.selection);
        if (active !== entry) return;
        if (target.op === "state" && analysis.open && !$("inspectState").hidden) {
          $("stateNumber").value = target.index;
          $("inspectState").requestSubmit();
          $("analysisState").scrollIntoView({block:"nearest"});
        }
        return;
      case "optimization":
        $("optimizationLevel").value = target.level;
        return showAnalysis(true);
      case "replay":
        if (target.start && ![...startRule.options].some(o => o.value === target.start))
          throw Error("Unknown start symbol.");
        input.value = target.input;
        inputInfo();
        if (target.start) startRule.value = target.start;
        $("optimizationLevel").value = target.level;
        $("replayMode").value = target.mode;
        await showAnalysis(true, true);
        if (active === entry && target.frame && replayData) {
          try { seekReplay(links.resolveFrame(replayData, target)); }
          catch (error) { $("analysisSummary").textContent = error.message; }
        }
    }
  }

  async function drop(name, source, request) {
    try {
      const replay = links.readReplay(source);
      if (replay && !pending) {
        await open(name, replay.source, replay.target);
        return true;
      }
      if (pending) {
        const expected = pending;
        const text = replay?.source ?? source;
        const match = name === expected.params.get("file") &&
          await links.checksum(text) === expected.params.get("check");
        if (request !== selection || pending !== expected) return true;
        if (match) await open(name, text, expected.target);
        else notice("This file does not match the linked grammar. Choose " + expected.params.get("file") + " or dismiss the link.", true);
        return true;
      }
      notice();
      return false;
    } catch (error) {
      notice(error.message);
      pending = null;
      return true;
    }
  }

  async function navigate() {
    const fragment = location.hash.slice(1);
    const rev = document.body.dataset.revision;
    pending = null;
    notice();
    try {
      if (!fragment || fragment.startsWith("v1/")) {
        if (!cached) return;
        const t = fragment ? links.local(cached, rev, fragment) : {op:"grammar"};
        return await open(cached.name, cached.grammar, t);
      }
      if (!fragment.startsWith("v=")) return;
      const {params, target} = links.decode(fragment);
      if (params.has("document")) {
        if (!cached || params.get("document") !== rev) throw Error("Outdated link. Recompile to open the new version.");
        return await open(cached.name, cached.grammar, target);
      }
      if (params.has("sample")) {
        const sample = entries.find(e => e.id === params.get("sample"));
        if (!sample) throw Error("This sample is unavailable.");
        return await open(sample.name, sample.grammar, target, sample.id);
      }
      if (params.has("source")) return await open("linked.rustylr", params.get("source"), target);
      pending = {params, target};
      clearTrace("Waiting", "Open the matching grammar to load this view.");
      notice("Drop " + params.get("file") + " to open this view.", true);
    } catch (error) {
      if (cached && (!active || fragment.startsWith("v1/"))) await open(cached.name, cached.grammar, {op:"grammar"});
      notice(error.message);
    }
  }

  function share() {
    stop();
    pauseReplay();
    let target;
    try { target = current(); }
    catch (error) { $("analysisSummary").textContent = error.message; return; }
    const source = grammar.value;
    const file = active?.file?.endsWith(".rustylr") ? active.file : "grammar.rustylr";
    const original = text => text?.replace(/\r\n?/g, "\n") === source;
    const sample = original(active?.grammar) && (active?.sampleId || active?.id);
    const local = cached && original(cached.grammar);
    const status = $("copyStatus"), field = $("viewUrl"), include = $("includeSource");
    include.checked = false;
    async function refresh() {
      const ticket = ++generation;
      status.textContent = field.value = "";
      $("copyLink").disabled = true;
      const embedded = include.checked;
      $("linkScope").textContent = (embedded ? "The URL contains all source text." :
        sample ? "This link uses the bundled example." :
        local ? "This link needs the same local cache and revision." :
        "This link will ask for the matching " + file + ".") +
        " Links include any input and may appear in browser history.";
      try {
        const origin = embedded ? {source} : sample ? {sample} : local ?
          {document:document.body.dataset.revision} : {file, check:await links.checksum(source)};
        if (ticket !== generation) return;
        field.value = location.href.split("#")[0] + "#" + links.encode(target, origin);
        $("copyLink").disabled = false;
      } catch (error) { status.textContent = error.message; }
    }
    include.onchange = refresh;
    $("saveReplay").onclick = () => {
      try {
        const replay = links.header + links.encode(target) + "\n" + source;
        if (new Blob([replay]).size > 1024*1024) throw Error("The replay file exceeds 1 MiB.");
        downloadGrammar(replay, file.replace(/\.rustylr$/i, ".replay.rustylr"));
      } catch (error) { status.textContent = error.message; }
    };
    $("copyLink").onclick = async () => {
      try { await navigator.clipboard.writeText(field.value); status.textContent = "Copied"; }
      catch { field.select(); status.textContent = "Copy the selected link."; }
    };
    refresh();
    $("share").showModal();
  }

  async function start() {
    const snapshot = $("rustylr-document");
    if (snapshot) cached = JSON.parse(snapshot.textContent);
    for (const button of document.querySelectorAll(".shareView")) button.onclick = share;
    $("pickLinked").onclick = () => $("openGrammar").click();
    $("dismissLink").onclick = () => { pending = null; notice(); };
    await addSamples();
    window.addEventListener("hashchange", navigate);
    if (active || revision || selection) return;
    await navigate();
    if (!active && !revision && !pending) {
      if (location.hash === "#bindings") {
        examplePicker.value = "bindings/no-values";
        treeLevel.value = "grammar";
      } else if (location.hash === "#call") {
        examplePicker.value = "bindings/0";
      }
      await loadExample();
    }
  }
  return {start, drop};
})();
