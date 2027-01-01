"use strict";

// Present a Bash command. The viewer never runs it. All positional values
// follow --, and only numeric positions enter the debugger's input stream.
const PlaygroundCommands = (() => {
  function quote(text) {
    if (text.includes("\0")) throw Error("A command argument cannot contain NUL. Save the replay file to keep this input.");
    const bytes = new TextEncoder().encode(text);
    if (bytes.length > 65536) throw Error("This argument is too long to copy safely. Save the replay file instead.");
    if (/^[\x20-\x7e]*$/.test(text) && !text.includes("'")) return "'" + text + "'";
    // Bash ANSI-C quoting preserves trailing newlines. Spell controls,
    // bidirectional marks and non-ASCII bytes explicitly for safe pasting.
    let result = "$'";
    for (const b of bytes) {
      if (b === 10) result += "\\n";
      else if (b === 9) result += "\\t";
      else if (b === 39 || b === 92) result += "\\" + String.fromCharCode(b);
      else if (b < 32 || b > 126 || b === 33) result += "\\x" + b.toString(16).padStart(2,"0");
      else result += String.fromCharCode(b);
    }
    return result + "'";
  }

  function filename(entry) {
    const name = entry?.file || entry?.path?.split("/").at(-1);
    return name && /^[^\x00-\x1f\x7f/\\:*?"<>|\u202a-\u202e\u2066-\u2069]+\.rustylr$/i.test(name) &&
      new TextEncoder().encode(name).length <= 220 ? name : "grammar.rustylr";
  }

  function describe(t, trace) {
    const level = trace?.level ?? (t.level === "grammar" ? "Auto" : t.level ?? "none");
    switch (t.op) {
      case "parse": return (t.context ? "Context" : "Parse tree") +
        (t.step ? " · Branch " + (t.follow?.branch ?? t.branch) + " · Step " + t.step : " · Input only") +
        " · Table " + level + (t.pair ? " · Comparing " + t.pair.map(b => b.branch).join(" and ") : "");
      case "replay": return "Input replay · " + t.level + " · " + t.mode + " · Frame " + t.frame;
      case "diagram": return (t.graph ? "Dependency graph" : "Railroad") + (t.rule ? " · " + t.rule : "");
      case "state": return (t.analysis ? "Analysis state " : "LR state ") + t.index + " · " + t.level;
      case "lookahead": return "Compare lookahead · Analysis state " + t.selection.state + " · " + t.level;
      case "profile": return (t.preview ? "Grammar preview · " + t.preview : "Backtracking profile") + " · Start " + t.start;
      case "optimization": return "LR tables · none vs " + t.level;
      case "analyze": return "Grammar analysis · " + t.level;
      default: return "Grammar";
    }
  }

  async function prepare(snapshot, engine, links, diff) {
    const {source, file, sample, trace} = snapshot;
    const t = links.validate(snapshot.target);
    const options = [], instructions = [], notes = [];
    const compiler = t.op === "lookahead" || (t.op === "state" && t.analysis) ||
      (t.op === "analyze" && t.level !== "none");
    const useSample = sample && !compiler;
    const parse = t.op === "parse", replay = t.op === "replay";
    let data = false;
    const jump = n => instructions.push("goto " + n);
    if (compiler) {
      options.push("--analyze", "--optimize", t.level);
      const state = t.op === "lookahead" ? t.selection.state : t.op === "state" ? t.index : undefined;
      if (state !== undefined) options.push("--analysis-state", String(state));
      if (t.op === "lookahead") notes.push("The CLI shows the full diagnostic and analysis state for this pair.");
    } else if (t.op === "profile") {
      options.push("--profile", "--start=" + quote(t.start));
      if (t.preview) options.push("--preview=" + quote(t.preview));
      if (t.occurrence) options.push("--occurrence", String(t.occurrence));
      if (!t.inputs.length) options.push("--find-examples");
      else {
        for (const input of t.inputs.slice(1)) options.push("--case=" + quote(input));
        if (t.weights) options.push("--weights", t.weights.join(","));
      }
      notes.push(t.inputs.length ? "Replays the displayed inputs. Visit selections and local preferences stay in the Playground."
        : "Searches for examples from the grammar.");
    } else if (parse || replay) {
      if (t.start) options.push("--start=" + quote(t.start));
      if (replay) {
        options.push("--replay", t.level, "--mode", t.mode);
        if (t.frame) jump(t.frame);
      } else if (!trace || !t.step) {
        data = true;
        notes.push("Run the current input to choose a step. This command requests the unoptimized syntax trace.");
      } else if (trace.level) {
        options.push("--replay", trace.level, "--mode", "paths");
        // Align against the selected optimized track. Its step numbers
        // have no correspondence to step numbers in the plain trace.
        const walk = await engine.replay(source, t.input, trace.level, t.start, "paths");
        const i = walk.frames.findIndex(pair => pair[1] === t.step - 1);
        if (i >= 0 && diff.sameWalk(trace, t.start, walk.after, t.step - 1)) {
          jump(i + 1);
          notes.push("Step " + t.step + " is on the " + trace.level + " track at frame " + (i+1) + ".");
        } else {
          data = true;
          notes.push("No matching step found. This command requests the entire paired replay.");
        }
        if (t.context) notes.push("The paired replay omits the Context panel.");
      } else {
        const syntax = await engine.parse(source, t.input, t.start, "none");
        try {
          links.resolve(syntax, t);
          if (!trace.steps.slice(0, t.step).every((step,i) => {
            const other = syntax.steps[i];
            return step.type === other.type && step.state === other.state && step.branch === other.branch &&
              step.pos === other.pos && step.rule?.id === other.rule?.id;
          })) throw Error("Different syntax walk");
          jump(t.step);
          if (t.context) instructions.push("context");
        } catch {
          data = true;
          notes.push("This step has no matching CLI position. The command prints the full trace without recovery.");
        }
      }
      if (t.pair || t.follow) notes.push("Pinned and followed branches stay in the Playground.");
      if (!data) notes.push("Recovery and Rust actions are off.");
    } else if (t.op === "diagram") {
      options.push("--diagram");
      if (t.rule) options.push("--rule=" + quote(t.rule));
      if (t.graph) notes.push("The CLI shows the selected rule as text. The graph stays in the Playground.");
    } else if (t.op === "state") {
      options.push("--state", String(t.index));
      if (t.level !== "none") options.push("--optimization", t.level);
    } else if (t.op === "optimization") options.push("--optimization", t.level);
    else {
      options.push("--analyze");
      if (t.op === "grammar") notes.push("This command checks the grammar without running an input.");
    }
    const args = ["rustylr"];
    if (!compiler) args.push("playground");
    args.push("--playground-links", "never", ...options);
    if (useSample) args.push("--sample");
    const inputs = ["--", quote(useSample ? sample : "./" + file)];
    if (parse || replay) inputs.push(quote(t.input));
    if (t.op === "profile" && t.inputs.length) inputs.push(quote(t.inputs[0]));
    const json = !compiler && t.op !== "diagram" ? [...args, "--json", ...inputs].join(" ") : null;
    const prefix = instructions.length ?
      "printf '%s\\n' " + [...instructions, "quit"].map(quote).join(" ") + " | " : "";
    const command = data ? json : prefix + [...args, ...inputs].join(" ");
    return {command, json:data ? null : json, notes:notes.join(" "), file:useSample ? null : file};
  }

  return {prepare, quote, describe, filename};
})();
if (typeof module !== "undefined") module.exports = PlaygroundCommands;
