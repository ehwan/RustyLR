"use strict";

// A link selects data, never a command, DOM selector or local path. Positions
// use one-based display numbers. Engine indices inside a conflict stay zero-based.
const PlaygroundLinks = (() => {
  const header = "// rustylr-playground #";
  const limit = 32768;
  const positive = n => Number.isSafeInteger(n) && n > 0;
  const level = name => ["balanced", "speed", "size"].includes(name);
  const text = value => typeof value === "string";
  const optional = value => value == null || text(value);
  const key = s => text(s) && /^[a-z0-9.-]+$/i.test(s);
  const branchRef = b => positive(b?.branch) && positive(b.end) && key(b.stepKey);

  function validate(t) {
    const table = level(t?.level) || t?.level === "none";
    const input = text(t?.input) && !t.input.includes("\r") && optional(t.start);
    switch (t?.op) {
      case "grammar": return t;
      case "analyze": if (table) return t; break;
      case "diagram":
        if (optional(t.rule) && (t.graph === undefined ||
            text(t.start) && text(t.rule) && ["path","near","all","fold","left"].includes(t.graph))) return t;
        break;
      case "lookahead": {
        const s = t.selection;
        if (table && Number.isSafeInteger(s?.state) && s.state >= 0 && text(s.terminal) &&
            Array.isArray(s.actions) && s.actions.length === 2 && s.actions.every(key)) return t;
        break;
      }
      case "optimization": if (level(t.level)) return t; break;
      case "state": if (table && (t.analysis === undefined || typeof t.analysis === "boolean") && Number.isSafeInteger(t.index) && t.index >= 0) return t; break;
      case "profile": {
        if (!text(t.start) || !Array.isArray(t.inputs) || t.inputs.length > 16 ||
            !t.inputs.every(text) || (t.generated !== undefined && typeof t.generated !== "boolean")) break;
        if (t.weights != null && (!Array.isArray(t.weights) || t.weights.length !== t.inputs.length ||
            !t.weights.every(n => Number.isSafeInteger(n) && n >= 0 && n <= 1000000) || !t.weights.some(Boolean))) break;
        if (t.preview !== undefined && (!text(t.preview) || !t.preview.length)) break;
        if (t.occurrence !== undefined && (!t.preview || !positive(t.occurrence))) break;
        if (t.previewSample !== undefined && (!t.preview || !Number.isSafeInteger(t.previewSample) ||
            t.previewSample < 0 || t.previewSample >= t.inputs.length)) break;
        const f = t.focus;
        if (f === undefined || (f && text(f.lookahead) && f.sample < t.inputs.length &&
          [f.sample, f.position, f.fork, f.state].every(n => Number.isSafeInteger(n) && n >= 0))) return t;
        break;
      }
      case "replay":
        if (input && level(t.level) && ["paths","incremental","batch","first"].includes(t.mode)
            && (t.frame === undefined || positive(t.frame))
            && (t.frameKey === undefined || (t.frame && key(t.frameKey)))) return t;
        break;
      case "parse": {
        if (t.follow !== undefined && (!t.step || !branchRef(t.follow))) break;
        if (t.pair !== undefined && (!t.step || !Array.isArray(t.pair) || t.pair.length !== 2 ||
            !t.pair.every(branchRef) || t.pair[0].branch === t.pair[1].branch)) break;
        if (t.level !== undefined && !table && t.level !== "grammar") break;
        if (t.context !== undefined && typeof t.context !== "boolean") break;
        if (t.recovery !== undefined && typeof t.recovery !== "boolean") break;
        if (!input || (t.stepKey !== undefined && (!key(t.stepKey) || !t.step)) ||
            (t.step !== undefined && !positive(t.step)) ||
            (t.result !== undefined && !positive(t.result)) || (t.result && t.step) ||
            (t.branch !== undefined && !positive(t.branch)) ||
            (t.ordinal !== undefined && !positive(t.ordinal)) ||
            (t.path !== undefined && (!Array.isArray(t.path) ||
              !t.path.every(p => Array.isArray(p) && p.length === 2 && p.every(positive))))) break;
        const c = t.conflict;
        if (!c || [c.actions, c.branches, c.choices].every(a => Array.isArray(a) && a.length === 2)
            && [c.fork,c.pos,c.analysis,...c.branches,...c.choices].every(n => Number.isSafeInteger(n) && n >= 0)
            && c.actions.every(n => n === null || Number.isSafeInteger(n) && n >= 0)) return t;
        break;
      }
    }
    throw Error("Invalid or unsupported Playground destination.");
  }

  function encode(target, origin = {}, inFile = false) {
    const p = new URLSearchParams({v:"1", ...origin, target:JSON.stringify(validate(target))});
    const fragment = p.toString();
    if (!inFile && fragment.length > limit) throw Error("This link exceeds 32 KiB. Save a replay file instead.");
    return fragment;
  }

  function decode(fragment, inFile = false) {
    if (fragment.length > (inFile ? 1024 * 1024 : limit))
      throw Error(inFile ? "The replay file exceeds 1 MiB." : "Playground link exceeds 32 KiB.");
    const p = new URLSearchParams(fragment);
    const fields = new Set(["v", "target", "input", "start", "step", "result", "view"]);
    if (!inFile) for (const key of ["sample", "file", "check", "source", "document"]) fields.add(key);
    for (const key of p.keys()) if (!fields.delete(key)) throw Error("Unknown or repeated link field.");
    if (p.get("v") !== "1") throw Error("Unsupported Playground link version.");
    if (!inFile && ["sample","source","document","file"].filter(k => p.has(k)).length !== 1)
      throw Error("Choose one grammar source.");
    if (p.has("file") && (!/^[^/\\\r\n]+\.rustylr$/i.test(p.get("file")) || p.get("file").length > 255 ||
        !/^[0-9a-f]{64}$/.test(p.get("check")))) throw Error("Invalid file reference.");
    if (p.has("check") && !p.has("file")) throw Error("Unexpected file check.");
    // The recovery experiment used flat fields in a .rustylr comment.
    const t = p.has("target") ? JSON.parse(p.get("target")) : {
      op:"parse", input:p.get("input") ?? "", start:p.get("start"),
      step:p.has("step") ? Number(p.get("step")) : undefined,
      result:p.has("result") ? Number(p.get("result")) : undefined, context:p.get("view") === "context"
    };
    if (p.has("target") && ["step","result","view","input","start"].some(key => p.has(key)))
      throw Error("Choose only one destination.");
    return { params:p, target:validate(t) };
  }

  function replayFile(target, source) {
    const file = header + encode(target, {}, true) + "\n" + source;
    if (new Blob([file]).size > 1024*1024) throw Error("The replay file exceeds 1 MiB.");
    return file;
  }

  function readReplay(source) {
    if (!source.startsWith(header)) return null;
    const newline = source.indexOf("\n");
    if (newline < 0) throw Error("This replay has no grammar.");
    const {target} = decode(source.slice(header.length, newline).trimEnd(), true);
    return {source:source.slice(newline + 1), target};
  }

  async function checksum(source) {
    const bytes = new TextEncoder().encode(source.replace(/^\uFEFF/, "").replace(/\r\n?/g, "\n"));
    const hash = await crypto.subtle.digest("SHA-256", bytes);
    return Array.from(new Uint8Array(hash), b => b.toString(16).padStart(2,"0")).join("");
  }

  // Two successful branches can have identical trees, tokens and ranges.
  // Keep the order of results and the complete choice history independently.
  function accepted(trace) {
    return trace.results ?? trace.branches.flatMap((b,i) => b.accepted ? [i] : []);
  }

  // Match the CLI's numeric position key as well as the result ordinal.
  // Two different reductions can have the same visible tree and branch.
  function stepKey(trace, step) {
    const fields = [step.type, step.pos, step.state, step.branch];
    if (step.type === "reduce")
      fields.push("r" + (Number.isInteger(step.rule) ? step.rule : trace.rules.indexOf(step.rule)));
    for (const p of trace.branches[step.branch].path) fields.push(p.fork + "-" + p.choice);
    return fields.join(".");
  }

  function position(trace, index, following) {
    const step = trace.steps[index];
    const path = trace.branches[step.branch].path.map(p => [p.fork + 1, p.choice + 1]);
    const position = {step:index+1, branch:step.branch+1, path, event:step.type, pos:step.pos,
      stepKey:stepKey(trace,step)};
    // A step in a shared prefix has its own DFS branch. The path followed
    // by token jumps and each pinned endpoint are independent selections.
    const ref = n => {
      const {end} = trace.branches[n];
      return {branch:n+1, end:end+1, stepKey:stepKey(trace,trace.steps[end])};
    };
    if (following != null && following !== step.branch) position.follow = ref(following);
    if (trace.pair) position.pair = trace.pair.map(ref);
    const ordinal = accepted(trace).indexOf(step.branch);
    if (ordinal >= 0 && trace.branches[step.branch].end === index) position.ordinal = ordinal + 1;
    return position;
  }

  function resolve(trace, target) {
    let index = target.step - 1;
    if (target.result) {
      const results = accepted(trace);
      index = trace.branches[results[target.result - 1]]?.end;
    }
    if (!trace.steps[index]) throw Error("The requested position is unavailable in this Playground.");
    const here = position(trace, index);
    if (target.stepKey !== undefined && target.stepKey !== here.stepKey)
      throw Error("The recorded step no longer matches this trace.");
    for (const ref of [...(target.pair ?? []), target.follow]) {
      if (!ref) continue;
      const end = trace.branches[ref.branch-1]?.end;
      if (end !== ref.end-1 || stepKey(trace, trace.steps[end]) !== ref.stepKey)
        throw Error("The selected branch no longer matches this trace.");
    }
    for (const key of ["branch", "path", "event", "pos", "ordinal"]) {
      if (target[key] !== undefined && JSON.stringify(here[key]) !== JSON.stringify(target[key]))
        throw Error("The recorded branch no longer matches this trace.");
    }
    return index;
  }

  // Check both columns, including whether an aligned step was held. Frame
  // numbers alone can land on another operation after a change to alignment.
  function frameKey(data, at) {
    return [data.before,data.after].map((track, side) => {
      const i = data.frames[at][side], s = track.steps[i];
      return [i, s.kind, s.pos, s.state, s.branch, s.checkpoints,
        (s.rule ?? -1)+1, (s.fold ?? -1)+1, (s.blocked_at ?? -1)+1,
        Number(at > 0 && data.frames[at-1][side] === i)].join(".");
    }).join("-");
  }

  function resolveFrame(data, target) {
    const at = target.frame-1;
    if (!data.frames[at] || (target.frameKey !== undefined && target.frameKey !== frameKey(data, at)))
      throw Error("The selected frame is unavailable or has changed. Showing the full replay.");
    return at;
  }

  function findPair(reports, selection) {
    const found = [];
    for (const report of reports) for (const pair of report.lookahead ?? []) {
      const s = pair.selection;
      if (selection.state === s.state && selection.terminal === s.terminal &&
          selection.actions.every((id, i) => id === s.actions[i])) found.push({report, pair});
    }
    if (found.length !== 1) throw Error("The linked pair could not be matched. Review the current diagnostics.");
    return found[0];
  }

  function local(document, revision, fragment) {
    const match = /^v1\/([a-f0-9]{32})\/([1-9][0-9]*)(?:\/(.+))?$/.exec(fragment);
    if (!match || document.schema !== 1 || match[1] !== revision || !document.targets[+match[2]-1])
      throw Error("Outdated link. The latest grammar is open. Run the CLI again for a new link.");
    const t = validate(document.targets[+match[2]-1]);
    // Native syntax walks omit error recovery. Reopening the same position
    // with browser recovery could insert steps before a rejected branch.
    if (!match[3]) return t.op === "parse" ? {...t, recovery:false} : t;
    // Only the fixed operation and numeric position may vary. Keep the
    // original input and start in the document for the entire CLI session.
    const step = /^(step|context)\/([1-9]\d*)\/([\w.-]+)$/.exec(match[3]);
    if (step && t.op === "parse" && !t.conflict)
      return validate({...t, recovery:false, step:+step[2], context:step[1] === "context", stepKey:step[3]});
    const frame = /^replay\/([a-z]+)\/([a-z]+)\/([1-9]\d*)\/([\w.-]+)$/.exec(match[3]);
    if (frame && ((t.op === "parse" && !t.conflict) ||
        (t.op === "replay" && t.level === frame[1] && t.mode === frame[2])))
      return validate({op:"replay", start:t.start, input:t.input,
        level:frame[1], mode:frame[2], frame:+frame[3], frameKey:frame[4]});
    throw Error("Invalid session position.");
  }

  return {header, validate, encode, decode, replayFile, readReplay, checksum, position, resolve,
    frameKey, resolveFrame, findPair, local};
})();
if (typeof module !== "undefined") module.exports = PlaygroundLinks;
