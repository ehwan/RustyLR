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
      case "optimization": if (level(t.level)) return t; break;
      case "state": if (table && (t.analysis === undefined || typeof t.analysis === "boolean") && Number.isSafeInteger(t.index) && t.index >= 0) return t; break;
      case "replay":
        if (input && level(t.level) && ["paths","incremental","batch","first"].includes(t.mode)
            && (t.frame === undefined || positive(t.frame))) return t;
        break;
      case "parse": {
        if (t.level !== undefined && !table && t.level !== "grammar") break;
        if (t.context !== undefined && typeof t.context !== "boolean") break;
        if (!input || (t.step !== undefined && !positive(t.step)) ||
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

  function encode(target, origin = {}) {
    const p = new URLSearchParams({v:"1", ...origin, target:JSON.stringify(validate(target))});
    const fragment = p.toString();
    if (fragment.length > limit) throw Error("This link exceeds 32 KiB. Save a replay file instead.");
    return fragment;
  }

  function decode(fragment, inFile = false) {
    if (fragment.length > limit) throw Error("Playground link exceeds 32 KiB.");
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

  function position(trace, index) {
    const step = trace.steps[index];
    const path = trace.branches[step.branch].path.map(p => [p.fork + 1, p.choice + 1]);
    const position = {step:index+1, branch:step.branch+1, path, event:step.type, pos:step.pos};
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
    for (const key of ["branch", "path", "event", "pos", "ordinal"]) {
      if (target[key] !== undefined && JSON.stringify(here[key]) !== JSON.stringify(target[key]))
        throw Error("The recorded branch no longer matches this trace.");
    }
    return index;
  }

  function local(document, revision, fragment) {
    const match = /^v1\/([a-f0-9]{32})\/([1-9][0-9]*)$/.exec(fragment);
    if (!match || document.schema !== 1 || match[1] !== revision || !document.targets[+match[2]-1])
      throw Error("Outdated link. The latest grammar is open. Run the CLI again for a new link.");
    return validate(document.targets[+match[2]-1]);
  }

  return {header, validate, encode, decode, readReplay, checksum, position, resolve, local};
})();
if (typeof module !== "undefined") module.exports = PlaygroundLinks;
