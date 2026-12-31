// A classic script keeps file:// working without a server, fetch or a CDN.
// Each request gets fresh WASM memory, even after a trap or resource limit.
(() => {
  "use strict";

  async function execute(module, request) {
    const instance = await WebAssembly.instantiate(module, {});
    const { memory, input, execute, output } = instance.exports;
    const bytes = new TextEncoder().encode(JSON.stringify(request));
    const pointer = input(bytes.byteLength);
    new Uint8Array(memory.buffer, pointer, bytes.length).set(bytes);
    let length;
    try {
      length = execute();
    } catch (error) {
      if (!(error instanceof WebAssembly.RuntimeError)) throw error;
      throw Error("WebAssembly stopped during analysis. Try a smaller grammar or input.");
    }
    const result = JSON.parse(new TextDecoder().decode(new Uint8Array(memory.buffer, output(), length)));
    if (result.error) throw Error(result.error);
    return result;
  }

  let compiled;
  async function compile() {
    if (!globalThis.RustyLRWasm)
      throw Error("Missing browser engine. In a local checkout run python3 playground/build_wasm.py and reload.");
    const packed = Uint8Array.from(atob(globalThis.RustyLRWasm), c => c.charCodeAt(0));
    const stream = new Blob([packed]).stream().pipeThrough(new DecompressionStream("gzip"));
    return WebAssembly.compile(await new Response(stream).arrayBuffer());
  }

  // Only the fixed adapter is worker source. User input is a structured
  // message, never inserted into JavaScript or compiled as Rust.
  async function raw(request) {
    const module = await (compiled ??= compile());
    if (typeof Worker === "undefined") return execute(module, request);
    const source = execute.toString() + '\nonmessage = async ({data}) => {\n' +
      '  try { postMessage({result: await execute(data.module, data.request)}); }\n' +
      '  catch (e) { postMessage({error: e.message}); }\n' +
      '};';
    const url = URL.createObjectURL(new Blob([source], {type: "text/javascript"}));
    let worker, timer;
    try {
      worker = new Worker(url);
      return await new Promise((resolve, reject) => {
        timer = setTimeout(() => reject(Error("Analysis timed out. Try a smaller grammar.")), 15000);
        worker.onerror = () => reject(Error("Unable to run the Playground worker."));
        worker.onmessage = ({data}) => data.error ? reject(Error(data.error)) : resolve(data.result);
        worker.postMessage({module, request});
      });
    } finally {
      clearTimeout(timer);
      worker?.terminate();
      URL.revokeObjectURL(url);
    }
  }

  async function traceFor(op, source, input, start) {
    const trace = await raw({op, source, input, start});
    // Resolve arena indices once. Rewinding to a fork restores the same
    // forest and choice objects the UI used when it first saw the fork.
    const node = id => trace.nodes[id];
    for (const item of trace.nodes) {
      if (item.children) item.children = item.children.map(node);
    }
    for (const step of trace.steps) {
      const topId = step.stack.at(-1);
      if (step.type === "restore") {
        const saved = trace.steps[step.fork];
        step.stack = saved.stack;
        step.action = saved.actions[step.choice];
      } else {
        step.stack = step.stack.map(node);
      }
      if (step.discarded) step.discarded = step.discarded.map(node);
      if (step.phase === "insert" || step.phase === "absorb") {
        const item = step.stack.at(-1);
        // A synthetic symbol has a location only. A new arena entry on
        // absorption keeps all earlier snapshots and bindings unchanged.
        item.binding = Object.freeze({name: "@error", unit: "token",
          nodeId: topId, from: item.from, to: item.to});
      }
      if (step.type === "reduce") step.rule = trace.rules[step.rule];
    }
    return trace;
  }

  async function diagram(source) {
    const data = await raw({op: "diagram", source});
    data.definitions = new Map(data.definitions);
    data.sources = new Map(data.sources);
    return data;
  }

  const state = (source, index, level = "none") => raw({op: "state", source, index, level});
  const optimization = (source, level = "balanced") => raw({op: "optimization", source, level});
  const analyze = source => raw({op: "analyze", source});
  const samples = () => raw({op: "samples"});
  const replay = (source, input, level = "balanced", start, mode = "paths") =>
    raw({op: "replay", source, input, level, start, mode});
  const certificate = (source, document, level) =>
    raw({op: "certificate", source, document, level});
  const parse = (source, input, start) => traceFor("parse", source, input, start);
  const recover = (source, input, start) => traceFor("recovery", source, input, start);
  globalThis.RustyLR = {recover, certificate, raw, parse, diagram, state, analyze, optimization, samples, replay};
  if (typeof module !== "undefined") module.exports = globalThis.RustyLR;
})();
