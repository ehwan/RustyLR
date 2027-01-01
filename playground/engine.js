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
  async function raw(request, signal) {
    const module = await (compiled ??= compile());
    signal?.throwIfAborted();
    if (typeof Worker === "undefined") return execute(module, request);
    const source = execute.toString() + '\nonmessage = async ({data}) => {\n' +
      '  try { postMessage({result: await execute(data.module, data.request)}); }\n' +
      '  catch (e) { postMessage({error: e.message}); }\n' +
      '};';
    const url = URL.createObjectURL(new Blob([source], {type: "text/javascript"}));
    let worker, timer, cancel;
    try {
      worker = new Worker(url);
      return await new Promise((resolve, reject) => {
        cancel = () => reject(signal.reason);
        signal?.addEventListener("abort", cancel);
        timer = setTimeout(() => reject(Error("Analysis timed out. Try a smaller grammar.")), 15000);
        worker.onerror = () => reject(Error("Unable to run the Playground worker."));
        worker.onmessage = ({data}) => data.error ? reject(Error(data.error)) : resolve(data.result);
        worker.postMessage({module, request});
      });
    } finally {
      if (cancel) signal?.removeEventListener("abort", cancel);
      clearTimeout(timer);
      worker?.terminate();
      URL.revokeObjectURL(url);
    }
  }

  async function traceFor(source, input, start, level, recovery, signal) {
    const trace = await raw({op: "bindings", source, input, start, level, recovery}, signal);
    // Resolve arena indices once. Rewinding to a fork restores the same
    // forest and choice objects the UI used when it first saw the fork.
    const node = id => trace.nodes[id];
    // Resolve inlined uses at the parent, never on a shared child. Two
    // restored branches can bind the same prefix through different aliases.
    function decorate(item, meta, owner = item) {
      if (meta?.alternatives) {
        const matches = meta.alternatives.filter(alt => alt.guards.every(([i, positions]) => {
          const child = item.children[i];
          return child && !child.children && positions.includes(child.from);
        }));
        meta = item.source = matches.length === 1 ? matches[0].origin : {};
      }
      if (!meta?.inline) return;
      item.children = item.children.map((child, i) => {
        for (const [label, source] of (meta.inline[i] ?? []).slice().reverse()) {
          child = { label, source, from: child.from, to: child.to, depth: child.depth + 1,
            step: owner.step, inline: true, children: [child] };
          decorate(child, source, owner);
        }
        return child;
      });
    }
    for (const [i, item] of trace.nodes.entries()) {
      if (item.children) {
        item.children = item.children.map(node);
        const step = trace.steps[item.step];
        decorate(item, trace.origins[step.rule ?? step.fold]);
      }
      // Forced unary wrappers have no event or state of their own. Keep
      // the real step and stack symbol, plus the exact rule for selection.
      for (const id of trace.bypasses?.[i] ?? []) {
        const child = node(i);
        trace.nodes[i] = {
          label: trace.rules[id].lhs, state: item.state, from: item.from, to: item.to,
          step: item.step, depth: child.depth + 1, children: [child], bypass: id, stackLabel: item.label,
        };
        decorate(node(i), trace.origins[id]);
      }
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

  async function diagram(source, signal) {
    const data = await raw({op: "diagram", source}, signal);
    data.definitions = new Map(data.definitions);
    data.sources = new Map(data.sources);
    return data;
  }

  const state = (source, index, level = "none", analysis = false) => raw({op: "state", source, index, level, analysis});
  const stateView = (source, index, level = "none", analysis = false) =>
    raw({op:"stateview", source, index, level, analysis});
  const optimization = (source, level = "balanced") => raw({op: "optimization", source, level});
  const analyze = (source, level, interactive = false) => raw({op: "analyze", source, level, interactive});
  const samples = () => raw({op: "samples"});
  const replay = (source, input, level = "balanced", start, mode = "paths") =>
    raw({op: "replay", source, input, level, start, mode});
  const profile = (source, inputs, start, weights, edit = {}, signal) =>
    raw({op: "profile", source, inputs, start, weights, preview:edit.preview, occurrence:edit.occurrence}, signal);
  const certificate = (source, document, level) =>
    raw({op: "certificate", source, document, level});
  const parse = (source, input, start, level = "none", signal) => traceFor(source, input, start, level, false, signal);
  const recover = (source, input, start, level = "none") => traceFor(source, input, start, level, true);
  const outline = source => raw({op:"outline", source});
  globalThis.RustyLR = {recover, certificate, profile, raw, parse, diagram, outline, state, stateView, analyze, optimization, samples, replay};
  if (typeof module !== "undefined") module.exports = globalThis.RustyLR;
})();
