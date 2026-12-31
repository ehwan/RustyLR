// Rule IDs follow the declaration order in the shared diagram response.
// All graph traversal is iterative so deep or cyclic files need no JS recursion.
const Dependencies = (() => {
  "use strict";

  // Kosaraju's two passes. Store a single member list per component, including
  // singleton components. Only a self-edge makes a singleton recursive.
  function components(out, incoming) {
    const seen = new Set(), order = [], group = [];
    for (const root of out.keys()) {
      if (seen.has(root)) continue;
      seen.add(root);
      const stack = [[root, out[root].values()]];
      while (stack.length) {
        const [id, children] = stack.at(-1);
        const next = children.next();
        if (next.done) {
          stack.pop();
          order.push(id);
        } else if (!seen.has(next.value)) {
          seen.add(next.value);
          stack.push([next.value, out[next.value].values()]);
        }
      }
    }
    for (const root of order.reverse()) {
      if (group[root]) continue;
      const members = [root];
      group[root] = members;
      for (const id of members) {
        for (const other of incoming[id]) {
          if (!group[other]) {
            group[other] = members;
            members.push(other);
          }
        }
      }
    }
    return group;
  }

  function relation(names, references, corners) {
    const out = names.map(() => new Set()), incoming = names.map(() => new Set());
    for (const [id, alternatives] of references.entries()) {
      for (const sites of alternatives) {
        for (const { target, left } of sites) {
          if (left === null || (corners && !left)) continue;
          out[id].add(target);
          incoming[target].add(id);
        }
      }
    }
    return { out, incoming, group: components(out, incoming) };
  }

  function graph(model) {
    const names = [...model.definitions.keys()];
    const { references } = model.dependencies;
    const calls = relation(names, references, false);
    const left = relation(names, references, true);
    const edges = [];
    for (const [from, targets] of calls.out.entries()) {
      for (const to of targets) {
        const corner = left.out[from].has(to);
        const recursive = calls.group[from] === calls.group[to];
        const leftRecursive = corner && left.group[from] === left.group[to];
        edges.push({ from, to, corner, recursive, leftRecursive });
      }
    }
    return { names, calls, left, edges };
  }

  // In cycle mode require at least one *other* rule, even if there is also
  // a self-loop. A predecessor tree suffices for one shortest witness.
  function path(out, start, end, cycle = false) {
    if (start === end && !cycle) return [start];
    const previous = new Map([[start, null]]), queue = [start];
    for (const id of queue) {
      for (const to of out[id]) {
        if (to === end && (!cycle || id !== start)) {
          const route = [end];
          for (let n = id; n !== null; n = previous.get(n)) route.push(n);
          return route.reverse();
        }
        if (!previous.has(to)) {
          previous.set(to, id);
          queue.push(to);
        }
      }
    }
    return [];
  }

  function view(graph, start, selected, mode) {
    const { names, calls, left } = graph;
    const route = path(calls.out, start, selected);
    const members = calls.group[selected];
    const cycle = members.length > 1 ? path(calls.out, selected, selected, true) : [];
    const leftCycle = left.group[selected].length > 1 ? path(left.out, selected, selected, true) : [];
    const folded = mode === "fold";
    const key = id => folded ? calls.group[id][0] : id;
    const nodes = new Set(), edges = [];
    const trail = new Map();
    for (let i = 1; i < route.length; i++) {
      const a = key(route[i - 1]), b = key(route[i]);
      if (a !== b) trail.set(a, b);
    }
    if (mode === "path") {
      for (const id of route) nodes.add(id);
      for (const id of members) nodes.add(id);
      if (start === selected || members.length === 1)
        for (const id of calls.out[selected]) nodes.add(id);
    } else if (mode === "near" || mode === "left") {
      nodes.add(selected);
    } else {
      for (const id of names.keys()) nodes.add(key(id));
    }
    const seen = new Set();
    for (const edge of graph.edges) {
      const from = key(edge.from), to = key(edge.to);
      if (mode === "path" && !(nodes.has(from) && nodes.has(to))) continue;
      if (mode === "near" && from !== selected && to !== selected) continue;
      if (mode === "left" && !edge.corner) continue;
      if (folded) {
        const pair = from + "," + to;
        if (from === to || seen.has(pair)) continue;
        seen.add(pair);
      }
      nodes.add(from);
      nodes.add(to);
      const type = edge.leftRecursive ? "left" : mode !== "left" && trail.get(from) === to ? "route"
        : mode !== "left" && edge.recursive ? "cycle" : "link";
      edges.push({ from, to, type });
    }
    return { nodes, edges, route, cycle, leftCycle, members, mode, start: key(start), selected: key(selected) };
  }

  // When two paths share a single entry and return, route them on opposite
  // sides of the common segment. Fall back to layers if any other edge joins.
  function returns(view, out) {
    if (view.mode !== "path" || view.nodes.size < 7) return;
    const next = id => out.get(id)?.size === 1 ? out.get(id).values().next().value : undefined;
    const join = next(view.start), fork = next(join);
    if (out.get(fork)?.size !== 2) return;
    const seen = new Set([view.start, join, fork]);
    const branches = [];
    for (let id of out.get(fork)) {
      const chain = [];
      while (id !== undefined && !seen.has(id)) {
        seen.add(id);
        chain.push(id);
        id = next(id);
      }
      if (id !== join) return;
      branches.push(chain);
    }
    const [top, bottom] = branches.sort((a, b) => a.length - b.length);
    if (seen.size !== view.nodes.size || top.length < 2 || bottom.length !== top.length + 1) return;
    const cells = new Map([[view.start, [0, 1]], [join, [1, 1]], [fork, [top.length, 1]]]);
    for (const [row, branch] of [[0, top], [2, bottom]]) {
      branch.reverse().forEach((id, i) => cells.set(id, [i + 1, row]));
    }
    return cells;
  }

  function layers(view, out) {
    const { nodes, selected, start } = view;
    const columns = [];
    if (view.mode === "near") {
      columns.push([], [selected], []);
      for (const id of nodes) {
        if (id !== selected) columns[out.get(selected).has(id) ? 2 : 0].push(id);
      }
    } else {
      const depth = new Map();
      // Add unreachable rules as separate roots, with their own layers.
      for (const root of [start, ...nodes]) {
        if (!nodes.has(root) || depth.has(root)) continue;
        depth.set(root, 0);
        const queue = [root];
        for (const id of queue) {
          const d = depth.get(id);
          (columns[d] ??= []).push(id);
          for (const child of out.get(id)) {
            if (depth.has(child)) continue;
            depth.set(child, d + 1);
            queue.push(child);
          }
        }
      }
    }
    const cells = new Map(), layers = columns.filter(c => c.length);
    // A long entry chain can otherwise shrink a small recursive component
    // to a single thin strip. Bend the chain above the remaining layers.
    let prefix = 0;
    if (view.mode === "path" && layers.length > 4) {
      while (prefix < 4 && layers[prefix].length === 1) prefix++;
    }
    if (prefix >= 3 && layers.length - prefix <= prefix) {
      const offset = Math.max(...layers.slice(prefix).map(c => c.length)) / 2 + 1;
      for (const [x, column] of layers.entries()) {
        if (x < prefix) cells.set(column[0], [x, 0]);
        else column.forEach((id, i) => cells.set(id, [2 * prefix - 1 - x, offset + i - (column.length - 1) / 2]));
      }
      return cells;
    }
    for (const [x, column] of layers.entries()) {
      column.forEach((id, i) => cells.set(id, [x, i - (column.length - 1) / 2]));
    }
    return cells;
  }

  // Rectangles occupy disjoint cells. Same-column and long edges use the
  // gutters so a return arrow never goes through an intervening label.
  function layout(view, width) {
    const out = new Map([...view.nodes].map(id => [id, new Set()]));
    for (const { from, to } of view.edges) if (from !== to) out.get(from).add(to);
    const split = returns(view, out);
    const cells = split ?? layers(view, out);
    const rows = [...cells.values()].map(p => p[1]);
    const first = Math.min(...rows), last = Math.max(...rows);
    const h = 44, gap = 78, pitch = split ? 128 : 95;
    const points = new Map();
    const columns = Math.max(...[...cells.values()].map(p => p[0])) + 1;
    const w = columns * (width + gap), height = (last - first) * pitch + 156;
    for (const [id, [col, row]] of cells) {
      points.set(id, { x: (col + .5) * (width + gap), y: 82 + (row - first) * pitch, col });
    }
    let lane = 0;
    function line({ from, to }) {
      const a = points.get(from), b = points.get(to);
      const dir = Math.sign(b.x - a.x), vertical = Math.sign(b.y - a.y);
      if (from === to) {
        return 'M' + (a.x - 20) + ' ' + (a.y - h/2) + 'c-30 -48 70 -48 40 0';
      }
      const x = a.x + dir * width/2, end = b.x - dir * width/2;
      if (split && !dir) return 'M' + x + ' ' + (a.y + vertical*h/2) + 'V' + (b.y - vertical*h/2);
      if (split && vertical) return 'M' + x + ' ' + a.y + 'H' + (b.x - 22)
        + 'q22 0 22 22V' + (b.y - h/2);
      if (Math.abs(a.col - b.col) === 1) {
        const bend = out.get(to).has(from) ? dir * 10 : 0;
        const mid = (x + end) / 2;
        return 'M' + x + ' ' + (a.y + bend) + 'C' + mid + ' ' + (a.y + bend) + ' '
          + mid + ' ' + (b.y + bend) + ' ' + end + ' ' + (b.y + bend);
      }
      if (!dir) {
        const side = a.x + vertical * width/2;
        const turn = side + vertical * 46;
        return 'M' + side + ' ' + a.y + 'C' + turn + ' ' + a.y + ' ' + turn + ' ' + b.y + ' ' + side + ' ' + b.y;
      }
      const y = dir > 0 && !vertical && a.y === 82 ? 10 + lane % 3 * 6 : height - 10 - lane % 5 * 7;
      const dx = (18 + lane++ % 4 * 5) * dir;
      return 'M' + x + ' ' + a.y + 'h' + dx + 'V' + y + 'H' + (end - dx) + 'V' + b.y + 'H' + end;
    }
    return { points, width: w, height, line };
  }

  return { graph, view, layout };
})();

if (typeof module !== "undefined") module.exports = Dependencies;
