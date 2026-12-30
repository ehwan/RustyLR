// A bounded, action-free subset of RustyLR, independent of the Rust runtime.
// Classic scripts work under file:// as well as on a static server.
const Playground = (() => {
  "use strict";

  const arithmetic = ["", "%left", "%right"].map(directive => {
    const declaration = directive && directive + " '+' '*';";
    const grammar = "%%\n%tokentype char;\n%start Expr;\n" + (declaration && declaration + "\n")
      + "\nExpr\n  : Expr '+' Expr\n  | Expr '*' Expr\n  | ['0'-'9']\n  ;";
    return { directive, declaration, grammar };
  });
  const examples = [
    {
      name: "Ambiguous arithmetic",
      input: "2+3*4",
      grammar: arithmetic[0].grammar,
    },
    {
      name: "Backtracking",
      input: "aby",
      grammar: "%%\n%tokentype char;\n%start Word;\n\nWord\n  : A 'b' 'x'\n  | B 'b' 'y'\n  ;\nA : 'a';\nB : 'a';",
    },
    {
      name: "Operator precedence",
      input: "2+3*4",
      grammar: "%%\n%tokentype char;\n%start Sum;\n\nSum : Sum '+' Term | Term;\nTerm : Term '*' Num | Num;\nNum : ['0'-'9'];",
    },
    {
      name: "Balanced parentheses",
      input: "(())()",
      grammar: "%%\n%tokentype char;\n%start List;\n\nList\n  : '(' List ')' List\n  | // empty\n  ;",
    },
    {
      name: "Three readings",
      input: "x",
      grammar: "%%\n%tokentype char;\n%start Name;\n\nName : Var | Type | Func;\nVar  : 'x';\nType : 'x';\nFunc : 'x';",
    },
  ];
  const eof = "$";
  const terminal = char => "'" + char + "'";
  const escapes = { n: "\n", t: "\t", r: "\r", "\\": "\\", "'": "'" };

  function grammarRules(source, definitions) {
    if (source.length > 4096) throw Error("Keep the grammar within 4096 characters.");
    const lexer = /\s+|\/\/[^\n]*|%%|%?[A-Za-z_]\w*|'(?:\\[nrt'\\]|[^'\\\n\r])'|[:;|[\]\-]/uy;
    let index = 0;
    function fail(message) {
      throw Error("Line " + source.slice(0, index).split("\n").length + " · " + message);
    }
    function read() {
      while (index < source.length) {
        lexer.lastIndex = index;
        const token = lexer.exec(source)?.[0];
        if (!token) fail("Unsupported syntax. Use quoted characters and leave out Rust actions.");
        if (!/^(\s|\/\/)/.test(token)) return token;
        index += token.length;
      }
      return "";
    }
    let token = read();
    function take(expected) {
      if (expected !== undefined && token !== expected) fail("Expected “" + expected + "”.");
      const value = token;
      index += value.length;
      token = read();
      return value;
    }
    function name() {
      if (!/^[A-Za-z_]/.test(token) || token === "error") fail("Expected a nonterminal name.");
      return take();
    }
    function character() {
      if (!token.startsWith("'")) fail("Expected a quoted character.");
      const value = take().slice(1, -1);
      return value[0] === "\\" ? escapes[value[1]] : value;
    }

    if (token === "%%") take();
    const precedence = new Map();
    let start, typed = false, level = 0;
    while (token.startsWith("%")) {
      if (token === "%start" && !start) {
        take();
        start = name();
      } else if (token === "%tokentype" && !typed) {
        take();
        take("char");
        typed = true;
      } else if (token === "%left" || token === "%right") {
        const associativity = take();
        level++;
        do {
          const symbol = terminal(character());
          if (precedence.has(symbol)) fail("Duplicate precedence for " + symbol + ".");
          precedence.set(symbol, { level, associativity });
        } while (token !== ";");
      } else fail("Use one %start, optional %tokentype char, and %left or %right with quoted characters.");
      take(";");
    }
    if (!start) fail("Add %start followed by the start symbol and a semicolon.");

    const rules = [{ lhs: "@", rhs: [start] }];
    const names = new Set();
    while (token) {
      if (names.has(token)) fail("Duplicate definition of “" + token + "”. Combine alternatives with |.");
      const lhs = name();
      names.add(lhs);
      definitions?.set(lhs, []);
      take(":");
      for (;;) {
        // Collect the written alternatives only for the diagram. Ranges
        // expand into several LR productions but occupy one position here.
        const alternative = definitions && [];
        let variants = [[]];
        while (token && token !== "|" && token !== ";") {
          if (variants[0].length >= 24) fail("Use at most 24 symbols per alternative.");
          if (token === "[") {
            take();
            const lower = token;
            const lo = character().codePointAt(0);
            take("-");
            alternative?.push("[" + lower + "-" + token + "]");
            const hi = character().codePointAt(0);
            take("]");
            if (hi < lo || hi - lo >= 64 || variants.length * (hi - lo + 1) > 128)
              fail("Use a short ascending range (up to 64 characters and 128 expanded rules).");
            // RustyLR can introduce a nonterminal for a range. Expanding it
            // here must not give the enclosing production a different level.
            const range = Array.from({ length: hi - lo + 1 },
              (_, offset) => terminal(String.fromCodePoint(lo + offset)));
            if (range.some(s => precedence.has(s)))
              fail("Precedence on range members is unsupported. Use explicit literals.");
            variants = variants.flatMap(rhs => range.map(s => rhs.concat(s)));
          } else {
            alternative?.push(token);
            const symbol = token.startsWith("'") ? terminal(character()) : name();
            for (const rhs of variants) rhs.push(symbol);
          }
        }
        if (rules.length + variants.length > 129) fail("Use at most 128 expanded rules.");
        definitions?.get(lhs).push(alternative);
        for (const rhs of variants) rules.push({ lhs, rhs });
        if (token !== "|") break;
        take();
      }
      take(";");
    }
    return { rules, precedence };
  }

  function buildTable(rules, precedence) {
    const productions = new Map();
    const first = new Map();
    rules.forEach(({ lhs }, index) => {
      if (!productions.has(lhs)) productions.set(lhs, []);
      productions.get(lhs).push(index);
      first.set(lhs, new Set());
    });
    for (const { rhs } of rules) {
      for (const symbol of rhs) {
        if (symbol.startsWith("'")) first.set(symbol, new Set([symbol]));
        else if (!productions.has(symbol)) throw Error("Undefined nonterminal “" + symbol + "”.");
      }
    }

    const nullable = new Set();
    const productive = new Set([...first.keys()].filter(s => !productions.has(s)));
    // Limit work as well as table size. Even a small grammar can have a very
    // large canonical collection, or a dense closure in a single state.
    let budget = 500000;
    function charge() {
      if (--budget < 0) throw Error("LR(1) construction limit reached. Simplify the grammar.");
    }
    function starts(rhs, offset, fallback) {
      const result = new Set();
      for (let i = offset; i < rhs.length; i++) {
        for (const char of first.get(rhs[i])) {
          charge();
          result.add(char);
        }
        if (!nullable.has(rhs[i])) return result;
      }
      if (fallback !== undefined) result.add(fallback);
      return result;
    }
    let changed;
    do {
      changed = false;
      for (const { lhs, rhs } of rules) {
        const set = first.get(lhs);
        const before = set.size + nullable.size + productive.size;
        if (rhs.every(s => nullable.has(s))) nullable.add(lhs);
        if (rhs.every(s => productive.has(s))) productive.add(lhs);
        for (const char of starts(rhs, 0)) set.add(char);
        if (before !== set.size + nullable.size + productive.size) changed = true;
      }
    } while (changed);
    if (!productive.has("@")) throw Error("The start symbol cannot derive a finite input.");

    // A =>* A without consuming input can produce infinitely many trees.
    // Reject even unreachable cycles in this teaching subset.
    const visiting = new Set(), checked = new Set();
    function check(symbol) {
      if (visiting.has(symbol)) throw Error("Non-consuming cycle through “" + symbol + "”.");
      if (checked.has(symbol)) return;
      visiting.add(symbol);
      for (const id of productions.get(symbol)) {
        const { rhs } = rules[id];
        rhs.forEach((next, i) => {
          if (productions.has(next) && rhs.every((s, j) => i === j || nullable.has(s))) check(next);
        });
      }
      visiting.delete(symbol);
      checked.add(symbol);
    }
    for (const symbol of productions.keys()) check(symbol);

    // Each LR(1) item is [production index, dot position, lookahead].
    const ids = new Map(), states = [];
    function intern(kernel) {
      const items = new Map();
      function add(id, dot, look) {
        charge();
        items.set(id + "/" + dot + "/" + look, [id, dot, look]);
      }
      for (const item of kernel) add(...item);
      // Map iterators visit entries appended during closure.
      for (const [id, dot, look] of items.values()) {
        const { rhs } = rules[id];
        const next = productions.get(rhs[dot]);
        if (!next) continue;
        for (const char of starts(rhs, dot + 1, look)) {
          for (const prod of next) add(prod, 0, char);
        }
      }
      const key = JSON.stringify([...items.keys()].sort());
      if (!ids.has(key)) {
        if (states.length >= 256) throw Error("More than 256 LR(1) states. Simplify the grammar.");
        ids.set(key, states.length);
        states.push({ items, moves: new Map(), actions: new Map() });
      }
      return ids.get(key);
    }
    // The rightmost terminal with a declared level sets the production's level.
    const levels = rules.map(({ rhs }) => precedence.get(rhs.findLast(s => precedence.has(s)))?.level);
    function resolve(reductions, shift) {
      // As in RustyLR, discard the shift only if every reduction beats it.
      // A reduction without a level stays in the cell alongside the shift.
      let keepShift = false;
      const kept = [];
      for (const action of reductions) {
        const level = levels[action.id];
        if (level === undefined) {
          kept.push(action);
          keepShift = true;
        } else if (level > shift.level || (level === shift.level && shift.associativity === "%left")) {
          kept.push(action);
        } else {
          keepShift = true;
        }
      }
      return { kept, keepShift };
    }

    intern([[0, 0, eof]]);
    for (const { items, moves, actions } of states) {
      const kernels = new Map();
      function offer(char, action) {
        if (!actions.has(char)) actions.set(char, []);
        actions.get(char).push(action);
      }
      for (const [id, dot, look] of items.values()) {
        const symbol = rules[id].rhs[dot];
        if (symbol === undefined) offer(look, { type: id ? "reduce" : "accept", id });
        else {
          if (!kernels.has(symbol)) kernels.set(symbol, []);
          kernels.get(symbol).push([id, dot + 1, look]);
        }
      }
      // Try surviving reductions in source order before shifts.
      for (const cell of actions.values()) cell.sort((a, b) => a.id - b.id);
      for (const [symbol, kernel] of kernels) {
        if (precedence.has(symbol) && actions.has(symbol)) {
          const { kept, keepShift } = resolve(actions.get(symbol), precedence.get(symbol));
          actions.set(symbol, kept);
          if (!keepShift) continue;
        }
        const target = intern(kernel);
        moves.set(symbol, target);
        if (!productions.has(symbol)) offer(symbol, { type: "shift", target });
      }
    }
    return states;
  }

  function diagram(source) {
    const definitions = new Map();
    const { rules, precedence } = grammarRules(source, definitions);
    // Use the same validation and resource limits, independent of the input.
    buildTable(rules, precedence);
    return { start: rules[0].rhs[0], definitions };
  }

  // A → A x | y reads y then zero or more x. A → x A | y reverses
  // those parts. Keep any inner A (as in '(' List ')') as a nested call.
  // Leave other forms, especially A → A op A, in source order.
  function tracks(name, alternatives) {
    if (alternatives.length === 2) {
      for (const [i, rhs] of alternatives.entries()) {
        const base = alternatives[1 - i];
        const left = rhs[0] === name, right = rhs.at(-1) === name;
        if (left === right || base.includes(name)) continue;
        const repeat = left ? rhs.slice(1) : rhs.slice(0, -1);
        const loop = { paths: [[], repeat], repeat: true };
        const once = { paths: [base] };
        if (!base.length) return [loop];
        return left ? [once, loop] : [loop, once];
      }
    }
    return [{ paths: alternatives }];
  }

  function parse(source, input) {
    const chars = [...input];
    if (chars.length > 64) throw Error("Use at most 64 input characters.");
    const { rules, precedence } = grammarRules(source);
    const states = buildTable(rules, precedence);
    const steps = [], branches = [], pending = [];
    // Stack entries point to immutable subtrees. Restoring a choice restores
    // both the forest and the lookahead, including choices made at EOF.
    let stack = [], pos = 0, path = [], start = 0, forks = 0;
    function record(type, fields = {}) {
      if (steps.length >= 2048 || stack.length > 128)
        throw Error("Trace limit reached. Try a shorter input or simpler grammar.");
      steps.push({ type, stack, pos, ...fields });
    }
    record("start");
    for (;;) {
      const state = states[stack.at(-1)?.state ?? 0];
      const look = pos === chars.length ? eof : terminal(chars[pos]);
      const actions = state.actions.get(look) ?? [];
      let action = actions[0];
      if (!action || action.type === "accept") {
        if (action) record("accept");
        else record("reject", { expected: [...state.actions.keys()] });
        branches.push({ start, end: steps.length - 1, path, accepted: Boolean(action) });
        if (!pending.length) break;
        if (branches.length >= 64) throw Error("More than 64 branches. Try a shorter input.");
        start = steps.length;
        const saved = pending.pop();
        ({ stack, pos, path, action } = saved);
        record("restore", { fork: saved.fork, action });
      } else if (actions.length > 1) {
        const fork = steps.length;
        record("fork", { number: ++forks, actions });
        for (let i = actions.length - 1; i > 0; i--) {
          pending.push({ stack, pos, fork, action: actions[i], path: path.concat({ fork, choice: i }) });
        }
        path = path.concat({ fork, choice: 0 });
      }
      if (action.type === "shift") {
        const node = { label: chars[pos], state: action.target, from: pos, to: pos + 1, step: steps.length };
        stack = stack.concat(node);
        pos++;
        record("shift");
      } else {
        const rule = rules[action.id];
        const base = stack.length - rule.rhs.length;
        const children = stack.slice(base);
        stack = stack.slice(0, base);
        const next = states[stack.at(-1)?.state ?? 0].moves.get(rule.lhs);
        const depth = 1 + Math.max(0, ...children.map(c => c.depth ?? 0));
        if (depth > 64) throw Error("Tree deeper than 64 levels. Simplify the grammar or input.");
        stack.push({ label: rule.lhs, children, state: next, depth, step: steps.length,
          from: children[0]?.from ?? pos, to: pos });
        record("reduce", { rule });
      }
    }
    return { chars, steps, branches, rules };
  }

  // Only replace known example text. Never infer a grammar-wide edit from
  // one split or overwrite a user's other rules, comments or declarations.
  function compareArithmetic(source, input) {
    if (!arithmetic.some(option => option.grammar === source) || !/^\d[+*]\d[+*]\d$/.test(input)) return [];
    return arithmetic.map(option => ({ ...option, trace: parse(option.grammar, input) }));
  }

  return { parse, examples, compareArithmetic, diagram, tracks };
})();

if (typeof module !== "undefined") module.exports = Playground;
