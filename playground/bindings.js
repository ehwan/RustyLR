"use strict";

// These examples use the same worker as edited files. No saved traces.
const BindingExamples = [
  {
    "id": "bindings/0",
    "group": "Binding inspector",
    "name": "Function call",
    "input": "hello(foo,bar);",
    "grammar": "%%\n%tokentype char;\n%start Call;\n\nCall(_)\n  : name=Word '('\n    args=$sep(Word, ',')\n    ')' ';'\n    { (name, args) }\n  ;\n\nWord(_)\n  : letters=['a'-'z']+\n    { letters }\n  ;"
  },
  {
    "id": "bindings/1",
    "group": "Binding inspector",
    "name": "Empty list",
    "input": "hello();",
    "grammar": "%%\n%tokentype char;\n%start Call;\n\nCall(_)\n  : name=Word '('\n    args=$sep(Word, ',')\n    ')' ';'\n    { (name, args) }\n  ;\n\nWord(_)\n  : letters=['a'-'z']+\n    { letters }\n  ;"
  },
  {
    "id": "bindings/2",
    "group": "Binding inspector",
    "name": "Nested lists",
    "input": "a,bc;d,ef;g",
    "grammar": "%%\n%tokentype char;\n%start Batch;\n\nBatch(_)\n  : rows=$sep(\n      $sep(Word, ',', +),\n      ';'\n    )\n    { rows }\n  ;\n\nWord(_)\n  : letters=['a'-'z']+\n    { letters }\n  ;"
  },
  {
    "id": "bindings/3",
    "group": "Binding inspector",
    "name": "Two ways to split",
    "input": "xxx",
    "grammar": "%%\n%tokentype char;\n%start Pair;\n\nPair(_)\n  : left=Unit right=Unit\n    { (left, right) }\n  ;\n\nUnit(_)\n  : 'x'\n  | 'x' 'x' { $1 }\n  ;"
  },
  {
    "id": "bindings/4",
    "group": "Binding inspector",
    "name": "Unicode and locations",
    "input": "🦀é(x,y);",
    "grammar": "%%\n%tokentype char;\n%location custom::Span;\n%start Call;\n\nCall(_)\n  : name=Word '('\n    args=$sep(Word, ',')\n    ')' ';'\n    { (name, args) }\n  ;\n\nWord(_)\n  : letters=['a'-'z' 'é' '🦀']+\n    { letters }\n  ;"
  },
  {
    "id": "bindings/5",
    "group": "Binding inspector",
    "name": "UTF-8 byte boundary",
    "input": "é!",
    "grammar": "%%\n%tokentype u8;\n%start Bytes;\n\nBytes(_)\n  : first=b'\\xC3'\n    rest=b'\\xA9'\n    end=b'!'\n    { (first, rest, end) }\n  ;"
  },
  {
    "id": "bindings/6",
    "group": "Binding inspector",
    "name": "Token names",
    "input": "word  comma word",
    "grammar": "%%\n%tokentype Token;\n%token word Token::Word(_);\n%token comma Token::Comma;\n%start Words;\n\nWords(_)\n  : words=$sep(word, comma)\n    { words }\n  ;"
  },
  {
    "id": "bindings/7",
    "group": "Binding inspector",
    "name": "Trailing separator",
    "input": "hello(foo,bar,);",
    "grammar": "%%\n%tokentype char;\n%start Call;\n\nCall(_)\n  : name=Word '('\n    args=$sep(Word, ',', trailing)\n    ')' ';'\n    { (name, args) }\n  ;\n\nWord(_)\n  : letters=['a'-'z']+\n    { letters }\n  ;"
  },
  {
    "id": "bindings/8",
    "group": "Binding inspector",
    "name": "Shadowed name",
    "input": "ab",
    "grammar": "%%\n%tokentype char;\n%start Pair;\n\nPair(_)\n  : x='a' x='b'\n    { ($1, x) }\n  ;"
  },
  {
    "id": "bindings/no-values",
    "group": "Binding inspector",
    "name": "List without values",
    "input": "a,a",
    "grammar": "%%\n%tokentype char;\n%start S;\n\nS : xs=$sep(A, ',');\n\nA : 'a';"
  },
  {
    "id": "bindings/inner-comma",
    "group": "Binding inspector",
    "name": "Commas inside items",
    "input": "[ab,c],[d,e]",
    "grammar": "%%\n%tokentype char;\n%start S;\n\nS : xs=$sep(A, ',');\n\nA : '['\n    chars=['a'-'z' ',']+!\n    ']'\n  ;"
  },
  {
    "id": "bindings/nullable",
    "group": "Binding inspector",
    "name": "Empty item or empty list",
    "input": "",
    "grammar": "%%\n%tokentype char;\n%start S;\n\nS : xs=$sep(A, ',');\n\nA : ;"
  },
  {
    "id": "bindings/optional",
    "group": "Binding inspector",
    "name": "Omitted list item",
    "input": "!,,!",
    "grammar": "%%\n%tokentype char;\n%start S;\n\nS : xs=$sep(A?, ',')\n  | E\n  ;\n\nE : 't'\n  | A? E '&' E\n  ;\n\nA : '!';"
  }
];

const Bindings = (() => {
  function origin(trace, node) {
    if (!node.children) return;
    const step = trace.steps[node.step];
    return node.source ?? trace.origins[node.bypass ?? step.rule?.id ?? step.fold];
  }

  // Grammar spans are UTF-8 bytes. Both textareas index UTF-16 code units.
  function offsets(text) {
    const map = new Uint32Array(text.length * 3 + 1);
    let bytes = 0, units = 0;
    for (const ch of text) {
      const c = ch.codePointAt(0);
      bytes += c < 128 ? 1 : c < 2048 ? 2 : c < 65536 ? 3 : 4;
      map[bytes] = units += ch.length;
    }
    return (from, to) => (from && !map[from]) || (to && !map[to]) ? null : [map[from], map[to]];
  }

  function inputRange(trace, text) {
    if (trace.mode === "u8") return offsets(text);
    if (trace.mode === "char") {
      const bounds = [0];
      for (const ch of text) bounds.push(bounds.at(-1) + ch.length);
      return (from, to) => [bounds[from], bounds[to]];
    }
    // Preserve actual whitespace between the entered token names. Avoid
    // assigning any source position in the user's external lexer.
    const names = [...text.matchAll(/[^\p{White_Space}]+/gu)];
    if (names.length !== trace.chars.length || names.some((m, i) => m[0] !== trace.chars[i])) return () => null;
    return (from, to) => {
      const end = to ? names[to - 1].index + names[to - 1][0].length : 0;
      return [from === to ? end : names[from].index, end];
    };
  }

  // The spine is generated by RustyLR. Follow only confirmed item indices,
  // even if an item and separator have identical labels and source text.
  function entries(trace, root) {
    const items = [];
    function visit(node) {
      const list = origin(trace, node)?.list;
      if (!list) return false;
      for (const [index, role] of list) {
        const child = node.children[index];
        if (role === "empty" && index <= node.children.length) {
          // The optional disappeared. A boundary has no tree node or
          // reduce step. Its position is fixed by the surrounding operands.
          const at = child?.from ?? node.to;
          items.push({ from: at, to: at, omitted: true });
        } else if (!child) return false;
        else if (role === "list") {
          if (!visit(child)) return false;
        } else if (role === "item") items.push(child);
        else return false;
      }
      return true;
    }
    return visit(root) ? items : null;
  }

  function formatItem(value) {
    return Array.isArray(value) ? "[" + value.map(formatItem).join(", ") + "]" : JSON.stringify(value);
  }

  // List items are source matches. A user nonterminal remains one item,
  // even if it contains a list or matches several tokens.
  function listText(trace, root) {
    function values(node) {
      const items = entries(trace, node);
      if (!items) return null;
      return items.map(item => item.omitted ? null : values(item) ??
        trace.chars.slice(item.from, item.to).join(trace.mode === "char" ? "" : " "));
    }
    const list = values(root);
    return list && formatItem(list);
  }

  // Inline a child only if lowering identified it as another block of
  // this repetition. Retain nested items, separators and real node IDs.
  function listChildren(trace, root) {
    const result = [];
    function add(node) {
      const roles = origin(trace, node)?.list;
      if (!roles) return false;
      const blocks = new Set(roles.filter(([, role]) => role === "list").map(([i]) => i));
      for (const [i, child] of node.children.entries()) {
        if (blocks.has(i)) {
          if (!add(child)) return false;
        } else result.push(child);
      }
      return true;
    }
    return add(root) ? result : root.children ?? [];
  }

  function model(trace, grammar, text) {
    const source = offsets(grammar), input = inputRange(trace, text);
    function row(node, label, slot, level = 0, untypedList = false) {
      const { from, to } = node;
      const range = input(from, to);
      const raw = range ? text.slice(...range) : trace.chars.slice(from, to).join(" ");
      const marks = [];
      const mark = (span, kind) => {
        const range = span && source(...span);
        if (range) marks.push({ range, kind });
      };
      if (slot.pattern) {
        mark(slot.declaration, "decl");
        mark(level ? slot.items[level - 1] : slot.pattern, "pattern");
      } else mark(slot.lhs, "decl");
      for (const ref of slot.refs ?? []) mark(ref, "ref");
      const children = !node.omitted && level < (slot.items?.length ?? 0) ? entries(trace, node) : undefined;
      if (children) untypedList = origin(trace, node)?.untyped_list;
      return {
        node: node.omitted ? null : node, from, to, label, range, raw, marks, level, untypedList,
        items: children?.map((child, i) => row(child, label + "[" + i + "]", slot, level + 1, untypedList)) ?? children,
        span: from + ".." + to,
      };
    }
    function inspect(node, positions = false) {
      const { written, generated, list } = origin(trace, node) ?? {};
      const slots = written?.slots ?? [];
      const rows = [];
      const hasNames = slots.some(s => s.name || s.declaration || s.refs.length);
      let hidden = false;
      for (const slot of slots) {
        if (hasNames && !positions && !slot.name && !slot.declaration && !slot.refs.length) {
          hidden = true;
          continue;
        }
        const valueRef = slot.refs.some(r => grammar.slice(...source(...r)).startsWith("$"));
        const name = slot.name ?? ((valueRef ? "$" : "@") + slot.position);
        rows.push(row(node.children[slot.child], name, slot));
      }
      // Show completed items even while the containing source rule has
      // not reduced. Do not claim its eventual variable name.
      rows.push(row(node, list && trace.level ? "List" : "@$", written ?? (list && trace.level ? {items: [null]} : {})));
      return { rows, written, generated, hidden };
    }
    function declaration(node) {
      // A pretty label may instead name an alias or a generated pattern.
      const lhs = origin(trace, node)?.written?.lhs;
      const range = lhs && source(...lhs);
      return range && grammar.slice(...range);
    }
    return { inspect, declaration };
  }
  return { model, origin, entries, listChildren, listText, formatItem, inputRange, offsets };
})();

if (typeof module !== "undefined") module.exports = { Bindings, BindingExamples };
