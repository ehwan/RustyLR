"use strict";

// The browser has a separate group because ordinary terminal traces skip
// recovery. Only the original inputs carry recorded generated parser results.
function recoveryExamples(json) {
  const block = `%%
%tokentype char;
%location std::ops::Range<usize>;
%start Block;

Block(Vec<$location>)
    : '{' 'a'* '}' { vec![] }
    | '{' error '}' { vec![@error] }
    ;`;

  const subtree = `%%
%tokentype char;
%location std::ops::Range<usize>;
%start Block;

Block($location)
    : '{' Pair 'c' 'd' '}' { @Pair }
    | '{' error '}' { @error }
    ;
Pair: 'a' 'b';`;

  const insertion = `%%
%tokentype char;
%location std::ops::Range<usize>;
%start S;

S($location): 'p' Gap error 'x' { @error };
Gap: ;`;

  const survivor = `%%
%tokentype char;
%optimize none;
%start S;

S(char)
    : A 'b' 'x' { 'A' }
    | B 'b' 'y' { 'B' }
    | error 'y' { '?' }
    ;
A: 'a';
B: 'a';`;

  const semantic = `%%
%tokentype char;
%error &'static str;
%start S;

S(char)
    : Check 'y' { Check }
    | error 'y' { '?' }
    ;
Check(char): 'x' {
    if true { return Err("rejected x"); }
    'x'
};`;

  const eof = `%%
%tokentype char;
%start S;

S: 'a' 'x' | 'a' error;`;

  const ordered = `%%
%tokentype char;
%optimize none;
%location std::ops::Range<usize>;
%start S;

S((char, $location))
    : A 'b' error ';' { ('A', @error) }
    | B 'b' error ';' { ('B', @error) }
    | C 'b' error ';' { ('C', @error) }
    ;
A: 'a';
B: 'a';
C: 'a';`;

  const nested = `%%
%tokentype char;
%optimize none;
%location std::ops::Range<usize>;
%start S;

S((char, char, $location))
    : A 'b' T { ('A', T.0, T.1) }
    | B 'b' T { ('B', T.0, T.1) }
    ;
T((char, $location))
    : L error ';' { ('L', @error) }
    | R error ';' { ('R', @error) }
    ;
A: 'a';
B: 'a';
L: ;
R: ;`;

  const selective = `%%
%tokentype char;
%optimize none;
%start S;

S(char)
    : A 'b' 'x' { 'A' }
    | B 'b' error ';' { 'B' }
    | C 'b' error ';' { 'C' }
    ;
A: 'a';
B: 'a';
C: 'a';`;

  function example(id, name, grammar, input, observation) {
    return {id: "recovery/" + id, group: "Error recovery", name, grammar, input, ...observation};
  }
  return [
    example("block", "Block recovery", block, "{a??}"),
    example("subtree", "Discard a subtree", subtree, "{abc?}"),
    example("insertion", "Retry succeeds", insertion, "px"),
    example("survivor", "Another branch survives", survivor, "aby", {native: ["B"]}),
    example("semantic", "Rust action rejects", semantic, "xy", {nativeReject: true}),
    example("no-target", "No recovery point", block, "?"),
    example("incomplete", "Missing closing brace", block, "{a??"),
    example("eof", "EOF cannot trigger recovery", eof, "a"),
    example("valid", "Valid block", block, "{aa}"),
    example("duplicates", "Duplicate recoveries", survivor, "ab?y", {native: ["?", "?"]}),
    example("ordered", "Three recovery candidates", ordered, "ab?;", {native: ["A@2..3", "B@2..3", "C@2..3"]}),
    example("nested", "Split on error", nested, "ab?;", {native: ["AL@2..3", "AR@2..3", "BL@2..3", "BR@2..3"]}),
    example("selective", "First candidate has no target", selective, "ab?;", {native: ["B", "C"]}),
    example("buffered", "Earlier replay failure", survivor, "abxy", {native: ["?"]}),
    example("repeated", "Repeated recovery", survivor, "ab??y", {native: ["?", "?"]}),
    example("json-discard", "JSON · Inner error discarded", json, "{\"a\":{?},?}", {jsonDiagnostics: ["1..10"]}),
    example("json-retain", "JSON · Both errors retained", json, "[{?},{?}]", {jsonDiagnostics: ["2..3", "6..7"]}),
    example("json-outer", "JSON · Only the outer error", json, "{\"a\":{ },?}", {jsonDiagnostics: ["1..10"]}),
  ];
}
if (typeof module !== "undefined") module.exports = recoveryExamples;
