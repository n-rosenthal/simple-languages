// Fragment: Booleans — syntax, parser, rules and tests in one place.
fragment Booleans over Term [enum Bools, rules Bool] is
  extends Type;

  // ── 1. vocabulary (feeds the scanner) ──────────────────────────
  keyword true false if then else Bool;

  // ── 2. syntax: abstract and concrete in one declaration ────────
  var t1, t2, t3 : Term;
  var v, v2, v3 : Term [value];
  var T, T2, T3 : Type;

  syntax Term {
    True            ::= "true"                              [value];
    False           ::= "false"                             [value];
    If(t1, t2, t3)  ::= "if" t1 "then" t2 "else" t3         [prefix, level 0, right-open];
  }
  syntax Type {
    Bool            ::= "Bool";
  }

  // ── 3. judgments: shape and rendering ──────────────────────────
  judgment step   : t -> t'          render "{t} \to {t'}";
  judgment eval   : t => v           render "{t} \Downarrow {v}";
  judgment typing : G |- t : T       render "{G} \vdash {t} : {T}";

  // ── 4. rules (the single source of truth) ──────────────────────
  rule E-IfTrue  : infer if true  then t2 else t3 -> t2;
  rule E-IfFalse : infer if false then t2 else t3 -> t3;
  rule E-If      : from t1 -> t1'
                   infer if t1 then t2 else t3 -> if t1' then t2 else t3;

  rule B-IfTrue  : from t1 => true, t2 => v2
                   infer if t1 then t2 else t3 => v2;
  rule B-IfFalse : from t1 => false, t3 => v3
                   infer if t1 then t2 else t3 => v3;
  // B-Value (v => v) is inherited from the backbone.

  rule T-True    : infer G |- true  : Bool;
  rule T-False   : infer G |- false : Bool;
  rule T-If      : from G |- t1 : Bool, G |- t2 : T2, G |- t3 : T3
                   where T = join(T2, T3)
                   infer G |- if t1 then t2 else t3 : T;

  // ── 5. override points ─────────────────────────────────────────
  hook join(T2 : Type, T3 : Type) : Optional[Type] default equal;

  // ── 6. tests and laws ──────────────────────────────────────────
  example "if true then false else true" step => "false";
  example "if if true then false else true then false else true" step => "if false then false else true";
  example "if true then false else true" eval => "false";
  example "if if false then true else false then true else false" eval => "false";
  example "if true then false else true" typing : "Bool";
  example "if true then false" parse-error;
  law roundtrip;
end
