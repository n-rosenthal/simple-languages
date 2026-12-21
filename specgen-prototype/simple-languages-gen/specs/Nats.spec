// Fragment: Nats — TAPL's numeric terms. Requires Booleans: `iszero` returns a Bool.
fragment Nats over Term [enum Nats, rules Nat] is
  requires Booleans;
  extends Type;

  keyword 0 succ pred iszero Nat;

  var t1 : Term;
  var nv, nv1 : Term [class NV];

  // numeric values: 0, succ 0, succ succ 0, ...
  class NV ::= Zero | Succ(NV) [value];

  syntax Term {
    Zero        ::= "0";
    Succ(t1)    ::= "succ" t1      [prefix, level 1, right-open];
    Pred(t1)    ::= "pred" t1      [prefix, level 1, right-open];
    IsZero(t1)  ::= "iszero" t1    [prefix, level 1, right-open];
  }
  syntax Type {
    Nat         ::= "Nat";
  }
  // judgments (step, eval, typing) are inherited from Booleans.

  rule E-Succ       : from t1 -> t1'  infer succ t1 -> succ t1';
  rule E-PredZero   : infer pred 0 -> 0;
  rule E-PredSucc   : infer pred succ nv1 -> nv1;
  rule E-Pred       : from t1 -> t1'  infer pred t1 -> pred t1';
  rule E-IsZeroZero : infer iszero 0 -> true;
  rule E-IsZeroSucc : infer iszero succ nv1 -> false;
  rule E-IsZero     : from t1 -> t1'  infer iszero t1 -> iszero t1';

  rule B-Succ       : from t1 => nv1            infer succ t1 => succ nv1;
  rule B-PredZero   : from t1 => 0              infer pred t1 => 0;
  rule B-PredSucc   : from t1 => succ nv1       infer pred t1 => nv1;
  rule B-IsZeroZero : from t1 => 0              infer iszero t1 => true;
  rule B-IsZeroSucc : from t1 => succ nv1       infer iszero t1 => false;
  // B-Value covers 0 (and succ nv, by B-Succ).

  rule T-Zero   : infer G |- 0 : Nat;
  rule T-Succ   : from G |- t1 : Nat  infer G |- succ t1 : Nat;
  rule T-Pred   : from G |- t1 : Nat  infer G |- pred t1 : Nat;
  rule T-IsZero : from G |- t1 : Nat  infer G |- iszero t1 : Bool;

  example "pred 0"                         step => "0";
  example "pred succ 0"                    step => "0";
  example "succ pred succ 0"               step => "succ 0";
  example "iszero 0"                       step => "true";
  example "iszero succ 0"                  step => "false";
  example "iszero pred succ 0"             step => "iszero 0";
  example "succ true"                      stuck;
  example "pred iszero 0"                  step => "pred true";
  example "pred succ succ 0"               eval => "succ 0";
  example "iszero pred succ 0"             eval => "true";
  example "if iszero 0 then succ 0 else 0" eval => "succ 0";
  example "succ true"                      eval-error;
  example "pred succ 0"                    typing : "Nat";
  example "iszero succ 0"                  typing : "Bool";
  example "if iszero 0 then succ 0 else 0" typing : "Nat";
  example "iszero true"                    typing-error;
  example "if true then 0 else false"      typing-error;
  example "succ"                           parse-error;
  law roundtrip;
end
