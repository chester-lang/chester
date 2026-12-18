From Stdlib Require Import Strings.String.
From Stdlib Require Import List.
From Stdlib Require Import Bool.
From Stdlib Require Import Arith.PeanoNat.
Import ListNotations.

Require Import Chester.AST.

(* ========================================================================== *)
(* Dafny-style Termination Checker for Chester                                *)
(*                                                                            *)
(* Features:                                                                  *)
(*  - Explicit `decreases(e1, e2, ...)` clauses or default parameter tuples.  *)
(*  - Lexicographic well-founded ordering over integers (bounded below by 0), *)
(*    ADTs (structural subterms from `match`), non-empty lists (`advance` /   *)
(*    `prim__list_tail`), booleans (`false < true`), and upward-counting      *)
(*    differences (`n - (i + 1) < n - i` under `i < n`).                      *)
(*  - Path-sensitive guard extraction from `if`/`else` conditions and         *)
(*    `match` patterns, with invalidation on `let` shadowing and `var`        *)
(*    mutation.                                                               *)
(*  - Mutual recursion via call-graph SCCs in blocks and modules, including   *)
(*    module-qualified self-calls (`M.f(...)`).                               *)
(*                                                                            *)
(* All functions are structurally recursive (no fuel).                        *)
(* ========================================================================== *)

Definition str_in (x : string) (xs : list string) : bool :=
  existsb (String.eqb x) xs.

Fixpoint strip_ast_span (t : AST) {struct t} : AST :=
  match t with
  | AstSpan _ inner => strip_ast_span inner
  | other => other
  end.

(* Concrete [div] only. Open-row vars do not satisfy [div]. *)
Fixpoint effect_has_div (ps : EffectSet) {struct ps} : bool :=
  match ps with
  | [] => false
  | EffectRowVar _ :: rest => effect_has_div rest
  | UserEffect n :: rest =>
      if String.eqb n "div" then true else effect_has_div rest
  | BuiltinEffect n :: rest =>
      if String.eqb n "div" then true else effect_has_div rest
  end.

(* Syntactic equality on expressions used in termination measures. *)
Fixpoint ast_eqb (a b : AST) {struct a} : bool :=
  let fix list_eqb (xs ys : list AST) : bool :=
    match xs, ys with
    | [], [] => true
    | x :: xs', y :: ys' => andb (ast_eqb x y) (list_eqb xs' ys')
    | _, _ => false
    end
  in
  match a with
  | AstSpan _ a' => ast_eqb a' b
  | AstRef x =>
      match strip_ast_span b with
      | AstRef y => String.eqb x y
      | _ => false
      end
  | AstIntLit n =>
      match strip_ast_span b with
      | AstIntLit m => Nat.eqb n m
      | _ => false
      end
  | AstBoolLit x =>
      match strip_ast_span b with
      | AstBoolLit y => Bool.eqb x y
      | _ => false
      end
  | AstStringLit x =>
      match strip_ast_span b with
      | AstStringLit y => String.eqb x y
      | _ => false
      end
  | AstTuple xs =>
      match strip_ast_span b with
      | AstTuple ys => list_eqb xs ys
      | _ => false
      end
  | AstApp f args =>
      match strip_ast_span b with
      | AstApp f2 args2 => andb (ast_eqb f f2) (list_eqb args args2)
      | _ => false
      end
  | AstFieldAccess e fld =>
      match strip_ast_span b with
      | AstFieldAccess e2 fld2 => andb (ast_eqb e e2) (String.eqb fld fld2)
      | _ => false
      end
  | _ => false
  end.

(* Does variable [x] occur anywhere in expression [t]? *)
Fixpoint expr_mentions (x : string) (t : AST) {struct t} : bool :=
  match t with
  | AstSpan _ i => expr_mentions x i
  | AstRef n => String.eqb x n
  | AstTuple xs => existsb (expr_mentions x) xs
  | AstApp f args => orb (expr_mentions x f) (existsb (expr_mentions x) args)
  | AstImplicitApp f args => orb (expr_mentions x f) (existsb (expr_mentions x) args)
  | AstFieldAccess e _ => expr_mentions x e
  | AstIf c th el => orb (expr_mentions x c) (orb (expr_mentions x th) (expr_mentions x el))
  | _ => false
  end.

(* Simple expression substitution used to instantiate a callee's `decreases`
   measure at a call site: replaces parameter refs with call arguments. *)
Fixpoint subst_measure_expr (rho : list (string * AST)) (t : AST) {struct t} : AST :=
  match t with
  | AstSpan _ i => subst_measure_expr rho i
  | AstRef n =>
      match find (fun p => String.eqb (fst p) n) rho with
      | Some (_, v) => strip_ast_span v
      | None => AstRef n
      end
  | AstTuple xs => AstTuple (map (subst_measure_expr rho) xs)
  | AstApp f args =>
      AstApp (subst_measure_expr rho f) (map (subst_measure_expr rho) args)
  | AstImplicitApp f args =>
      AstImplicitApp (subst_measure_expr rho f) (map (subst_measure_expr rho) args)
  | AstFieldAccess e fld => AstFieldAccess (subst_measure_expr rho e) fld
  | AstIf c th el =>
      AstIf (subst_measure_expr rho c)
            (subst_measure_expr rho th)
            (subst_measure_expr rho el)
  | other => other
  end.

Fixpoint zip_params_args (ps : list string) (args : list AST) {struct ps}
  : list (string * AST) :=
  match ps, args with
  | p :: ps', a :: args' => (p, strip_ast_span a) :: zip_params_args ps' args'
  | _, _ => []
  end.

(* Extract explicit `decreases(e1, ...)` clause from leading statement of body,
   or default to the parameter tuple `[AstRef p1; ...; AstRef pk]`. *)
Definition extract_decreases (params : list string) (body : AST) : list AST :=
  let default_meas := map AstRef params in
  match strip_ast_span body with
  | AstBlock (s :: _) _ =>
      match strip_ast_span s with
      | AstApp f args =>
          match strip_ast_span f with
          | AstRef "decreases" =>
              match args with
              | [] => default_meas
              | _ => map strip_ast_span args
              end
          | _ => default_meas
          end
      | _ => default_meas
      end
  | AstApp f args =>
      match strip_ast_span f with
      | AstRef "decreases" =>
          match args with
          | [] => default_meas
          | _ => map strip_ast_span args
          end
      | _ => default_meas
      end
  | _ => default_meas
  end.

(* Path-sensitive termination context (Dafny-style facts). *)
Record TermCtx := mkTermCtx {
  ctx_pos      : list string;        (* integer/nat/ordinal vars known > 0 *)
  ctx_nonneg   : list string;        (* integer/nat/ordinal vars known >= 0 *)
  ctx_ordinal  : list string;        (* vars of builtin type Ordinal *)
  ctx_nonempty : list string;        (* list vars known non-empty *)
  ctx_true     : list string;        (* bool vars known true *)
  ctx_lt       : list (AST * AST);   (* known strict well-founded pairs (a, b): a < b *)
  ctx_eq       : list (string * AST) (* non-mutated let-aliases: x = e *)
}.

Definition empty_term_ctx : TermCtx :=
  mkTermCtx [] [] [] [] [] [] [].

Definition add_pos (x : string) (ctx : TermCtx) : TermCtx :=
  mkTermCtx (x :: ctx_pos ctx) (x :: ctx_nonneg ctx) (ctx_ordinal ctx)
            (ctx_nonempty ctx) (ctx_true ctx) (ctx_lt ctx) (ctx_eq ctx).

Definition add_nonneg (x : string) (ctx : TermCtx) : TermCtx :=
  mkTermCtx (ctx_pos ctx) (x :: ctx_nonneg ctx) (ctx_ordinal ctx)
            (ctx_nonempty ctx) (ctx_true ctx) (ctx_lt ctx) (ctx_eq ctx).

Definition add_ordinal (x : string) (ctx : TermCtx) : TermCtx :=
  mkTermCtx (ctx_pos ctx) (x :: ctx_nonneg ctx) (x :: ctx_ordinal ctx)
            (ctx_nonempty ctx) (ctx_true ctx) (ctx_lt ctx) (ctx_eq ctx).

Definition add_nonempty (x : string) (ctx : TermCtx) : TermCtx :=
  mkTermCtx (ctx_pos ctx) (ctx_nonneg ctx) (ctx_ordinal ctx)
            (x :: ctx_nonempty ctx) (ctx_true ctx) (ctx_lt ctx) (ctx_eq ctx).

Definition add_true (x : string) (ctx : TermCtx) : TermCtx :=
  mkTermCtx (ctx_pos ctx) (ctx_nonneg ctx) (ctx_ordinal ctx)
            (ctx_nonempty ctx) (x :: ctx_true ctx) (ctx_lt ctx) (ctx_eq ctx).

Definition add_lt (a b : AST) (ctx : TermCtx) : TermCtx :=
  mkTermCtx (ctx_pos ctx) (ctx_nonneg ctx) (ctx_ordinal ctx)
            (ctx_nonempty ctx) (ctx_true ctx)
            ((strip_ast_span a, strip_ast_span b) :: ctx_lt ctx)
            (ctx_eq ctx).

Definition add_eq (x : string) (e : AST) (ctx : TermCtx) : TermCtx :=
  mkTermCtx (ctx_pos ctx) (ctx_nonneg ctx) (ctx_ordinal ctx)
            (ctx_nonempty ctx) (ctx_true ctx) (ctx_lt ctx)
            ((x, strip_ast_span e) :: ctx_eq ctx).

(* Seed initial context from parameter types:
   - `p : Nat` is always >= 0 (`ctx_nonneg`).
   - `p : Ordinal` is always >= 0 and well-founded (`ctx_nonneg` + `ctx_ordinal`). *)
Fixpoint initial_ctx_for_params (ps : list (string * AST)) {struct ps} : TermCtx :=
  match ps with
  | [] => empty_term_ctx
  | (pname, pty) :: rest =>
      let ctx0 := initial_ctx_for_params rest in
      match strip_ast_span pty with
      | AstRef "Nat" => add_nonneg pname ctx0
      | AstRef "Ordinal" => add_ordinal pname ctx0
      | _ => ctx0
      end
  end.

(* Invalidate all facts mentioning [x] on shadowing (`let x = ...`) or mutation (`x = ...`). *)
Definition invalidate_var (x : string) (ctx : TermCtx) : TermCtx :=
  let drop_str (xs : list string) := filter (fun s => negb (String.eqb s x)) xs in
  mkTermCtx
    (drop_str (ctx_pos ctx))
    (drop_str (ctx_nonneg ctx))
    (drop_str (ctx_ordinal ctx))
    (drop_str (ctx_nonempty ctx))
    (drop_str (ctx_true ctx))
    (filter (fun p => negb (orb (expr_mentions x (fst p)) (expr_mentions x (snd p)))) (ctx_lt ctx))
    (filter (fun p => negb (orb (String.eqb (fst p) x) (expr_mentions x (snd p)))) (ctx_eq ctx)).

Fixpoint invalidate_vars (xs : list string) (ctx : TermCtx) {struct xs} : TermCtx :=
  match xs with
  | [] => ctx
  | x :: rest => invalidate_vars rest (invalidate_var x ctx)
  end.

(* Helper: check if an expression is `list_length(AstRef xs)`. *)
Definition as_list_length_var (e : AST) : option string :=
  match strip_ast_span e with
  | AstApp f args =>
      match strip_ast_span f, map strip_ast_span args with
      | AstRef op, [AstRef xs] =>
          if orb (String.eqb op "list_length") (String.eqb op "prim__list_length")
          then Some xs else None
      | _, _ => None
      end
  | _ => None
  end.

Definition is_int_gt_op (op : string) : bool :=
  orb (String.eqb op "int_gt")
    (orb (String.eqb op "prim__int_gt")
      (orb (String.eqb op ">")
        (orb (String.eqb op "nat_gt") (String.eqb op "ord_gt")))).

Definition is_int_ge_op (op : string) : bool :=
  orb (String.eqb op "int_ge")
    (orb (String.eqb op "prim__int_ge")
      (orb (String.eqb op ">=")
        (orb (String.eqb op "nat_ge") (String.eqb op "ord_ge")))).

Definition is_int_lt_op (op : string) : bool :=
  orb (String.eqb op "int_lt")
    (orb (String.eqb op "prim__int_lt")
      (orb (String.eqb op "<")
        (orb (String.eqb op "nat_lt") (String.eqb op "ord_lt")))).

Definition is_int_le_op (op : string) : bool :=
  orb (String.eqb op "int_le")
    (orb (String.eqb op "prim__int_le")
      (orb (String.eqb op "<=")
        (orb (String.eqb op "nat_le") (String.eqb op "ord_le")))).

Definition is_int_eq_op (op : string) : bool :=
  orb (String.eqb op "int_eq")
    (orb (String.eqb op "prim__int_eq")
      (orb (String.eqb op "==")
        (orb (String.eqb op "nat_eq") (String.eqb op "ord_eq")))).

Definition is_int_ne_op (op : string) : bool :=
  orb (String.eqb op "int_ne")
    (orb (String.eqb op "prim__int_ne")
      (orb (String.eqb op "!=")
        (orb (String.eqb op "nat_ne") (String.eqb op "ord_ne")))).

Definition is_int_sub_op (op : string) : bool :=
  orb (String.eqb op "int_sub")
    (orb (String.eqb op "prim__int_sub")
      (orb (String.eqb op "-")
        (orb (String.eqb op "nat_sub") (String.eqb op "ord_sub")))).

Definition is_int_add_op (op : string) : bool :=
  orb (String.eqb op "int_add")
    (orb (String.eqb op "prim__int_add")
      (orb (String.eqb op "+")
        (orb (String.eqb op "nat_add") (String.eqb op "ord_add")))).

Definition is_pred_op (op : string) : bool :=
  orb (String.eqb op "nat_pred") (String.eqb op "ord_pred").

Definition is_int_div_op (op : string) : bool :=
  orb (String.eqb op "int_div") (orb (String.eqb op "prim__int_div") (String.eqb op "/")).

Definition is_list_tail_op (op : string) : bool :=
  orb (String.eqb op "advance") (String.eqb op "prim__list_tail").

Definition is_not_op (op : string) : bool :=
  orb (String.eqb op "bool_not") (orb (String.eqb op "not") (String.eqb op "!")).

Definition is_and_op (op : string) : bool :=
  orb (String.eqb op "bool_and") (String.eqb op "&&").

Definition is_or_op (op : string) : bool :=
  orb (String.eqb op "bool_or") (String.eqb op "||").

(* Record integer ordering `a < b` (when [strict = true]) or `a <= b` (when [strict = false]). *)
Definition assume_int_cmp (strict : bool) (a b : AST) (ctx : TermCtx) : TermCtx :=
  let a' := strip_ast_span a in
  let b' := strip_ast_span b in
  let ctx1 := if strict then add_lt a' b' ctx else ctx in
  match a', b' with
  | AstIntLit 0, AstRef x =>
      if strict then add_pos x ctx1 else add_nonneg x ctx1
  | AstIntLit (S _), AstRef x =>
      add_pos x ctx1
  | AstIntLit 0, e =>
      match as_list_length_var e with
      | Some xs => if strict then add_nonempty xs ctx1 else ctx1
      | None => ctx1
      end
  | AstIntLit (S _), e =>
      match as_list_length_var e with
      | Some xs => add_nonempty xs ctx1
      | None => ctx1
      end
  | _, _ => ctx1
  end.

(* Path-sensitive guard extraction from `if cond then ... else ...`.
   Structurally recursive on [cond]. *)
Fixpoint assume_cond (cond : AST) (truth : bool) (ctx : TermCtx) {struct cond} : TermCtx :=
  match cond with
  | AstSpan _ inner => assume_cond inner truth ctx
  | AstRef b =>
      if truth then add_true b ctx else ctx
  | AstApp f args =>
      match strip_ast_span f, args with
      | AstRef op, [c1] =>
          if is_not_op op then assume_cond c1 (negb truth) ctx
          else if orb (String.eqb op "list_is_empty") (String.eqb op "prim__list_is_empty") then
            match strip_ast_span c1 with
            | AstRef xs => if negb truth then add_nonempty xs ctx else ctx
            | _ => ctx
            end
          else if String.eqb op "ord_is_zero" then
            match strip_ast_span c1 with
            | AstRef o => if negb truth then add_pos o ctx else ctx
            | _ => ctx
            end
          else if String.eqb op "ord_is_succ" then
            match strip_ast_span c1 with
            | AstRef o => if truth then add_pos o ctx else ctx
            | _ => ctx
            end
          else ctx
      | AstRef op, [c1; c2] =>
          if is_and_op op then
            if truth then assume_cond c2 true (assume_cond c1 true ctx) else ctx
          else if is_or_op op then
            if negb truth then assume_cond c2 false (assume_cond c1 false ctx) else ctx
          else if is_int_gt_op op then
            (* c1 > c2  <=>  c2 < c1; negation is c1 <= c2 *)
            if truth then assume_int_cmp true c2 c1 ctx
            else assume_int_cmp false c1 c2 ctx
          else if is_int_ge_op op then
            (* c1 >= c2 <=> c2 <= c1; negation is c1 < c2 *)
            if truth then assume_int_cmp false c2 c1 ctx
            else assume_int_cmp true c1 c2 ctx
          else if is_int_lt_op op then
            (* c1 < c2; negation is c2 <= c1 *)
            if truth then assume_int_cmp true c1 c2 ctx
            else assume_int_cmp false c2 c1 ctx
          else if is_int_le_op op then
            (* c1 <= c2; negation is c2 < c1 *)
            if truth then assume_int_cmp false c1 c2 ctx
            else assume_int_cmp true c2 c1 ctx
          else if is_int_eq_op op then
            (* !(list_length(xs) == 0) => xs is non-empty;
               !(x == 0) when x >= 0 (e.g. Nat / Ordinal) => x > 0. *)
            if negb truth then
              match strip_ast_span c1, strip_ast_span c2 with
              | AstRef x, AstIntLit 0 | AstIntLit 0, AstRef x =>
                  if str_in x (ctx_nonneg ctx) then add_pos x ctx else ctx
              | e, AstIntLit 0 | AstIntLit 0, e =>
                  match as_list_length_var e with
                  | Some xs => add_nonempty xs ctx
                  | None => ctx
                  end
              | _, _ => ctx
              end
            else ctx
          else if is_int_ne_op op then
            (* list_length(xs) != 0 => xs is non-empty;
               x != 0 when x >= 0 (Nat / Ordinal) => x > 0. *)
            if truth then
              match strip_ast_span c1, strip_ast_span c2 with
              | AstRef x, AstIntLit 0 | AstIntLit 0, AstRef x =>
                  if str_in x (ctx_nonneg ctx) then add_pos x ctx else ctx
              | e, AstIntLit 0 | AstIntLit 0, e =>
                  match as_list_length_var e with
                  | Some xs => add_nonempty xs ctx
                  | None => ctx
                  end
              | _, _ => ctx
              end
            else ctx
          else ctx
      | _, _ => ctx
      end
  | _ => ctx
  end.

(* Resolve a variable through non-mutated `let` bindings (bounded structurally by [eqs]). *)
Fixpoint resolve_alias_list (eqs : list (string * AST)) (e : AST) {struct eqs} : AST :=
  match eqs with
  | [] => strip_ast_span e
  | (k, v) :: rest =>
      match strip_ast_span e with
      | AstRef x =>
          if String.eqb x k then resolve_alias_list rest v
          else resolve_alias_list rest e
      | _ => strip_ast_span e
      end
  end.

Definition resolve_expr (ctx : TermCtx) (e : AST) : AST :=
  resolve_alias_list (ctx_eq ctx) e.

(* Check if (a, b) is reachable in [ctx_lt] (structurally bounded by [rem]). *)
Fixpoint lt_fact_reach (rem all : list (AST * AST)) (a b : AST) {struct rem} : bool :=
  if existsb (fun p => andb (ast_eqb (fst p) a) (ast_eqb (snd p) b)) all then true
  else
    match rem with
    | [] => false
    | _ :: rest =>
        existsb
          (fun p =>
             if ast_eqb (fst p) a then lt_fact_reach rest all (snd p) b
             else false)
          all
    end.

Definition known_lt (ctx : TermCtx) (a b : AST) : bool :=
  lt_fact_reach (ctx_lt ctx) (ctx_lt ctx) (strip_ast_span a) (strip_ast_span b).

(* Check if [x] is known >= k (for bounded integer subtraction `x - k >= 0`). *)
Definition known_ge_nat (ctx : TermCtx) (x : string) (k : nat) : bool :=
  match k with
  | 0 => str_in x (ctx_nonneg ctx)
  | 1 => str_in x (ctx_pos ctx)
  | S k' =>
      (* x >= S k' if (AstIntLit k', AstRef x) is in ctx_lt *)
      known_lt ctx (AstIntLit k') (AstRef x)
  end.

(* Dafny well-founded strict ordering `lhs < rhs` under [ctx]. *)
Definition term_lt_direct (ctx : TermCtx) (lhs rhs : AST) : bool :=
  let l := strip_ast_span lhs in
  let r := strip_ast_span rhs in
  if known_lt ctx l r then true
  else
    match l, r with
    (* Non-negative integer literals: 0 <= a < b *)
    | AstIntLit a, AstIntLit b => Nat.ltb a b
    (* Booleans: false < true *)
    | AstBoolLit false, AstBoolLit true => true
    | AstBoolLit false, AstRef b => str_in b (ctx_true ctx)
    (* Bounded integer subtraction: x - k < x when k > 0 and x >= k (so x - k >= 0) *)
    | AstApp f args, AstRef x =>
        match strip_ast_span f, map strip_ast_span args with
        | AstRef op, [AstRef y; AstIntLit k] =>
            if andb (is_int_sub_op op) (andb (String.eqb x y) (Nat.ltb 0 k)) then
              known_ge_nat ctx x k
            else if andb (is_int_div_op op) (andb (String.eqb x y) (Nat.leb 2 k)) then
              str_in x (ctx_pos ctx)
            else false
        | AstRef op, [AstRef y] =>
            (* Guarded list tail: advance(xs) < xs when xs is known non-empty;
               Nat/Ordinal predecessor: nat_pred(x) / ord_pred(x) < x when x > 0. *)
            if andb (is_list_tail_op op) (String.eqb x y) then
              str_in x (ctx_nonempty ctx)
            else if andb (is_pred_op op) (String.eqb x y) then
              str_in x (ctx_pos ctx)
            else false
        | _, _ => false
        end
    (* Upward-counting difference: (n - (i + 1)) < (n - i) when i < n *)
    | AstApp f1 args1, AstApp f2 args2 =>
        match strip_ast_span f1, map strip_ast_span args1,
              strip_ast_span f2, map strip_ast_span args2 with
        | AstRef op1, [n1; i1], AstRef op2, [n2; i2] =>
            if andb (is_int_sub_op op1) (andb (is_int_sub_op op2) (ast_eqb n1 n2)) then
              match strip_ast_span i1 with
              | AstApp fa [ia; AstIntLit 1] =>
                  if andb (match strip_ast_span fa with AstRef opa => is_int_add_op opa | _ => false end)
                          (ast_eqb ia i2) then
                    known_lt ctx i2 n2
                  else false
              | AstApp fa [AstIntLit 1; ia] =>
                  if andb (match strip_ast_span fa with AstRef opa => is_int_add_op opa | _ => false end)
                          (ast_eqb ia i2) then
                    known_lt ctx i2 n2
                  else false
              | _ => false
              end
            else false
        | _, _, _, _ => false
        end
    | _, _ => false
    end.

Definition term_lt (ctx : TermCtx) (lhs rhs : AST) : bool :=
  orb (term_lt_direct ctx lhs rhs)
      (term_lt_direct ctx (resolve_expr ctx lhs) (resolve_expr ctx rhs)).

Definition term_le (ctx : TermCtx) (lhs rhs : AST) : bool :=
  orb (ast_eqb lhs rhs)
      (orb (ast_eqb (resolve_expr ctx lhs) (resolve_expr ctx rhs))
           (term_lt ctx lhs rhs)).

(* Dafny lexicographic tuple comparison: (a1, ..., ak) <lex (b1, ..., bk). *)
Fixpoint lex_lt (ctx : TermCtx) (xs ys : list AST) {struct xs} : bool :=
  match xs, ys with
  | a :: as_, b :: bs =>
      if term_lt ctx a b then true
      else if term_le ctx a b then lex_lt ctx as_ bs
      else false
  | _, _ => false
  end.

(* Definition metadata for SCC / mutual recursion analysis. *)
Record DefInfo := mkDefInfo {
  def_name      : string;
  def_params    : list string;
  def_param_tys : list (string * AST);
  def_body      : AST;
  def_effs      : EffectSet;
  def_decreases : list AST
}.

Definition def_info_of (name : string) (ps : list (string * AST))
    (body : AST) (effs : EffectSet) : DefInfo :=
  let pnames := map fst ps in
  mkDefInfo name pnames ps body effs (extract_decreases pnames body).

(* Match a callee expression against a target function name, including
   module-qualified calls `M.f` when inside `module M`. *)
Definition callee_name_matches (mod_prefix : option string) (f : AST) : option string :=
  match strip_ast_span f with
  | AstRef n => Some n
  | AstFieldAccess base fld =>
      match mod_prefix, strip_ast_span base with
      | Some m, AstRef m' => if String.eqb m m' then Some fld else None
      | _, _ => None
      end
  | _ => None
  end.

(* Collect all names in [targets] referenced/called in [t]. *)
Fixpoint collect_calls_in (mod_prefix : option string) (targets : list string)
    (t : AST) {struct t} : list string :=
  let fix go_list (ls : list AST) : list string :=
    match ls with
    | [] => []
    | x :: xs => app (collect_calls_in mod_prefix targets x) (go_list xs)
    end
  in
  let fix go_pairs (ps : list (string * AST)) : list string :=
    match ps with
    | [] => []
    | (_, v) :: xs => app (collect_calls_in mod_prefix targets v) (go_pairs xs)
    end
  in
  let fix go_cases (cs : list (PatternAST * AST)) : list string :=
    match cs with
    | [] => []
    | (_, b) :: xs => app (collect_calls_in mod_prefix targets b) (go_cases xs)
    end
  in
  match t with
  | AstSpan _ i => collect_calls_in mod_prefix targets i
  | AstRef n => if str_in n targets then [n] else []
  | AstFieldAccess base fld =>
      let from_base := collect_calls_in mod_prefix targets base in
      match mod_prefix, strip_ast_span base with
      | Some m, AstRef m' =>
          if andb (String.eqb m m') (str_in fld targets) then fld :: from_base
          else from_base
      | _, _ => from_base
      end
  | AstTuple xs => go_list xs
  | AstBlock stmts tail => app (go_list stmts) (collect_calls_in mod_prefix targets tail)
  | AstApp f args => app (collect_calls_in mod_prefix targets f) (go_list args)
  | AstImplicitApp f args => app (collect_calls_in mod_prefix targets f) (go_list args)
  | AstLam n ty body =>
      let targets' := filter (fun s => negb (String.eqb s n)) targets in
      app (collect_calls_in mod_prefix targets ty) (collect_calls_in mod_prefix targets' body)
  | AstPi n ty ret _ =>
      let targets' := filter (fun s => negb (String.eqb s n)) targets in
      app (collect_calls_in mod_prefix targets ty) (collect_calls_in mod_prefix targets' ret)
  | AstDo e args => app (collect_calls_in mod_prefix targets e) (go_list args)
  | AstHandle e _ hs => app (collect_calls_in mod_prefix targets e) (go_pairs hs)
  | AstLet _ v | AstVar _ v | AstAssign _ v => collect_calls_in mod_prefix targets v
  | AstBox e _ | AstUnbox e => collect_calls_in mod_prefix targets e
  | AstIf c th el =>
      app (collect_calls_in mod_prefix targets c)
          (app (collect_calls_in mod_prefix targets th)
               (collect_calls_in mod_prefix targets el))
  | AstDef n _ ps ret body _ =>
      let targets' := filter (fun s => negb (String.eqb s n)) targets in
      app (go_pairs ps)
          (app (collect_calls_in mod_prefix targets ret)
               (collect_calls_in mod_prefix targets' body))
  | AstFunTy _ ps ret _ => app (go_pairs ps) (collect_calls_in mod_prefix targets ret)
  | AstMatch scrut cases => app (collect_calls_in mod_prefix targets scrut) (go_cases cases)
  | AstExtension _ _ tgt meths => app (collect_calls_in mod_prefix targets tgt) (go_list meths)
  | AstModule _ ps seal body =>
      app (go_pairs ps)
          (app (match seal with Some s => collect_calls_in mod_prefix targets s | None => [] end)
               (go_list body))
  | AstSignature _ ds => go_list ds
  | AstFunctorApp f args => app (collect_calls_in mod_prefix targets f) (go_list args)
  | AstModTy ex => go_pairs ex
  | AstSigVal _ _ ps ret _ => app (go_pairs ps) (collect_calls_in mod_prefix targets ret)
  | AstTypeDecl _ (Some ty) => collect_calls_in mod_prefix targets ty
  | AstSigWith s eqs => app (collect_calls_in mod_prefix targets s) (go_pairs eqs)
  | AstPack m s => app (collect_calls_in mod_prefix targets m) (collect_calls_in mod_prefix targets s)
  | AstUnpack n s e b =>
      let targets' := filter (fun s0 => negb (String.eqb s0 n)) targets in
      app (collect_calls_in mod_prefix targets s)
          (app (collect_calls_in mod_prefix targets e)
               (collect_calls_in mod_prefix targets' b))
  | _ => []
  end.

Definition direct_callees (mod_prefix : option string) (defs : list DefInfo)
    (fn : string) : list string :=
  let targets := map def_name defs in
  match find (fun d => String.eqb (def_name d) fn) defs with
  | Some d => collect_calls_in mod_prefix targets (def_body d)
  | None => []
  end.

(* Transitive reachability in >= 1 steps, structurally bounded by [rem]. *)
Fixpoint reach_steps (rem : list DefInfo) (mod_prefix : option string)
    (defs : list DefInfo) (visited frontier : list string) {struct rem} : list string :=
  match rem with
  | [] => visited
  | _ :: rest =>
      let nexts := flat_map (direct_callees mod_prefix defs) frontier in
      let fresh := filter (fun n => negb (str_in n visited)) nexts in
      match fresh with
      | [] => visited
      | _ => reach_steps rest mod_prefix defs (app fresh visited) fresh
      end
  end.

Definition reachable_ge1 (mod_prefix : option string) (defs : list DefInfo)
    (fn : string) : list string :=
  let first := direct_callees mod_prefix defs fn in
  reach_steps defs mod_prefix defs first first.

(* True iff [fn] participates in a cycle (direct or mutual recursion). *)
Definition is_recursive_in (mod_prefix : option string) (defs : list DefInfo)
    (fn : string) : bool :=
  str_in fn (reachable_ge1 mod_prefix defs fn).

(* All functions in the same SCC as [fn] (mutually reachable with [fn]). *)
Definition scc_of (mod_prefix : option string) (defs : list DefInfo)
    (fn : string) : list DefInfo :=
  let from_fn := reachable_ge1 mod_prefix defs fn in
  if negb (str_in fn from_fn) then []
  else
    filter
      (fun d =>
         let g := def_name d in
         andb (str_in g from_fn) (str_in fn (reachable_ge1 mod_prefix defs g)))
      defs.

(* Check that every call in [t] to any function [g] in [scc] strictly decreases
   [g]'s `decreases` tuple below [cur_decreases] under the path-sensitive [ctx].
   A bare (unapplied) reference to a member of [scc] is rejected as non-decreasing. *)
Fixpoint check_calls_in_scc (mod_prefix : option string) (scc : list DefInfo)
    (cur_decreases : list AST) (ctx : TermCtx) (t : AST) {struct t} : bool :=
  let scc_names := map def_name scc in
  let find_scc (n : string) := find (fun d => String.eqb (def_name d) n) scc in
  let drop_scc (n : string) := filter (fun d => negb (String.eqb (def_name d) n)) scc in
  match t with
  | AstSpan _ inner => check_calls_in_scc mod_prefix scc cur_decreases ctx inner
  | AstRef n => negb (str_in n scc_names)
  | AstUniverse _ | AstStringLit _ | AstIntLit _ | AstBoolLit _
  | AstMeta _ | AstError _ | AstImport _ _ _ _ | AstEnum _ _ _ | AstRecord _ _ _
  | AstFileImport _ _ =>
      true
  | AstTuple elems => forallb (check_calls_in_scc mod_prefix scc cur_decreases ctx) elems
  | AstBlock stmts tail =>
      let fix go (c : TermCtx) (ls : list AST) : bool :=
        match ls with
        | [] => check_calls_in_scc mod_prefix scc cur_decreases c tail
        | s :: rest =>
            let s_ok := check_calls_in_scc mod_prefix scc cur_decreases c s in
            let c' :=
              match strip_ast_span s with
              | AstLet n v =>
                  let c0 := invalidate_var n c in
                  add_eq n v c0
              | AstVar n _ => invalidate_var n c
              | AstAssign n _ => invalidate_var n c
              | _ => c
              end
            in
            andb s_ok (go c' rest)
        end
      in go ctx stmts
  | AstApp f args =>
      let args_ok := forallb (check_calls_in_scc mod_prefix scc cur_decreases ctx) args in
      match callee_name_matches mod_prefix f with
      | Some cname =>
          match find_scc cname with
          | Some callee =>
              let rho := zip_params_args (def_params callee) args in
              let callee_meas := map (subst_measure_expr rho) (def_decreases callee) in
              andb args_ok (lex_lt ctx callee_meas cur_decreases)
          | None =>
              andb (check_calls_in_scc mod_prefix scc cur_decreases ctx f) args_ok
          end
      | None =>
          andb (check_calls_in_scc mod_prefix scc cur_decreases ctx f) args_ok
      end
  | AstImplicitApp f args =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx f)
           (forallb (check_calls_in_scc mod_prefix scc cur_decreases ctx) args)
  | AstLam n ty body =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx ty)
           (check_calls_in_scc mod_prefix (drop_scc n) cur_decreases (invalidate_var n ctx) body)
  | AstPi n ty ret _ =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx ty)
           (check_calls_in_scc mod_prefix (drop_scc n) cur_decreases (invalidate_var n ctx) ret)
  | AstDo e args =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx e)
           (forallb (check_calls_in_scc mod_prefix scc cur_decreases ctx) args)
  | AstHandle e _ hs =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx e)
           (forallb (fun p => check_calls_in_scc mod_prefix scc cur_decreases ctx (snd p)) hs)
  | AstLet _ v | AstVar _ v | AstAssign _ v =>
      check_calls_in_scc mod_prefix scc cur_decreases ctx v
  | AstBox e _ | AstUnbox e =>
      check_calls_in_scc mod_prefix scc cur_decreases ctx e
  | AstFieldAccess e fld =>
      match mod_prefix, strip_ast_span e with
      | Some m, AstRef m' =>
          if andb (String.eqb m m') (str_in fld scc_names) then false
          else check_calls_in_scc mod_prefix scc cur_decreases ctx e
      | _, _ => check_calls_in_scc mod_prefix scc cur_decreases ctx e
      end
  | AstIf c th el =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx c)
           (andb (check_calls_in_scc mod_prefix scc cur_decreases (assume_cond c true ctx) th)
                 (check_calls_in_scc mod_prefix scc cur_decreases (assume_cond c false ctx) el))
  | AstDef n _ ps ret body _ =>
      let in_ps := forallb (fun p => check_calls_in_scc mod_prefix scc cur_decreases ctx (snd p)) ps in
      let in_ret := check_calls_in_scc mod_prefix scc cur_decreases ctx ret in
      let scc' := drop_scc n in
      let ctx' := invalidate_vars (n :: map fst ps) ctx in
      andb in_ps (andb in_ret (check_calls_in_scc mod_prefix scc' cur_decreases ctx' body))
  | AstFunTy _ ps ret _ =>
      andb (forallb (fun p => check_calls_in_scc mod_prefix scc cur_decreases ctx (snd p)) ps)
           (check_calls_in_scc mod_prefix scc cur_decreases ctx ret)
  | AstMatch scrut cases =>
      let scrut_ok := check_calls_in_scc mod_prefix scc cur_decreases ctx scrut in
      let scrut' := strip_ast_span scrut in
      let case_ok :=
        forallb
          (fun c =>
             let ctx_c :=
               match fst c with
               | PatWildcard => ctx
               | PatVar n => invalidate_var n ctx
               | PatConstructor _ vs =>
                   let c0 := invalidate_vars vs ctx in
                   fold_left (fun acc v => add_lt (AstRef v) scrut' acc) vs c0
               end
             in
             check_calls_in_scc mod_prefix scc cur_decreases ctx_c (snd c))
          cases
      in andb scrut_ok case_ok
  | AstExtension _ _ tgt meths =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx tgt)
           (forallb (check_calls_in_scc mod_prefix scc cur_decreases ctx) meths)
  | AstModule _ ps seal body =>
      andb (forallb (fun p => check_calls_in_scc mod_prefix scc cur_decreases ctx (snd p)) ps)
           (andb (match seal with Some s => check_calls_in_scc mod_prefix scc cur_decreases ctx s | None => true end)
                 (forallb (check_calls_in_scc mod_prefix scc cur_decreases ctx) body))
  | AstSignature _ decls =>
      forallb (check_calls_in_scc mod_prefix scc cur_decreases ctx) decls
  | AstFunctorApp f args =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx f)
           (forallb (check_calls_in_scc mod_prefix scc cur_decreases ctx) args)
  | AstModTy exports =>
      forallb (fun p => check_calls_in_scc mod_prefix scc cur_decreases ctx (snd p)) exports
  | AstSigVal _ _ ps ret _ =>
      andb (forallb (fun p => check_calls_in_scc mod_prefix scc cur_decreases ctx (snd p)) ps)
           (check_calls_in_scc mod_prefix scc cur_decreases ctx ret)
  | AstTypeDecl _ (Some ty) => check_calls_in_scc mod_prefix scc cur_decreases ctx ty
  | AstTypeDecl _ None => true
  | AstSigWith s eqs =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx s)
           (forallb (fun p => check_calls_in_scc mod_prefix scc cur_decreases ctx (snd p)) eqs)
  | AstPack m s =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx m)
           (check_calls_in_scc mod_prefix scc cur_decreases ctx s)
  | AstUnpack n s e b =>
      andb (check_calls_in_scc mod_prefix scc cur_decreases ctx s)
           (andb (check_calls_in_scc mod_prefix scc cur_decreases ctx e)
                 (check_calls_in_scc mod_prefix (drop_scc n) cur_decreases (invalidate_var n ctx) b))
  end.

(* Single-function termination check (direct recursion). *)
Definition check_terminates (fn : string) (ps : list (string * AST)) (body : AST) : bool :=
  let info := def_info_of fn ps body [] in
  if negb (is_recursive_in None [info] fn) then true
  else check_calls_in_scc None [info] (def_decreases info) (initial_ctx_for_params ps) body.

(* Collect top-level defs in a block or module body. *)
Fixpoint collect_block_defs (stmts : list AST) {struct stmts} : list DefInfo :=
  match stmts with
  | [] => []
  | s :: rest =>
      match strip_ast_span s with
      | AstDef n _ ps _ body effs =>
          def_info_of n ps body effs :: collect_block_defs rest
      | _ => collect_block_defs rest
      end
  end.

Fixpoint effect_has_open_var (ps : EffectSet) {struct ps} : bool :=
  match ps with
  | [] => false
  | EffectRowVar _ :: _ => true
  | _ :: rest => effect_has_open_var rest
  end.

(* Check all mutually recursive SCCs in a block or module.
   Returns [Some err] on the first failing recursive function without [div]
   (unannotated functions with open effect rows infer [div]). *)
Definition check_scope_termination (mod_prefix : option string) (stmts : list AST)
  : option string :=
  let defs := collect_block_defs stmts in
  let fix go (ds : list DefInfo) : option string :=
    match ds with
    | [] => None
    | d :: rest =>
        let fn := def_name d in
        let scc := scc_of mod_prefix defs fn in
        match scc with
        | [] => go rest
        | _ =>
            if orb (orb (effect_has_div (def_effs d)) (effect_has_open_var (def_effs d)))
                   (check_calls_in_scc mod_prefix scc (def_decreases d)
                      (initial_ctx_for_params (def_param_tys d)) (def_body d))
            then go rest
            else Some ("Termination check failed: recursive function '" ++ fn ++ "' must declare the 'div' effect")%string
        end
    end
  in go defs.

(* ========================================================================== *)
(* Basic Soundness Properties (proved in Rocq, no axioms)                     *)
(* ========================================================================== *)

Lemma strip_ast_span_idem : forall t, strip_ast_span (strip_ast_span t) = strip_ast_span t.
Proof.
  induction t; simpl; try reflexivity. exact IHt.
Qed.

Lemma ast_eqb_strip_r : forall a b, ast_eqb a (strip_ast_span b) = ast_eqb a b.
Proof.
  fix IH 1. intros a b.
  destruct a; simpl; try reflexivity.
  all: try (rewrite strip_ast_span_idem; reflexivity).
  apply IH.
Qed.

Lemma term_le_refl_simple : forall ctx x, term_le ctx (AstRef x) (AstRef x) = true.
Proof.
  intros ctx x. unfold term_le. simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma lex_lt_nil : forall ctx ys, lex_lt ctx [] ys = false.
Proof.
  intros ctx ys. reflexivity.
Qed.

Lemma filter_removes_str : forall x xs,
  str_in x (filter (fun s => negb (String.eqb s x)) xs) = false.
Proof.
  intros x xs. induction xs as [|y rest IH]; simpl; [reflexivity|].
  destruct (String.eqb y x) eqn:E; simpl.
  - exact IH.
  - rewrite String.eqb_sym in E. rewrite E. exact IH.
Qed.

Lemma invalidate_var_removes_pos : forall x ctx,
  str_in x (ctx_pos (invalidate_var x ctx)) = false.
Proof. intros x ctx. unfold invalidate_var. simpl. apply filter_removes_str. Qed.

Lemma invalidate_var_removes_nonneg : forall x ctx,
  str_in x (ctx_nonneg (invalidate_var x ctx)) = false.
Proof. intros x ctx. unfold invalidate_var. simpl. apply filter_removes_str. Qed.

Lemma invalidate_var_removes_nonempty : forall x ctx,
  str_in x (ctx_nonempty (invalidate_var x ctx)) = false.
Proof. intros x ctx. unfold invalidate_var. simpl. apply filter_removes_str. Qed.

Lemma lex_lt_irrefl_ref_empty : forall x,
  lex_lt empty_term_ctx [AstRef x] [AstRef x] = false.
Proof.
  intro x. unfold lex_lt, term_lt, term_le, term_lt_direct, resolve_expr, known_lt.
  simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma term_lt_int_sub_requires_pos : forall x,
  term_lt empty_term_ctx (AstApp (AstRef "int_sub") [AstRef x; AstIntLit 1]) (AstRef x) = false.
Proof.
  intro x. unfold term_lt, term_lt_direct, resolve_expr, known_lt, known_ge_nat.
  simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma term_lt_int_sub_with_pos : forall x,
  term_lt (add_pos x empty_term_ctx) (AstApp (AstRef "int_sub") [AstRef x; AstIntLit 1]) (AstRef x) = true.
Proof.
  intro x. unfold term_lt, term_lt_direct, resolve_expr, known_lt, known_ge_nat, str_in.
  simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma term_lt_advance_requires_nonempty : forall xs,
  term_lt empty_term_ctx (AstApp (AstRef "advance") [AstRef xs]) (AstRef xs) = false.
Proof.
  intro xs. unfold term_lt, term_lt_direct, resolve_expr, known_lt, str_in.
  simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma term_lt_advance_with_nonempty : forall xs,
  term_lt (add_nonempty xs empty_term_ctx) (AstApp (AstRef "advance") [AstRef xs]) (AstRef xs) = true.
Proof.
  intro xs. unfold term_lt, term_lt_direct, resolve_expr, known_lt, str_in.
  simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma term_lt_ord_pred_with_pos : forall o,
  term_lt (add_pos o (add_ordinal o empty_term_ctx)) (AstApp (AstRef "ord_pred") [AstRef o]) (AstRef o) = true.
Proof.
  intro o. unfold term_lt, term_lt_direct, resolve_expr, known_lt, str_in.
  simpl. rewrite String.eqb_refl. reflexivity.
Qed.
