From Stdlib Require Import Strings.String.
From Stdlib Require Import List.
From Stdlib Require Import Arith.PeanoNat.
From Stdlib Require Import Arith.Wf_nat.
From Stdlib Require Import Lia.
Import ListNotations.
Open Scope string_scope.
Require Import Chester.CST.
Require Import Chester.Scope.

Fixpoint split_at_eq (acc : list CST) (ls : list CST) : option (list CST * list CST) :=
  match ls with
  | [] => None
  | Symbol "=" _ :: rest => Some (rev acc, rest)
  | x :: rest => split_at_eq (x :: acc) rest
  end.

Fixpoint collapse_apps_aux (elems : list CST) (acc : list CST) : list CST :=
  match elems with
  | [] => rev acc
  | Symbol "." _ :: Symbol field span :: rest =>
      match acc with
      | expr :: acc_rest => collapse_apps_aux rest (FieldAccessCST expr field span :: acc_rest)
      | [] => collapse_apps_aux rest (Symbol field span :: Symbol "." empty_span :: [])
      end
  | Tuple args span :: rest =>
      match acc with
      | Symbol kw _ :: acc_rest =>
          (* Keep type punctuation (`:`, `->`) and control keywords from becoming AppCST. *)
          if orb (eqb kw "then") (orb (eqb kw "else") (orb (eqb kw "case") (orb (eqb kw "if") (orb (eqb kw "match") (orb (eqb kw "=>") (orb (eqb kw "=") (orb (eqb kw ":") (orb (eqb kw "->") (orb (eqb kw "unpack") (eqb kw "pack")))))))))) then
            collapse_apps_aux rest (Tuple args span :: acc)
          else
            collapse_apps_aux rest (AppCST (Symbol kw empty_span) args span :: acc_rest)
      | func :: acc_rest => collapse_apps_aux rest (AppCST func args span :: acc_rest)
      | [] => collapse_apps_aux rest (Tuple args span :: [])
      end
  | ListLiteral targs tspan :: rest =>
      match acc with
      | Symbol name sp :: acc_rest =>
          (* `[]` is only list literals or implicit apps (def f[T], f[A]).
             Keep list literals after binders/punct. Effect rows use `/ {e}` (Block). *)
          if orb (eqb name "=") (orb (eqb name ":") (orb (eqb name "/") (orb (eqb name "return")
                (orb (eqb name "=>") (orb (eqb name ",") (eqb name ";")))))) then
            collapse_apps_aux rest (ListLiteral targs tspan :: Symbol name sp :: acc_rest)
          else
            collapse_apps_aux rest (ImplicitAppCST (Symbol name sp) targs tspan :: acc_rest)
      | expr :: acc_rest => collapse_apps_aux rest (ImplicitAppCST expr targs tspan :: acc_rest)
      | [] => collapse_apps_aux rest (ListLiteral targs tspan :: [])
      end
  | x :: rest => collapse_apps_aux rest (x :: acc)
  end.
Definition collapse_apps elems := collapse_apps_aux elems [].

Definition op_to_fn (op : string) : string :=
  if string_dec op "+" then "int_add"
  else if string_dec op "-" then "int_sub"
  else if string_dec op "*" then "int_mul"
  else if string_dec op "/" then "int_div"
  else if string_dec op "%" then "int_mod"
  else if string_dec op "<" then "int_lt"
  else if string_dec op ">" then "int_gt"
  else if string_dec op "<=" then "int_le"
  else if string_dec op ">=" then "int_ge"
  else if string_dec op "==" then "int_eq"
  else if string_dec op "!=" then "int_ne"
  else op.

Definition op_prec (op : string) : option nat :=
  if string_dec op "+" then Some 10
  else if string_dec op "-" then Some 10
  else if string_dec op "*" then Some 20
  else if string_dec op "/" then Some 20
  else if string_dec op "%" then Some 20
  else if string_dec op "<" then Some 5
  else if string_dec op ">" then Some 5
  else if string_dec op "<=" then Some 5
  else if string_dec op ">=" then Some 5
  else if string_dec op "==" then Some 5
  else if string_dec op "!=" then Some 5
  else None.

Definition OpEnv := list (string * nat).

Fixpoint lookup_op_prec_env (op : string) (env : OpEnv) : option nat :=
  match env with
  | [] => op_prec op
  | (o, p) :: rest =>
      if string_dec o op then Some p else lookup_op_prec_env op rest
  end.

Fixpoint upsert_op (op : string) (prec : nat) (env : OpEnv) : OpEnv :=
  (op, prec) ::
    filter (fun e => if string_dec (fst e) op then false else true) env.

Definition default_op_prec : nat := 10.

Definition parse_infix_rel (rest : list CST) : option (string * string * string) :=
  match rest with
  | Symbol op _ :: Symbol rel _ :: Symbol ref_op _ :: _ =>
      Some (op, rel, ref_op)
  | Symbol op _ :: _ => Some (op, "default", "")
  | _ => None
  end.

Definition infix_prec_from_rel (rel ref_op : string) (op_env : OpEnv) : nat :=
  if string_dec rel "same_as" then
    match lookup_op_prec_env ref_op op_env with Some p => p | None => default_op_prec end
  else if string_dec rel "tighter_than" then
    match lookup_op_prec_env ref_op op_env with Some p => S p | None => default_op_prec end
  else default_op_prec.

Definition parse_primary (elems : list CST) : option (CST * list CST) :=
  match elems with
  | e :: rest => Some (e, rest)
  | [] => None
  end.

Lemma infix_lt_rest1 : forall (op : string) (sp : Span) (atom : CST) (elems rest rest1 : list CST),
  elems = Symbol op sp :: rest ->
  rest = atom :: rest1 ->
  length rest1 < length elems.
Proof.
  intros op sp atom elems rest rest1 Heq Hrest. subst. simpl. lia.
Qed.

Lemma infix_lt_rest2 : forall (op : string) (sp : Span) (atom : CST) (elems rest rest1 rest2 : list CST),
  elems = Symbol op sp :: rest ->
  rest = atom :: rest1 ->
  length rest2 <= length rest1 ->
  length rest2 < length elems.
Proof.
  intros op sp atom elems rest rest1 rest2 Heq Hrest Hle. subst. simpl in *. lia.
Qed.

Lemma infix_le_final : forall (op : string) (sp : Span) (atom : CST) (rest rest1 rest2 final_rest : list CST),
  rest = atom :: rest1 ->
  length rest2 <= length rest1 ->
  length final_rest <= length rest2 ->
  length final_rest <= length (Symbol op sp :: rest).
Proof.
  intros op sp atom rest rest1 rest2 final_rest Hrest Hle1 Hle2. subst. simpl in *. lia.
Qed.

Fixpoint parse_infix_loop_acc (op_env : OpEnv) (lhs : CST) (elems : list CST)
    (H : Acc lt (length elems)) (min_prec : nat) (span : Span) {struct H}
  : { res : CST * list CST | length (snd res) <= length elems } :=
  match elems as es return (elems = es -> { res : CST * list CST | length (snd res) <= length es }) with
  | Symbol op sp :: rest => fun Heq =>
      match lookup_op_prec_env op op_env with
      | Some prec =>
          if Nat.leb prec min_prec then
            exist _ (lhs, Symbol op sp :: rest) (Nat.le_refl _)
          else
            match rest as rs return (rest = rs -> { res : CST * list CST | length (snd res) <= length (Symbol op sp :: rest) }) with
            | atom :: rest1 => fun Hrest =>
                let Hlt1 := infix_lt_rest1 op sp atom elems rest rest1 Heq Hrest in
                let '(exist _ p1 Hle1) :=
                  parse_infix_loop_acc op_env atom rest1 (Acc_inv H Hlt1) (Nat.add prec 1) span in
                let new_lhs := AppCST (Symbol (op_to_fn op) sp) [lhs; fst p1] span in
                let Hlt2 := infix_lt_rest2 op sp atom elems rest rest1 (snd p1) Heq Hrest Hle1 in
                let '(exist _ p2 Hle2) :=
                  parse_infix_loop_acc op_env new_lhs (snd p1) (Acc_inv H Hlt2) min_prec span in
                exist _ p2 (infix_le_final op sp atom rest rest1 (snd p1) (snd p2) Hrest Hle1 Hle2)
            | [] => fun _ => exist _ (lhs, Symbol op sp :: rest) (Nat.le_refl _)
            end eq_refl
      | None => exist _ (lhs, Symbol op sp :: rest) (Nat.le_refl _)
      end
  | es => fun _ => exist _ (lhs, es) (Nat.le_refl _)
  end eq_refl.

Definition parse_infix_rhs (op_env : OpEnv) (min_prec : nat) (elems : list CST) (span : Span)
  : option (CST * list CST) :=
  match parse_primary elems with
  | Some (atom, rest) =>
      Some (proj1_sig (parse_infix_loop_acc op_env atom rest (Wf_nat.lt_wf (length rest)) min_prec span))
  | None => None
  end.

Definition parse_infix_chain (op_env : OpEnv) (elems : list CST) (span : Span) : option CST :=
  (* Require full consumption: a leftover means this SeqOf is a statement/form
     (e.g. `def f(): T / [e] = ...`) that merely contains an infix token, not a
     pure infix expression. Dropping leftovers previously turned such defs into
     a lone `Symbol "def"`. *)
  match parse_infix_rhs op_env 0 elems span with
  | Some (cst, []) => Some cst
  | Some (_, _ :: _) => None
  | None => None
  end.

Definition has_infix_op (op_env : OpEnv) (elems : list CST) : bool :=
  existsb
    (fun c =>
       match c with
       | Symbol op _ => match lookup_op_prec_env op op_env with Some _ => true | None => false end
       | _ => false
       end)
    elems.

Definition try_parse_infix (op_env : OpEnv) (elems : list CST) (span : Span) : option CST :=
  if has_infix_op op_env elems then
    match parse_infix_chain op_env elems span with
    | Some cst => Some cst
    | None =>
        match parse_infix_chain op_env (collapse_apps elems) span with
        | Some cst => Some cst
        | None => None
        end
    end
  else None.

(** Split a trailing effect-row annotation `T / {e1, e2}` from a type SeqOf.
    Effect rows use braces (Block). Returns (ret_ty, effect names). *)
Definition split_ty_effect_row (tys : list CST) (span : Span) : (CST * option (list string)) :=
  let fix names_of_cst (c : CST) {struct c} : list string :=
    let fix go_list (es : list CST) : list string :=
      match es with
      | [] => []
      | x :: rest => app (names_of_cst x) (go_list rest)
      end
    in
    match c with
    | Symbol n _ => [n]
    | SeqOf inner _ => go_list inner
    | _ => []
    end
  in
  let names_of_block (b : CST) : list string :=
    match b with
    | Block stmts tail _ =>
        let tail_es :=
          match tail with
          | Symbol u _ => if string_dec u "Unit" then [] else [tail]
          | Tuple [] _ => []
          | _ => [tail]
          end
        in
        flat_map names_of_cst (app stmts tail_es)
    | _ => []
    end
  in
  let pack_ret (ret_rev : list CST) : CST :=
    match rev ret_rev with
    | [] => Symbol "Unit" span
    | [t] => t
    | xs => SeqOf xs span
    end
  in
  match rev tys with
  | Block _ _ _ as b :: Symbol "/" _ :: ret_rev =>
      (pack_ret ret_rev, Some (names_of_block b))
  | _ =>
      let ret :=
        match tys with
        | [] => Symbol "Unknown" span
        | [t] => t
        | _ => SeqOf tys span
        end
      in (ret, None)
  end.

(** Encode declared effect row on a return type for the elaborator.
    [Some []] represents an explicit closed empty row `/ {}` (pure/total);
    [None] represents an unannotated return type. *)
Definition with_effect_row (ret : CST) (effs : option (list string)) (span : Span) : CST :=
  match effs with
  | None => ret
  | Some es =>
      let eff_syms := map (fun n => Symbol n span) es in
      AppCST (Symbol "#effect_row" span) [ret; ListLiteral eff_syms span] span
  end.

Fixpoint extract_import_syms_from_block (stmts : list CST) : list string :=
  match stmts with
  | [] => []
  | Symbol n _ :: xs => n :: extract_import_syms_from_block xs
  | _ :: xs => extract_import_syms_from_block xs
  end.

Definition extract_import_syms (rest : list CST) : list string :=
  match rest with
  | [] => []
  | [Block syms _ _] => extract_import_syms_from_block syms
  | Block syms _ _ :: _ => extract_import_syms_from_block syms
  | _ => []
  end.

(** Split a token list at the first top-level [kw], returning the elements
    before it and the elements after it. *)
Definition split_at_kw (kw : string) (ls : list CST)
    : option (list CST * list CST) :=
  let fix go (acc : list CST) (xs : list CST) {struct xs}
      : option (list CST * list CST) :=
    match xs with
    | [] => None
    | x :: rest =>
        match x with
        | Symbol s _ =>
            if string_dec s kw then Some (rev acc, rest) else go (x :: acc) rest
        | _ => go (x :: acc) rest
        end
    end in
  go [] ls.

(** Split at the [else] that belongs to the current conditional: nested `if`s
    in the then-branch are skipped together with their own [else]. *)
Definition split_else (ls : list CST) : option (list CST * list CST) :=
  let fix go (depth : nat) (acc : list CST) (xs : list CST) {struct xs}
      : option (list CST * list CST) :=
    match xs with
    | [] => None
    | x :: rest =>
        match x with
        | Symbol "if" _ => go (S depth) (x :: acc) rest
        | Symbol "else" _ =>
            match depth with
            | 0 => Some (rev acc, rest)
            | S d => go d (x :: acc) rest
            end
        | _ => go depth (x :: acc) rest
        end
    end in
  go 0 [] ls.

(** Pack the tokens of one part of a conditional back into a single CST. *)
Definition seq_or_single (es : list CST) (span : Span) : CST :=
  match es with
  | [] => Tuple [] span
  | [x] => x
  | _ => SeqOf es span
  end.

(** Condition part: a parenthesised group `(n < 2)` parses as a one-element
    [Tuple], which cannot be a tuple literal in condition position, so unwrap it
    back into an expression sequence. *)
Definition cond_cst (es : list CST) (span : Span) : CST :=
  match es with
  | [Tuple inner sp] => seq_or_single inner sp
  | _ => seq_or_single es span
  end.

(** Recognise `if <cond> then <then> [else <else>]`. Each part may span several
    tokens (`if n < 2 then ...`), and is left as a [SeqOf] when it does so that
    [expand_cst] can expand infix operators inside it. A missing [else] branch
    is the unit value, matching the old behaviour. *)
Definition expand_if (elems : list CST) (span : Span) : option CST :=
  match elems with
  | Symbol "if" _ :: rest =>
      match split_at_kw "then" rest with
      | None => None
      | Some (cond_elems, after_then) =>
          match split_else after_then with
          | None =>
              Some (IfCST (cond_cst cond_elems span)
                (seq_or_single after_then span) (Tuple [] span) span)
          | Some (then_elems, else_elems) =>
              Some (IfCST (cond_cst cond_elems span)
                (seq_or_single then_elems span) (seq_or_single else_elems span)
                span)
          end
      end
  | _ => None
  end.

Fixpoint split_at_arrow (acc : list CST) (ls : list CST) : option (list CST * list CST) :=
  match ls with
  | [] => None
  | Symbol "->" _ :: rest => Some (rev acc, rest)
  | x :: rest => split_at_arrow (x :: acc) rest
  end.

Definition parse_ty_binder (a : CST) : string * CST :=
  match a with
  | Symbol n _ => (n, Symbol "Any" empty_span)
  | SeqOf (Symbol n _ :: Symbol ":" _ :: rest) sp =>
      (n, match rest with [] => Symbol "Any" empty_span | [t] => t | _ => SeqOf rest sp end)
  | SeqOf (Symbol n _ :: AppCST (Symbol ":" _) ty_args _ :: rest) sp =>
      let ty :=
        match rest with
        | [] => match ty_args with [t] => t | _ => Tuple ty_args empty_span end
        | _ => SeqOf (Tuple ty_args empty_span :: rest) sp
        end
      in
      (n, ty)
  | _ => ("_", a)
  end.

Fixpoint binders_to_lam (bs : list (string * CST)) (ret : CST) (span : Span) : CST :=
  match bs with
  | [] => ret
  | (n, ty) :: rest => LamCST n (Some ty) (binders_to_lam rest ret span) span
  end.

Definition expand_arrow_type (lhs : list CST) (rhs : list CST) (span : Span) : option CST :=
  let ret := match rhs with [] => Tuple [] span | [r] => r | _ => SeqOf rhs span end in
  match lhs with
  | [Tuple params _] => Some (binders_to_lam (map parse_ty_binder params) ret span)
  | [ty] => Some (LamCST "_" (Some ty) ret span)
  | _ => None
  end.

Fixpoint expand_seq_expr (op_env : OpEnv) (elems : list CST) (span : Span) : CST :=
  (* A leading `if` is a conditional, never an infix chain; its parts may
     themselves be infix expressions, so the condition must be gathered before
     infix parsing gets a chance to absorb it. *)
  match expand_if elems span with
  | Some if_cst => if_cst
  | None =>
  match try_parse_infix op_env elems span with
  | Some infix_cst => infix_cst
  | None =>
  let collapsed := collapse_apps elems in
  match expand_if collapsed span with
  | Some if_cst => if_cst
  | None =>
      match collapsed with
      | [] => Tuple [] span
      | [x] => x
      | Symbol "\" _ :: Symbol arg _ :: Symbol "=>" _ :: body =>
          let body_cst := match body with | [] => Tuple [] span | [x] => x | _ => SeqOf body span end in
          LamCST arg None body_cst span
      | Symbol "match" _ :: expr :: Block cases tail _ :: [] =>
          (* Extract case branches into PatternCST * CST pairs.
             Bodies are left as SeqOf so expand_cst can recurse into them later.
             We CANNOT call expand_seq_expr env here (same fixpoint) — Coq forbids it. *)
          let all_cases := match tail with
                           | Symbol u _ => if string_dec u "Unit" then cases else app cases [tail]
                           | _ => app cases [tail]
                           end in
          let fix extract_vars (args : list CST) : list string :=
            match args with
            | [] => []
            | Symbol vname _ :: rest => vname :: extract_vars rest
            | _ :: rest => extract_vars rest
            end
          in
          let fix extract_cases (cs : list CST) : list (PatternCST * CST) :=
            match cs with
            | [] => []
            (* case _ => body *)
            | SeqOf (Symbol "case" _ :: Symbol "_" _ :: Symbol "=>" _ :: body) sp :: rest =>
                let body_cst := match body with
                  | [] => Tuple [] sp
                  | [b] => b
                  | _ => SeqOf body sp
                  end in
                (PatWildcardCST sp, body_cst) :: extract_cases rest
            (* case Ctor.Variant => body *)
            | SeqOf (Symbol "case" _ :: FieldAccessCST (Symbol _ _) vname _ :: Symbol "=>" _ :: body) sp :: rest =>
                let body_cst := match body with
                  | [] => Tuple [] sp
                  | [b] => b
                  | _ => SeqOf body sp
                  end in
                (PatConstructorCST vname [] sp, body_cst) :: extract_cases rest
            (* case Constructor(vars...) => body  -- field-access form: Ctor.Variant(vars) *)
            | SeqOf (Symbol "case" _ ::
                     FieldAccessCST (Symbol _ _) vname _ ::
                     Tuple args _ ::
                     Symbol "=>" _ :: body) sp :: rest =>
                let body_cst := match body with
                  | [] => Tuple [] sp
                  | [b] => b
                  | _ => SeqOf body sp
                  end in
                (PatConstructorCST vname (extract_vars args) sp, body_cst) :: extract_cases rest
            (* case Constructor(vars...) => body *)
            | SeqOf (Symbol "case" _ ::
                     AppCST (Symbol vname _) args _ ::
                     Symbol "=>" _ :: body) sp :: rest =>
                let body_cst := match body with
                  | [] => Tuple [] sp
                  | [b] => b
                  | _ => SeqOf body sp
                  end in
                (PatConstructorCST vname (extract_vars args) sp, body_cst) :: extract_cases rest
            (* case VarName => body  (bare name: could be wildcard-like binding) *)
            | SeqOf (Symbol "case" _ :: Symbol vname _ :: Symbol "=>" _ :: body) sp :: rest =>
                let body_cst := match body with
                  | [] => Tuple [] sp
                  | [b] => b
                  | _ => SeqOf body sp
                  end in
                (* "_" is wildcard; anything else is a variable binding *)
                let pat := if string_dec vname "_"
                           then PatWildcardCST sp
                           else PatVarCST vname sp in
                (pat, body_cst) :: extract_cases rest
            | _ :: rest => extract_cases rest
            end
          in
          MatchCST expr (extract_cases all_cases) span
      | Symbol "pack" _ :: m :: Symbol "as" _ :: sig :: [] =>
          PackCST m sig span
      | Symbol "perform" _ :: AppCST op args _ :: [] => DoCST op args span
      | Symbol "box" _ :: rest =>
          match rest with
          | [e] => BoxCST e span
          | _ => BoxCST (SeqOf rest span) span
          end
      | Symbol "unbox" _ :: rest =>
          match rest with
          | [e] => UnboxCST e span
          | _ => UnboxCST (SeqOf rest span) span
          end
      | Symbol "handle" _ :: rest_h =>
          (* Optional modifiers: handle [shallow] [multishot] {body} with Eff {hs} *)
          let fix take_mods (es : list CST) (sh : bool) (ms : bool)
              : option (bool * bool * list CST) :=
            match es with
            | Symbol "shallow" _ :: rest => take_mods rest true ms
            | Symbol "multishot" _ :: rest => take_mods rest sh true
            | _ => Some (sh, ms, es)
            end
          in
          match take_mods rest_h false false with
          | Some (shallow, multishot,
              Block body_stmts body_tail body_sp
                :: Symbol "with" _ :: Symbol eff _ :: Block h_stmts h_tail h_sp :: []) =>
              let methods_of_block (b_stmts : list CST) (b_tail : CST) : list CST :=
                match b_tail with
                | Symbol u _ => if eqb u "Unit" then b_stmts else app b_stmts [b_tail]
                | _ => app b_stmts [b_tail]
                end
              in
              HandleCST (Block body_stmts body_tail body_sp) eff shallow multishot
                (methods_of_block h_stmts h_tail) span
          | _ => SeqOf collapsed span
          end
      | _ =>
          match split_at_arrow [] collapsed with
          | Some (lhs, rhs) =>
              match expand_arrow_type lhs rhs span with
              | Some arrow_cst => arrow_cst
              | None => SeqOf collapsed span
              end
          | None => SeqOf collapsed span
          end
      end
  end
  end
  end.

Fixpoint expand_cst (fuel: nat) (op_env : OpEnv) (c : CST) {struct fuel} : (CST * OpEnv) :=
  match fuel with
  | 0 => (c, op_env)
  | S fuel' =>
  match c with
  | Block stmts tail span =>
      let fix map_expand (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: rest =>
            let (x', env') := expand_cst fuel' env x in
            let (rest', env'') := map_expand env' rest in
            (x' :: rest', env'')
        end
      in
      let (expanded_stmts, env1) := map_expand op_env stmts in
      let (expanded_tail, env2) := expand_cst fuel' env1 tail in
      
      let fix process_stmts (f2 : nat) (env : OpEnv) (ss : list CST) {struct f2} : (list CST * OpEnv) :=
        match f2 with
        | 0 => (ss, env)
        | S f2' =>
        match ss with
        | [] => ([], env)
        | stmt :: rest =>
            let infix_decl :=
              match stmt with
              | SeqOf (Symbol kwd _ :: rest_seq) _ =>
                  if orb (eqb kwd "infixl") (eqb kwd "infixr") then Some rest_seq else None
              | _ => None
              end
            in
            match infix_decl with
            | Some rest_seq =>
                match parse_infix_rel rest_seq with
                | Some (op, rel, ref_op) =>
                    let prec := infix_prec_from_rel rel ref_op env in
                    process_stmts f2' (upsert_op op prec env) rest
                | None => process_stmts f2' env rest
                end
            | None =>
            let processed_stmt := match stmt with
            | SeqOf (AppCST (Symbol "unpack" _) args _ :: rest_seq) s =>
                (* collapse_apps turns `unpack (X : S)` into AppCST *)
                let pack_of (e : CST) : CST :=
                  match e with
                  | SeqOf (Symbol "pack" _ :: m :: Symbol "as" _ :: sig :: []) sp =>
                      PackCST m sig sp
                  | AppCST (Symbol "pack" _) [m; sig] sp => PackCST m sig sp
                  | _ => e
                  end
                in
                match args, rest_seq with
                | [Tuple [SeqOf (Symbol x _ :: Symbol ":" _ :: sig :: []) _] _],
                  Symbol "=" _ :: e :: Symbol "in" _ :: body :: [] =>
                    UnpackCST x sig (pack_of e) body s
                | [Tuple [SeqOf (Symbol x _ :: Symbol ":" _ :: sig :: []) _] _],
                  Symbol "=" _ :: Symbol "pack" _ :: m :: Symbol "as" _ :: psig :: Symbol "in" _ :: body :: [] =>
                    UnpackCST x sig (PackCST m psig s) body s
                | [Tuple [SeqOf (Symbol x _ :: Symbol ":" _ :: sig :: []) _] _],
                  Symbol "=" _ :: e :: body :: [] =>
                    UnpackCST x sig (pack_of e) body s
                | _, _ => stmt
                end
            | SeqOf (Symbol kwd _ :: rest_seq) s =>
                if eqb kwd "let" then
                    match rest_seq with
                    | Symbol name _ :: Symbol kwd2 _ :: val_exprs =>
                        if eqb kwd2 "=" then
                            let val_cst := match val_exprs with [v] => v | _ => expand_seq_expr env val_exprs s end in
                            (* [expand_seq_expr] can build a compound form (`if`)
                               whose parts are still unexpanded [SeqOf]s. *)
                            let (val_cst', _) := expand_cst f2' env val_cst in
                            LetCST name val_cst' (Symbol "Unit" empty_span) s
                        else stmt
                    | _ => stmt
                    end
                else if eqb kwd "var" then
                    match rest_seq with
                    | Symbol name _ :: Symbol kwd2 _ :: val_exprs =>
                        if eqb kwd2 "=" then
                            let val_cst := match val_exprs with [v] => v | _ => expand_seq_expr env val_exprs s end in
                            let (val_cst', _) := expand_cst f2' env val_cst in
                            VarCST name val_cst' (Symbol "Unit" empty_span) s
                        else stmt
                    | _ => stmt
                    end
                else if eqb kwd "box" then
                    match rest_seq with
                    | [e1] => BoxCST e1 s
                    | _ =>
                        match rest_seq with
                        | [] => stmt
                        | _ => BoxCST (expand_seq_expr env rest_seq s) s
                        end
                    end
                else if eqb kwd "import" then
                    match rest_seq with
                    (* Chester file: import Math from "math.chester" (before FFI alias form) *)
                    | Symbol name _ :: Symbol "from" _ :: StringLiteral path _ :: [] =>
                        FileImportCST name path s
                    (* FFI: import ts [alias] "path" *)
                    | Symbol lang _ :: Symbol alias _ :: StringLiteral mod_path _ :: rest =>
                        ImportCST lang alias mod_path (extract_import_syms rest) s
                    | Symbol lang _ :: StringLiteral mod_path _ :: rest =>
                        ImportCST lang lang mod_path (extract_import_syms rest) s
                    (* Chester file: import "math.chester" (binder filled by host from stem) *)
                    | StringLiteral path _ :: [] =>
                        FileImportCST path path s
                    (* Chester file: import Math  (resolve Math.chester) *)
                    | Symbol name _ :: [] =>
                        FileImportCST name "" s
                    | _ => stmt
                    end
                else if eqb kwd "pack" then
                    match rest_seq with
                    | m :: Symbol "as" _ :: sig :: [] => PackCST m sig s
                    | _ => stmt
                    end
                else if eqb kwd "type" then
                    (* type t [= T] — module/signature type component *)
                    match rest_seq with
                    | Symbol name _ :: Symbol "=" _ :: ty :: [] =>
                        TypeDeclCST name (Some ty) s
                    | Symbol name _ :: Symbol "=" _ :: rest_ty =>
                        TypeDeclCST name (Some (expand_seq_expr env rest_ty s)) s
                    | Symbol name _ :: [] =>
                        TypeDeclCST name None s
                    | _ => stmt
                    end
                else if eqb kwd "unpack" then
                    (* unpack (X : S) = e in body
                       Note: `pack M as S` often flattens into the same SeqOf. *)
                    let pack_of (e : CST) : CST :=
                      match e with
                      | SeqOf (Symbol "pack" _ :: m :: Symbol "as" _ :: sig :: []) sp =>
                          PackCST m sig sp
                      | AppCST (Symbol "pack" _) [m; sig] sp => PackCST m sig sp
                      | _ => e
                      end
                    in
                    match rest_seq with
                    | Tuple [SeqOf (Symbol x _ :: Symbol ":" _ :: sig :: []) _] _
                      :: Symbol "=" _ :: e :: Symbol "in" _ :: body :: [] =>
                        UnpackCST x sig (pack_of e) body s
                    | Tuple [SeqOf (Symbol x _ :: Symbol ":" _ :: sig :: []) _] _
                      :: Symbol "=" _ :: Symbol "pack" _ :: m :: Symbol "as" _ :: psig
                      :: Symbol "in" _ :: body :: [] =>
                        UnpackCST x sig (PackCST m psig s) body s
                    | Tuple [SeqOf (Symbol x _ :: Symbol ":" _ :: sig :: []) _] _
                      :: Symbol "=" _ :: e :: body :: [] =>
                        UnpackCST x sig (pack_of e) body s
                    | _ => stmt
                    end
                else if eqb kwd "module" then
                    let methods_of_block (b : CST) : list CST :=
                      match b with
                      | Block meths tail _ =>
                          match tail with
                          | Symbol u _ => if eqb u "Unit" then meths else app meths [tail]
                          | _ => app meths [tail]
                          end
                      | _ => []
                      end in
                    let extract_fparam (a : CST) : (string * CST) :=
                      match a with
                      | Symbol n _ => (n, Symbol "Unknown" empty_span)
                      | SeqOf (Symbol n _ :: Symbol kwd2 _ :: rest_ty) sp =>
                          if eqb kwd2 ":" then
                            let ty_cst :=
                              match rest_ty with
                              | [] => Symbol "Unknown" empty_span
                              | [t] => t
                              | _ => expand_seq_expr env rest_ty sp
                              end
                            in (n, ty_cst)
                          else ("unknown", a)
                      | _ => ("unknown", a)
                      end
                    in
                    let opaque_seal (signame : string) : CST :=
                      AppCST (Symbol "#opaque" empty_span) [Symbol signame empty_span] empty_span
                    in
                    let transparent_seal (signame : string) : CST :=
                      AppCST (Symbol "#transparent" empty_span) [Symbol signame empty_span] empty_span
                    in
                    (* applicative module F(X:S) { } — keyword app before name *)
                    let (is_app, rest_seq) :=
                      match rest_seq with
                      | Symbol "app" _ :: rest => (true, rest)
                      | Symbol "applicative" _ :: rest => (true, rest)
                      | _ => (false, rest_seq)
                      end
                    in
                    (* Mark applicative functors by sealing with #applicative on empty seal slot via param tag —
                       use ModuleCST name with a fake seal AstRef "#applicative" when is_app and no other seal. *)
                    let app_mark :=
                      if is_app then Some (Symbol "#applicative" empty_span) else None
                    in
                    match rest_seq with
                    (* module M { ... } *)
                    | Symbol modname _ :: (Block _ _ _ as blk) :: [] =>
                        ModuleCST modname [] app_mark
                          (fst (process_stmts f2' env (methods_of_block blk))) s
                    (* module M :> S { ... } opaque *)
                    | Symbol modname _ :: Symbol ":>" _ :: Symbol signame _ :: (Block _ _ _ as blk) :: [] =>
                        ModuleCST modname [] (Some (opaque_seal signame))
                          (fst (process_stmts f2' env (methods_of_block blk))) s
                    (* module M : S { ... } transparent *)
                    | Symbol modname _ :: Symbol ":" _ :: Symbol signame _ :: (Block _ _ _ as blk) :: [] =>
                        ModuleCST modname [] (Some (transparent_seal signame))
                          (fst (process_stmts f2' env (methods_of_block blk))) s
                    (* module M : > S { ... } (lexer split) opaque *)
                    | Symbol modname _ :: Symbol ":" _ :: Symbol ">" _ :: Symbol signame _ :: (Block _ _ _ as blk) :: [] =>
                        ModuleCST modname [] (Some (opaque_seal signame))
                          (fst (process_stmts f2' env (methods_of_block blk))) s
                    (* module F(X: S) { ... } *)
                    | AppCST (Symbol modname _) args _ :: (Block _ _ _ as blk) :: [] =>
                        ModuleCST modname (map extract_fparam args) app_mark
                          (fst (process_stmts f2' env (methods_of_block blk))) s
                    (* module F(X: S) :> R { ... } *)
                    | AppCST (Symbol modname _) args _ :: Symbol ":>" _ :: Symbol signame _ :: (Block _ _ _ as blk) :: [] =>
                        ModuleCST modname (map extract_fparam args) (Some (opaque_seal signame))
                          (fst (process_stmts f2' env (methods_of_block blk))) s
                    | AppCST (Symbol modname _) args _ :: Symbol ":" _ :: Symbol signame _ :: (Block _ _ _ as blk) :: [] =>
                        ModuleCST modname (map extract_fparam args) (Some (transparent_seal signame))
                          (fst (process_stmts f2' env (methods_of_block blk))) s
                    (* module N = F(M) — RHS must be a single expression (end of SeqOf). *)
                    | Symbol modname _ :: Symbol eqop _ :: AppCST f args sp :: [] =>
                        if eqb eqop "=" then
                          ModuleAliasCST modname (FunctorAppCST f args sp) s
                        else stmt
                    | Symbol modname _ :: Symbol eqop _ :: Symbol f _ :: Tuple args sp :: [] =>
                        if eqb eqop "=" then
                          ModuleAliasCST modname
                            (FunctorAppCST (Symbol f empty_span) args sp) s
                        else stmt
                    | Symbol modname _ :: Symbol eqop _ :: Symbol other _ :: [] =>
                        if eqb eqop "=" then
                          ModuleAliasCST modname (Symbol other empty_span) s
                        else stmt
                    | _ => stmt
                    end
                else if eqb kwd "signature" then
                    let methods_of_block (b : CST) : list CST :=
                      match b with
                      | Block meths tail _ =>
                          match tail with
                          | Symbol u _ => if eqb u "Unit" then meths else app meths [tail]
                          | _ => app meths [tail]
                          end
                      | _ => []
                      end in
                    let extract_arg (a : CST) : (string * CST) :=
                      match a with
                      | Symbol n _ => (n, Symbol "Unknown" empty_span)
                      | SeqOf (Symbol n _ :: Symbol kwd2 _ :: rest_ty) sp =>
                          if eqb kwd2 ":" then
                            let ty_cst :=
                              match rest_ty with
                              | [] => Symbol "Unknown" empty_span
                              | [t] => t
                              | _ => expand_seq_expr env rest_ty sp
                              end
                            in (n, ty_cst)
                          else ("unknown", a)
                      | _ => ("unknown", a)
                      end
                    in
                    let fix to_sig_specs (cs : list CST) : list CST :=
                      match cs with
                      | [] => []
                      | DefCST name tps params ret _ sp :: rest =>
                          SigValCST name tps params ret sp :: to_sig_specs rest
                      | TypeDeclCST name opt sp :: rest =>
                          TypeDeclCST name opt sp :: to_sig_specs rest
                      | SeqOf (Symbol "type" _ :: Symbol name _ :: Symbol "=" _ :: ty :: []) sp :: rest =>
                          TypeDeclCST name (Some ty) sp :: to_sig_specs rest
                      | SeqOf (Symbol "type" _ :: Symbol name _ :: []) sp :: rest =>
                          TypeDeclCST name None sp :: to_sig_specs rest
                      | SeqOf (Symbol "def" _ :: AppCST (Symbol name _) args _ :: rest_ty) sp :: rest =>
                          let ret_ty :=
                            match rest_ty with
                            | Symbol ":" _ :: tys =>
                                let (ret0, effs) := split_ty_effect_row tys sp in
                                let ret :=
                                  match ret0 with
                                  | SeqOf xs sp' => expand_seq_expr env xs sp'
                                  | other => other
                                  end
                                in with_effect_row ret effs sp
                            | _ => Symbol "Unknown" empty_span
                            end
                          in
                          SigValCST name [] (map extract_arg args) ret_ty sp
                            :: to_sig_specs rest
                      | SeqOf (Symbol "def" _ :: Symbol name _ :: ListLiteral _ _ :: Tuple args _ :: rest_ty) sp :: rest =>
                          let ret_ty :=
                            match rest_ty with
                            | Symbol ":" _ :: tys =>
                                let (ret0, effs) := split_ty_effect_row tys sp in
                                let ret :=
                                  match ret0 with
                                  | SeqOf xs sp' => expand_seq_expr env xs sp'
                                  | other => other
                                  end
                                in with_effect_row ret effs sp
                            | _ => Symbol "Unknown" empty_span
                            end
                          in
                          SigValCST name [] (map extract_arg args) ret_ty sp
                            :: to_sig_specs rest
                      | x :: rest => x :: to_sig_specs rest
                      end
                    in
                    match rest_seq with
                    | Symbol modname _ :: (Block _ _ _ as blk) :: [] =>
                        SignatureCST modname
                          (to_sig_specs (fst (process_stmts f2' env (methods_of_block blk)))) s
                    (* signature Name = Base with type t = T (flat elems) *)
                    | Symbol modname _ :: Symbol "=" _ :: base :: Symbol "with" _ :: Symbol "type" _ :: Symbol tname _ :: Symbol "=" _ :: ty :: [] =>
                        SignatureCST modname
                          [SigWithCST base [(tname, ty)] empty_span] s
                    (* Same form when the RHS was grouped into a SeqOf by expand. *)
                    | Symbol modname _ :: Symbol "=" _ :: SeqOf (base :: Symbol "with" _ :: Symbol "type" _ :: Symbol tname _ :: Symbol "=" _ :: ty :: []) _ :: [] =>
                        SignatureCST modname
                          [SigWithCST base [(tname, ty)] empty_span] s
                    | Symbol modname _ :: Symbol "=" _ :: base :: [] =>
                        (* signature Alias = Other *)
                        SignatureCST modname [base] s
                    | _ => stmt
                    end
                else if eqb kwd "extern" then
                    let methods_of_block (b : CST) : list CST :=
                      match b with
                      | Block meths tail _ =>
                          match tail with
                          | Symbol u _ =>
                              if eqb u "Unit" then meths else app meths [tail]
                          | _ => app meths [tail]
                          end
                      | _ => []
                      end in
                    match rest_seq with
                    | Symbol lang _ :: StringLiteral mod_path _ :: (Block _ _ _ as blk) :: [] =>
                        ExternCST lang mod_path (fst (process_stmts f2' env (methods_of_block blk))) s
                    | _ => stmt
                    end
                else if eqb kwd "unbox" then
                    match rest_seq with
                    | [e1] => UnboxCST e1 s
                    | _ =>
                        match rest_seq with
                        | [] => stmt
                        | _ => UnboxCST (expand_seq_expr env rest_seq s) s
                        end
                    end
                else if orb (eqb kwd "def") (eqb kwd "theorem") then
                    let is_thm := eqb kwd "theorem" in
                    let process_body (b : CST) : CST :=
                      match b with
                      | Block meths tail sp =>
                          let (meths', _) := process_stmts f2' env meths in
                          let (tl, _) := process_stmts f2' env [tail] in
                          let tail' := match tl with | t :: _ => t | _ => tail end in
                          Block meths' tail' sp
                      | _ => b
                      end
                    in
                    match rest_seq with
                    | AppCST (Symbol name _) args _ :: rest_def =>
                        match split_at_eq [] rest_def with
                        | Some (ty_exprs, body_exprs) =>
                            let ret_ty := match ty_exprs with 
                                          | Symbol kwd2 _ :: tys => 
                                              if eqb kwd2 ":" then
                                                let (ret0, effs) := split_ty_effect_row tys s in
                                                let ret :=
                                                  match ret0 with
                                                  | SeqOf xs sp => expand_seq_expr env xs sp
                                                  | other => other
                                                  end
                                                in
                                                let effs' := if is_thm then Some [] else effs in
                                                with_effect_row ret effs' s
                                              else Symbol "Unknown" empty_span
                                          | _ => Symbol "Unknown" empty_span 
                                          end in
                            let body_cst := match body_exprs with [b] => b | _ => expand_seq_expr env body_exprs s end in
                            let extract_arg (a: CST) : (string * CST) := 
                               match a with
                               | Symbol n _ => (n, Symbol "Unknown" empty_span)
                               | SeqOf (IntegerLiteral q _ :: Symbol n _ :: Symbol kwd2 _ :: rest_ty) sp =>
                                   if eqb kwd2 ":" then
                                      let ty0 := match rest_ty with
                                                 | [] => Symbol "Unknown" empty_span
                                                 | [t] => t
                                                 | _ => expand_seq_expr env rest_ty sp
                                                 end in
                                      let ty_cst :=
                                        if eqb q "0" then AppCST (Symbol "#qtt_0" empty_span) [ty0] sp
                                        else if eqb q "1" then AppCST (Symbol "#qtt_1" empty_span) [ty0] sp
                                        else ty0
                                      in (n, ty_cst)
                                   else ("unknown", a)
                               | SeqOf (Symbol n _ :: AppCST (Symbol kwd2 _) ty_args _ :: rest_ty) sp => 
                                   if eqb kwd2 ":" then 
                                      let ty_cst := match rest_ty with
                                                    | [] => Tuple ty_args empty_span
                                                    | _ => expand_seq_expr env (Tuple ty_args empty_span :: rest_ty) sp
                                                    end in
                                      (n, ty_cst)
                                   else ("unknown", a)
                               | SeqOf (Symbol n _ :: Symbol kwd2 _ :: rest_ty) sp => 
                                   if eqb kwd2 ":" then 
                                      let ty_cst := match rest_ty with
                                                    | [] => Symbol "Unknown" empty_span
                                                    | [t] => t
                                                    | _ => expand_seq_expr env rest_ty sp
                                                    end in
                                      (n, ty_cst)
                                   else ("unknown", a)
                               | _ => ("unknown", a)
                               end
                            in
                            let params := map extract_arg args in
                            DefCST name [] params ret_ty (process_body body_cst) s
                        | None => SeqOf (Symbol "def" empty_span :: Symbol name empty_span :: ListLiteral [] empty_span :: Tuple args empty_span :: rest_def) s
                        end
                    | AppCST (ImplicitAppCST (Symbol name _) targs _) args _ :: rest_def =>
                        match split_at_eq [] rest_def with
                        | Some (ty_exprs, body_exprs) =>
                            let ret_ty := match ty_exprs with 
                                          | Symbol kwd2 _ :: tys => 
                                              if eqb kwd2 ":" then
                                                let (ret0, effs) := split_ty_effect_row tys s in
                                                let ret :=
                                                  match ret0 with
                                                  | SeqOf xs sp => expand_seq_expr env xs sp
                                                  | other => other
                                                  end
                                                in
                                                let effs' := if is_thm then Some [] else effs in
                                                with_effect_row ret effs' s
                                              else Symbol "Unknown" empty_span
                                          | _ => Symbol "Unknown" empty_span 
                                          end in
                            let body_cst := match body_exprs with [b] => b | _ => expand_seq_expr env body_exprs s end in
                            let extract_arg (a: CST) : (string * CST) := 
                               match a with
                               | Symbol n _ => (n, Symbol "Unknown" empty_span)
                               | SeqOf (IntegerLiteral q _ :: Symbol n _ :: Symbol kwd2 _ :: rest_ty) sp =>
                                   if eqb kwd2 ":" then
                                      let ty0 := match rest_ty with
                                                 | [] => Symbol "Unknown" empty_span
                                                 | [t] => t
                                                 | _ => expand_seq_expr env rest_ty sp
                                                 end in
                                      let ty_cst :=
                                        if eqb q "0" then AppCST (Symbol "#qtt_0" empty_span) [ty0] sp
                                        else if eqb q "1" then AppCST (Symbol "#qtt_1" empty_span) [ty0] sp
                                        else ty0
                                      in (n, ty_cst)
                                   else ("unknown", a)
                               | SeqOf (Symbol n _ :: AppCST (Symbol kwd2 _) ty_args _ :: rest_ty) sp => 
                                   if eqb kwd2 ":" then 
                                      let ty_cst := match rest_ty with
                                                    | [] => Tuple ty_args empty_span
                                                    | _ => expand_seq_expr env (Tuple ty_args empty_span :: rest_ty) sp
                                                    end in
                                      (n, ty_cst)
                                   else ("unknown", a)
                               | SeqOf (Symbol n _ :: Symbol kwd2 _ :: rest_ty) sp => 
                                   if eqb kwd2 ":" then 
                                      let ty_cst := match rest_ty with
                                                    | [] => Symbol "Unknown" empty_span
                                                    | [t] => t
                                                    | _ => expand_seq_expr env rest_ty sp
                                                    end in
                                      (n, ty_cst)
                                   else ("unknown", a)
                               | _ => ("unknown", a)
                               end
                            in
                            let extract_targ (a: CST) : string := 
                               match a with Symbol n _ => n | _ => "T" end 
                            in
                            let type_params := map extract_targ targs in
                            let params := map extract_arg args in
                            DefCST name type_params params ret_ty (process_body body_cst) s
                        | None => SeqOf (Symbol "def" empty_span :: Symbol name empty_span :: ListLiteral targs empty_span :: Tuple args empty_span :: rest_def) s
                        end
                    | _ => stmt
                    end
                else if eqb kwd "extension" then
                    let methods_of_block (b : CST) : list CST :=
                      match b with
                      | Block meths tail _ =>
                          match tail with
                          | Symbol u _ =>
                              if eqb u "Unit" then meths else app meths [tail]
                          | _ => app meths [tail]
                          end
                      | _ => []
                      end in
                    match rest_seq with
                    | [e1; e2; e3; e4] =>
                        match e1 with
                        | Symbol name _ =>
                            match e2 with
                            | Symbol kwd2 _ =>
                                if orb (eqb kwd2 "for") (eqb kwd2 "on") then
                                  match e4 with
                                  | Block _ _ _ =>
                                      ExtensionCST name [] e3 (fst (process_stmts f2' env (methods_of_block e4))) s
                                  | _ => stmt
                                  end
                                else stmt
                            | _ => stmt
                            end
                        | ImplicitAppCST (Symbol name _) targs _ =>
                            match e2 with
                            | Symbol kwd2 _ =>
                                if orb (eqb kwd2 "for") (eqb kwd2 "on") then
                                  match e4 with
                                  | Block _ _ _ =>
                                      let fix extract_vars (vs : list CST) : list string :=
                                        match vs with
                                        | [] => []
                                        | Symbol v _ :: vrest => v :: extract_vars vrest
                                        | _ :: vrest => extract_vars vrest
                                        end in
                                      ExtensionCST name (extract_vars targs) e3 (fst (process_stmts f2' env (methods_of_block e4))) s
                                  | _ => stmt
                                  end
                                else stmt
                            | _ => stmt
                            end
                        | _ => stmt
                        end
                    | [e1; e2; e3; e4; e5] =>
                        match e1 with
                        | Symbol name _ =>
                            match e2 with
                            | ListLiteral targs _ =>
                                match e3 with
                                | Symbol kwd2 _ =>
                                    if orb (eqb kwd2 "for") (eqb kwd2 "on") then
                                      match e5 with
                                      | Block _ _ _ =>
                                          let fix extract_vars (vs : list CST) : list string :=
                                            match vs with
                                            | [] => []
                                            | Symbol v _ :: vrest => v :: extract_vars vrest
                                            | _ :: vrest => extract_vars vrest
                                            end in
                                          ExtensionCST name (extract_vars targs) e4 (fst (process_stmts f2' env (methods_of_block e5))) s
                                      | _ => stmt
                                      end
                                    else stmt
                                | _ => stmt
                                end
                            | _ => stmt
                            end
                        | _ => stmt
                        end
                    | _ => stmt
                    end
                else if eqb kwd "enum" then
                    match rest_seq with
                    | [e1; e2] =>
                        match e1 with
                        | Symbol name _ =>
                            match e2 with
                            | Block variants tail_cst _ =>
                                let fix extract_variants (vs : list CST) : list CST :=
                                  match vs with
                                  | [] => []
                                  | SeqOf (Symbol kwdcase _ :: rest_case) _ :: vrest =>
                                      if eqb kwdcase "case" then
                                          match rest_case with
                                          | [r1; r2; r3] =>
                                              match r1 with
                                              | AppCST (Symbol vname _) vargs _ =>
                                                  match r2 with
                                                  | Symbol kwdcolon _ =>
                                                      if eqb kwdcolon ":" then
                                                          AppCST (Symbol ":" empty_span) [AppCST (Symbol vname empty_span) vargs empty_span; r3] empty_span :: extract_variants vrest
                                                      else extract_variants vrest
                                                  | _ => extract_variants vrest
                                                  end
                                              | Symbol vname _ =>
                                                  match r2 with
                                                  | Symbol kwdcolon _ =>
                                                      if eqb kwdcolon ":" then
                                                          AppCST (Symbol ":" empty_span) [Symbol vname empty_span; r3] empty_span :: extract_variants vrest
                                                      else extract_variants vrest
                                                  | _ => extract_variants vrest
                                                  end
                                              | _ => extract_variants vrest
                                              end
                                          | [r1] =>
                                              match r1 with
                                              | AppCST (Symbol vname _) vargs _ =>
                                                  AppCST (Symbol vname empty_span) vargs empty_span :: extract_variants vrest
                                              | Symbol vname _ =>
                                                  Symbol vname empty_span :: extract_variants vrest
                                              | _ => extract_variants vrest
                                              end
                                          | _ => extract_variants vrest
                                          end
                                      else extract_variants vrest
                                  | _ :: vrest => extract_variants vrest
                                  end
                                in
                                let all_variants : list CST := match tail_cst with | Symbol u _ => if string_dec u "Unit" then variants else app variants (tail_cst :: nil) | _ => app variants (tail_cst :: nil) end in
                                EnumCST name [] (extract_variants all_variants) s
                            | _ => stmt
                            end
                        | AppCST (Symbol name _) targs _ =>
                            (* enum Option(T) { ... } — type params via () *)
                            match e2 with
                            | Block variants tail_cst _ =>
                                let fix extract_variants (vs : list CST) : list CST :=
                                  match vs with
                                  | [] => []
                                  | SeqOf (Symbol kwdcase _ :: rest_case) _ :: vrest =>
                                      if eqb kwdcase "case" then
                                          match rest_case with
                                          | [r1; r2; r3] =>
                                              match r1 with
                                              | AppCST (Symbol vname _) vargs _ =>
                                                  match r2 with
                                                  | Symbol kwdcolon _ =>
                                                      if eqb kwdcolon ":" then
                                                          AppCST (Symbol ":" empty_span) [AppCST (Symbol vname empty_span) vargs empty_span; r3] empty_span :: extract_variants vrest
                                                      else extract_variants vrest
                                                  | _ => extract_variants vrest
                                                  end
                                              | Symbol vname _ =>
                                                  match r2 with
                                                  | Symbol kwdcolon _ =>
                                                      if eqb kwdcolon ":" then
                                                          AppCST (Symbol ":" empty_span) [Symbol vname empty_span; r3] empty_span :: extract_variants vrest
                                                      else extract_variants vrest
                                                  | _ => extract_variants vrest
                                                  end
                                              | _ => extract_variants vrest
                                              end
                                          | [r1] =>
                                              match r1 with
                                              | AppCST (Symbol vname _) vargs _ =>
                                                  AppCST (Symbol vname empty_span) vargs empty_span :: extract_variants vrest
                                              | Symbol vname _ =>
                                                  Symbol vname empty_span :: extract_variants vrest
                                              | _ => extract_variants vrest
                                              end
                                          | _ => extract_variants vrest
                                          end
                                      else extract_variants vrest
                                  | _ :: vrest => extract_variants vrest
                                  end
                                in
                                let extract_targ (a: CST) : string :=
                                   match a with Symbol n _ => n | _ => "T" end
                                in
                                let type_params := map extract_targ targs in
                                let all_variants : list CST := match tail_cst with | Symbol u _ => if string_dec u "Unit" then variants else app variants (tail_cst :: nil) | _ => app variants (tail_cst :: nil) end in
                                EnumCST name type_params (extract_variants all_variants) s
                            | _ => stmt
                            end
                        | _ => stmt
                        end
                    | _ => stmt
                    end
                else if eqb kwd "effect" then
                    let methods_of_block (b : CST) : list CST :=
                      match b with
                      | Block meths tail _ =>
                          match tail with
                          | Symbol u _ =>
                              if eqb u "Unit" then meths else app meths [tail]
                          | _ => app meths [tail]
                          end
                      | _ => []
                      end in
                    let extract_tparams (ts : list CST) : list string :=
                      let fix go (vs : list CST) : list string :=
                        match vs with
                        | [] => []
                        | Symbol v _ :: rest => v :: go rest
                        | _ :: rest => go rest
                        end
                      in go ts in
                    match rest_seq with
                    | [e1; e2] =>
                        match e1 with
                        | Symbol name _ =>
                            match e2 with
                            | Block _ _ _ =>
                                EffectCST name [] (fst (process_stmts f2' env (methods_of_block e2))) s
                            | _ => stmt
                            end
                        | AppCST (Symbol name _) targs _ =>
                            (* effect State(T) { ... } — type params via () *)
                            match e2 with
                            | Block _ _ _ =>
                                EffectCST name (extract_tparams targs) (fst (process_stmts f2' env (methods_of_block e2))) s
                            | _ => stmt
                            end
                        | _ => stmt
                        end
                    | _ => stmt
                    end
                else if eqb kwd "perform" then
                    match rest_seq with
                    | [e1] =>
                        match e1 with
                        | AppCST op args _ => DoCST op args s
                        | _ => stmt
                        end
                    | _ => stmt
                    end
                else if eqb kwd "handle" then
                    let methods_of_block (b : CST) : list CST :=
                      match b with
                      | Block meths tail _ =>
                          match tail with
                          | Symbol u _ =>
                              if eqb u "Unit" then meths else app meths [tail]
                          | _ => app meths [tail]
                          end
                      | _ => []
                      end in
                    let fix take_mods (es : list CST) (sh : bool) (ms : bool)
                        : option (bool * bool * list CST) :=
                      match es with
                      | Symbol "shallow" _ :: rest => take_mods rest true ms
                      | Symbol "multishot" _ :: rest => take_mods rest sh true
                      | _ => Some (sh, ms, es)
                      end
                    in
                    match take_mods rest_seq false false with
                    | Some (shallow, multishot, [e1; e2; e3; e4]) =>
                        match e1 with
                        | Block body_stmts body_tail body_sp =>
                            match e2 with
                            | Symbol kwd2 _ =>
                                match e3 with
                                | Symbol eff _ =>
                                    match e4 with
                                    | Block _ _ _ =>
                                        if eqb kwd2 "with" then
                                            HandleCST (Block body_stmts body_tail body_sp) eff
                                              shallow multishot
                                              (fst (process_stmts f2' env (methods_of_block e4))) s
                                        else stmt
                                    | _ => stmt
                                    end
                                | _ => stmt
                                end
                            | _ => stmt
                            end
                        | _ => stmt
                        end
                    | _ => stmt
                    end
                else if eqb kwd "record" then
                    match rest_seq with
                    | [e1] =>
                        match e1 with
                        | AppCST (Symbol name _) fields _ =>
                            RecordCST name [] fields s
                        | AppCST (AppCST (Symbol name _) targs _) fields _ =>
                            (* record R(T) { ... } — type params via () *)
                            let extract_targ (a: CST) : string :=
                               match a with Symbol n _ => n | _ => "T" end
                            in
                            let type_params := map extract_targ targs in
                            RecordCST name type_params fields s
                        | _ => stmt
                        end
                    | _ => stmt
                    end
                else
                    (* Assignment: name = expr (not a reserved keyword). *)
                    let is_kw := orb (eqb kwd "let") (orb (eqb kwd "var") (orb (eqb kwd "def")
                      (orb (eqb kwd "if") (orb (eqb kwd "match") (orb (eqb kwd "effect")
                      (orb (eqb kwd "handle") (orb (eqb kwd "perform") (orb (eqb kwd "extension")
                      (orb (eqb kwd "enum") (orb (eqb kwd "record") (orb (eqb kwd "case")
                      (orb (eqb kwd "return") (orb (eqb kwd "box") (orb (eqb kwd "unbox")
                      (orb (eqb kwd "infixl") (eqb kwd "infixr")))))))))))))))) in
                    match rest_seq with
                    | Symbol eqtok _ :: val_exprs =>
                        if andb (eqb eqtok "=") (negb is_kw) then
                          let val_cst := match val_exprs with [v] => v | _ => expand_seq_expr env val_exprs s end in
                          AssignCST kwd val_cst s
                        else stmt
                    | _ => stmt
                    end
            | ExtensionCST name tparams target_ty meths span =>
                let (meths', _) := process_stmts f2' env meths in
                ExtensionCST name tparams target_ty meths' span
            | Error msg span => Error msg span
            | _ => stmt
            end in
            let (rest_processed, env_rest) := process_stmts f2' env rest in
            (processed_stmt :: rest_processed, env_rest)
            end
        end
        end
      in
      let (final_stmts, env3) := process_stmts fuel' env2 expanded_stmts in
      let (final_tail_list, env4) := process_stmts fuel' env3 [expanded_tail] in
      let final_tail := match final_tail_list with
                        | [] => Tuple [] span
                        | t :: _ => t
                        end in
          (* Bare `handle`/`perform` as the last block form should be the block value,
             matching the usual `def main() = { handle { ... } with Eff { ... } }` surface. *)
          let promote_tail (stmts : list CST) (tail : CST) : (list CST * CST) :=
            match tail with
            | Symbol u _ =>
                if eqb u "Unit" then
                  match rev stmts with
                  | (HandleCST _ _ _ _ _ _ as h) :: prefix_rev => (rev prefix_rev, h)
                  | (DoCST _ _ _ as d) :: prefix_rev => (rev prefix_rev, d)
                  | (AssignCST _ _ _ as a) :: prefix_rev => (rev prefix_rev, a)
                  | _ => (stmts, tail)
                  end
                else (stmts, tail)
            | _ => (stmts, tail)
            end
          in
          match promote_tail final_stmts final_tail with
          | (stmts', tail') => (Block stmts' tail' span, env4)
          end

  | Tuple elems span =>
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let (elems', env') := map_elems op_env elems in
      (Tuple elems' span, env')
  | ListLiteral elems span =>
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let (elems', env') := map_elems op_env elems in
      (ListLiteral elems' span, env')
  
  | SeqOf elems span => 
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let (expanded_elems, env') := map_elems op_env elems in
      let expanded := expand_seq_expr env' expanded_elems span in
      (* A statement sequence can rewrite into a compound form (if/match/lam)
         whose freshly built parts are still unexpanded `SeqOf`s; expand them
         like the self-hosted expander does. *)
      match expanded with
      | SeqOf _ _ => (expanded, env')
      | _ => expand_cst fuel' env' expanded
      end
      
  | FieldAccessCST expr field span =>
      let (expr', env') := expand_cst fuel' op_env expr in
      (FieldAccessCST expr' field span, env')
  | MatchCST expr cases span =>
      let (expr', env') := expand_cst fuel' op_env expr in
      (MatchCST expr' cases span, env')
  | EffectCST name tps decls span =>
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let (decls', env') := map_elems op_env decls in
      (EffectCST name tps decls' span, env')
  | DoCST op args span =>
      let (op', env1) := expand_cst fuel' op_env op in
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let (args', env2) := map_elems env1 args in
      (DoCST op' args' span, env2)
  | HandleCST body eff shallow multishot handlers span =>
      let (body', env1) := expand_cst fuel' op_env body in
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let (handlers', env2) := map_elems env1 handlers in
      (HandleCST body' eff shallow multishot handlers' span, env2)
  | VarCST name value next span =>
      let (value', env1) := expand_cst fuel' op_env value in
      let (next', env2) := expand_cst fuel' env1 next in
      (VarCST name value' next' span, env2)
  | AssignCST name value span =>
      let (value', env') := expand_cst fuel' op_env value in
      (AssignCST name value' span, env')
  | BoxCST e span =>
      let (e', env') := expand_cst fuel' op_env e in
      (BoxCST e' span, env')
  | UnboxCST e span =>
      let (e', env') := expand_cst fuel' op_env e in
      (UnboxCST e' span, env')
  | ImportCST lang alias mod_path syms span => (ImportCST lang alias mod_path syms span, op_env)
  | DefCST name tps params ret body span =>
      let fix map_params (env : OpEnv) (ps : list (string * CST))
          : (list (string * CST) * OpEnv) :=
        match ps with
        | [] => ([], env)
        | (n, ty) :: xs =>
            let (ty', e1) := expand_cst fuel' env ty in
            let (xs', e2) := map_params e1 xs in
            ((n, ty') :: xs', e2)
        end
      in
      let (params', env1) := map_params op_env params in
      let (ret', env2) := expand_cst fuel' env1 ret in
      let (body', env3) := expand_cst fuel' env2 body in
      (DefCST name tps params' ret' body' span, env3)
  | LetCST name value next span =>
      let (value', env1) := expand_cst fuel' op_env value in
      let (next', env2) := expand_cst fuel' env1 next in
      (LetCST name value' next' span, env2)
  | IfCST c t e span =>
      let (c', e1) := expand_cst fuel' op_env c in
      let (t', e2) := expand_cst fuel' e1 t in
      let (e', e3) := expand_cst fuel' e2 e in
      (IfCST c' t' e' span, e3)
  | ExternCST lang mod_path decls span =>
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let (decls', env') := map_elems op_env decls in
      (ExternCST lang mod_path decls' span, env')
  | ModuleCST name params seal body span =>
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let fix map_params (env : OpEnv) (ps : list (string * CST))
          : (list (string * CST) * OpEnv) :=
        match ps with
        | [] => ([], env)
        | (n, ty) :: xs =>
            let (ty', e1) := expand_cst fuel' env ty in
            let (xs', e2) := map_params e1 xs in
            ((n, ty') :: xs', e2)
        end
      in
      let (params', env1) := map_params op_env params in
      let (seal', env2) :=
        match seal with
        | Some s0 =>
            let (s1, e) := expand_cst fuel' env1 s0 in (Some s1, e)
        | None => (None, env1)
        end
      in
      let (body', env') := map_elems env2 body in
      (ModuleCST name params' seal' body' span, env')
  | SignatureCST name body span =>
      let fix map_elems (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_elems e1 xs in
            (x' :: xs', e2)
        end
      in
      let (body', env') := map_elems op_env body in
      (SignatureCST name body' span, env')
  | FunctorAppCST func args span =>
      let (func', env1) := expand_cst fuel' op_env func in
      let fix map_args (env : OpEnv) (cs : list CST) : (list CST * OpEnv) :=
        match cs with
        | [] => ([], env)
        | x :: xs =>
            let (x', e1) := expand_cst fuel' env x in
            let (xs', e2) := map_args e1 xs in
            (x' :: xs', e2)
        end
      in
      let (args', env') := map_args env1 args in
      (FunctorAppCST func' args' span, env')
  | ModuleAliasCST name rhs span =>
      let (rhs', env') := expand_cst fuel' op_env rhs in
      (ModuleAliasCST name rhs' span, env')
  | SigValCST name tps params ret span =>
      let fix map_params (env : OpEnv) (ps : list (string * CST))
          : (list (string * CST) * OpEnv) :=
        match ps with
        | [] => ([], env)
        | (n, ty) :: xs =>
            let (ty', e1) := expand_cst fuel' env ty in
            let (xs', e2) := map_params e1 xs in
            ((n, ty') :: xs', e2)
        end
      in
      let (params', env1) := map_params op_env params in
      let (ret', env') := expand_cst fuel' env1 ret in
      (SigValCST name tps params' ret' span, env')
  | TypeDeclCST name opt span =>
      match opt with
      | Some ty =>
          let (ty', env') := expand_cst fuel' op_env ty in
          (TypeDeclCST name (Some ty') span, env')
      | None => (TypeDeclCST name None span, op_env)
      end
  | FileImportCST n p span => (FileImportCST n p span, op_env)
  | SigWithCST base eqs span =>
      let (base', env1) := expand_cst fuel' op_env base in
      let fix map_eqs (env : OpEnv) (es : list (string * CST))
          : (list (string * CST) * OpEnv) :=
        match es with
        | [] => ([], env)
        | (n, ty) :: xs =>
            let (ty', e1) := expand_cst fuel' env ty in
            let (xs', e2) := map_eqs e1 xs in
            ((n, ty') :: xs', e2)
        end
      in
      let (eqs', env') := map_eqs env1 eqs in
      (SigWithCST base' eqs' span, env')
  | PackCST m sig span =>
      let (m', e1) := expand_cst fuel' op_env m in
      let (sig', e2) := expand_cst fuel' e1 sig in
      (PackCST m' sig' span, e2)
  | UnpackCST n sig e body span =>
      let (sig', e1) := expand_cst fuel' op_env sig in
      let (e', e2) := expand_cst fuel' e1 e in
      let (body', e3) := expand_cst fuel' e2 body in
      (UnpackCST n sig' e' body' span, e3)
  | _ => (c, op_env)
    end
  end.

(* --- Minimal top-level macro post-pass (tuple cases + AppCST rewrite) --- *)
Definition MacroEnv := list (string * list (list string * CST)).

Fixpoint extract_pat_vars (args : list CST) : list string :=
  match args with
  | [] => []
  | Symbol v _ :: rest => v :: extract_pat_vars rest
  | _ :: rest => extract_pat_vars rest
  end.

Fixpoint extract_macro_case (c : CST) : option (list string * CST) :=
  match c with
  | SeqOf (Symbol "case" _ :: Tuple args _ :: Symbol "=>" _ :: body :: _) _ =>
      Some (extract_pat_vars args, body)
  | SeqOf (Symbol "case" _ :: Symbol _ _ :: Tuple args _ :: Symbol "=>" _ :: body :: _) _ =>
      Some (extract_pat_vars args, body)
  | _ => None
  end.

Fixpoint extract_macro_cases (cs : list CST) : list (list string * CST) :=
  match cs with
  | [] => []
  | x :: xs =>
      match extract_macro_case x with
      | Some c => c :: extract_macro_cases xs
      | None => extract_macro_cases xs
      end
  end.

Fixpoint methods_of_block (b : CST) : list CST :=
  match b with
  | Block stmts (Symbol "Unit" _) _ => stmts
  | Block stmts tail _ => stmts ++ [tail]
  | _ => []
  end.

Fixpoint collect_macros_stmts (ss : list CST) (acc : MacroEnv) : MacroEnv * list CST :=
  match ss with
  | [] => (acc, [])
  | SeqOf (Symbol "macro" _ :: Symbol name _ :: block :: _) _ :: rest =>
      let cases := extract_macro_cases (methods_of_block block) in
      let (acc', kept) := collect_macros_stmts rest ((name, cases) :: acc) in
      (acc', kept)
  | x :: rest =>
      let (acc', kept) := collect_macros_stmts rest acc in
      (acc', x :: kept)
  end.

Fixpoint lookup_macro (name : string) (env : MacroEnv) : option (list (list string * CST)) :=
  match env with
  | [] => None
  | (n, cases) :: rest =>
      if eqb n name then Some cases else lookup_macro name rest
  end.

Fixpoint zip_subst (vs : list string) (args : list CST) : option (list (string * CST)) :=
  match vs, args with
  | [], [] => Some []
  | v :: vs', a :: as' =>
      match zip_subst vs' as' with
      | Some s => Some ((v, a) :: s)
      | None => None
      end
  | _, _ => None
  end.

Fixpoint lookup_subst (n : string) (s : list (string * CST)) : option CST :=
  match s with
  | [] => None
  | (k, v) :: rest => if eqb k n then Some v else lookup_subst n rest
  end.

Fixpoint subst_cst (s : list (string * CST)) (c : CST) {struct c} : CST :=
  let fix on_list (xs : list CST) : list CST :=
    match xs with
    | [] => []
    | x :: xs' => subst_cst s x :: on_list xs'
    end
  in
  match c with
  | Symbol n sp =>
      match lookup_subst n s with
      | Some v => v
      | None => Symbol n sp
      end
  | Tuple elems sp => Tuple (on_list elems) sp
  | ListLiteral elems sp => ListLiteral (on_list elems) sp
  | Block stmts tail sp => Block (on_list stmts) (subst_cst s tail) sp
  | SeqOf elems sp => SeqOf (on_list elems) sp
  | LetCST n v next sp => LetCST n (subst_cst s v) (subst_cst s next) sp
  | IfCST c0 t e sp => IfCST (subst_cst s c0) (subst_cst s t) (subst_cst s e) sp
  | DefCST n tps ps rt body sp =>
      DefCST n tps ps (subst_cst s rt) (subst_cst s body) sp
  | LamCST n ty body sp =>
      let ty' := match ty with Some t => Some (subst_cst s t) | None => None end in
      LamCST n ty' (subst_cst s body) sp
  | AppCST f args sp => AppCST (subst_cst s f) (on_list args) sp
  | FieldAccessCST e f sp => FieldAccessCST (subst_cst s e) f sp
  | MatchCST e cases sp =>
      MatchCST (subst_cst s e)
        (map (fun p => (fst p, subst_cst s (snd p))) cases) sp
  | _ => c
  end.

(* Flatt (POPL 2016) macro hygiene: stamp every Span in a macro template with a
   fresh introduction scope [sc] before substituting user arguments. *)
Definition add_scope_span (sc : ScopeId) (sp : Span) : Span :=
  mkSpan (file_name sp) (range sp) (scope_add sc (context sp)).

Definition add_scope_pat (sc : ScopeId) (p : PatternCST) : PatternCST :=
  match p with
  | PatWildcardCST sp => PatWildcardCST (add_scope_span sc sp)
  | PatVarCST n sp => PatVarCST n (add_scope_span sc sp)
  | PatConstructorCST n vs sp => PatConstructorCST n vs (add_scope_span sc sp)
  end.

Fixpoint add_scope_cst (sc : ScopeId) (c : CST) {struct c} : CST :=
  let fix on_list (xs : list CST) : list CST :=
    match xs with
    | [] => []
    | x :: xs' => add_scope_cst sc x :: on_list xs'
    end
  in
  let fix on_pairs (ps : list (string * CST)) : list (string * CST) :=
    match ps with
    | [] => []
    | (k, v) :: rest => (k, add_scope_cst sc v) :: on_pairs rest
    end
  in
  let fix on_cases (cs : list (PatternCST * CST)) : list (PatternCST * CST) :=
    match cs with
    | [] => []
    | (p, b) :: rest => (add_scope_pat sc p, add_scope_cst sc b) :: on_cases rest
    end
  in
  match c with
  | Symbol n sp => Symbol n (add_scope_span sc sp)
  | StringLiteral v sp => StringLiteral v (add_scope_span sc sp)
  | IntegerLiteral v sp => IntegerLiteral v (add_scope_span sc sp)
  | BoolLiteral b sp => BoolLiteral b (add_scope_span sc sp)
  | CommentCST m sp => CommentCST m (add_scope_span sc sp)
  | Tuple xs sp => Tuple (on_list xs) (add_scope_span sc sp)
  | ListLiteral xs sp => ListLiteral (on_list xs) (add_scope_span sc sp)
  | Block stmts tail sp => Block (on_list stmts) (add_scope_cst sc tail) (add_scope_span sc sp)
  | SeqOf xs sp => SeqOf (on_list xs) (add_scope_span sc sp)
  | LetCST n v next sp => LetCST n (add_scope_cst sc v) (add_scope_cst sc next) (add_scope_span sc sp)
  | VarCST n v next sp => VarCST n (add_scope_cst sc v) (add_scope_cst sc next) (add_scope_span sc sp)
  | AssignCST n v sp => AssignCST n (add_scope_cst sc v) (add_scope_span sc sp)
  | IfCST c0 t e sp => IfCST (add_scope_cst sc c0) (add_scope_cst sc t) (add_scope_cst sc e) (add_scope_span sc sp)
  | DefCST n tps ps rt b sp =>
      DefCST n tps (on_pairs ps) (add_scope_cst sc rt) (add_scope_cst sc b) (add_scope_span sc sp)
  | LamCST n ty b sp =>
      let ty' := match ty with Some t => Some (add_scope_cst sc t) | None => None end in
      LamCST n ty' (add_scope_cst sc b) (add_scope_span sc sp)
  | AppCST f args sp => AppCST (add_scope_cst sc f) (on_list args) (add_scope_span sc sp)
  | ImplicitAppCST f args sp => ImplicitAppCST (add_scope_cst sc f) (on_list args) (add_scope_span sc sp)
  | FieldAccessCST e f sp => FieldAccessCST (add_scope_cst sc e) f (add_scope_span sc sp)
  | MatchCST e cases sp => MatchCST (add_scope_cst sc e) (on_cases cases) (add_scope_span sc sp)
  | DoCST op args sp => DoCST (add_scope_cst sc op) (on_list args) (add_scope_span sc sp)
  | HandleCST b eff sh ms hs sp => HandleCST (add_scope_cst sc b) eff sh ms (on_list hs) (add_scope_span sc sp)
  | BoxCST i sp => BoxCST (add_scope_cst sc i) (add_scope_span sc sp)
  | UnboxCST i sp => UnboxCST (add_scope_cst sc i) (add_scope_span sc sp)
  | ExtensionCST n tps tgt ms sp => ExtensionCST n tps (add_scope_cst sc tgt) (on_list ms) (add_scope_span sc sp)
  | ModuleCST n ps seal b sp =>
      let seal' := match seal with Some s => Some (add_scope_cst sc s) | None => None end in
      ModuleCST n (on_pairs ps) seal' (on_list b) (add_scope_span sc sp)
  | FunctorAppCST f args sp => FunctorAppCST (add_scope_cst sc f) (on_list args) (add_scope_span sc sp)
  | PackCST m s sp => PackCST (add_scope_cst sc m) (add_scope_cst sc s) (add_scope_span sc sp)
  | UnpackCST n s e b sp =>
      UnpackCST n (add_scope_cst sc s) (add_scope_cst sc e) (add_scope_cst sc b) (add_scope_span sc sp)
  | other => other
  end.

Fixpoint apply_macro_cases (sc : ScopeId) (cases : list (list string * CST)) (args : list CST) : option CST :=
  match cases with
  | [] => None
  | (vars, body) :: rest =>
      match zip_subst vars args with
      | Some s => Some (subst_cst s (add_scope_cst sc body))
      | None => apply_macro_cases sc rest args
      end
  end.

Fixpoint apply_macros_fuel (fuel : nat) (next_sc : ScopeId) (env : MacroEnv) (c : CST) {struct fuel} : CST :=
  match fuel with
  | 0 => c
  | S fuel' =>
      let fix on_list (sc : ScopeId) (e : MacroEnv) (xs : list CST) : list CST :=
        match xs with
        | [] => []
        | x :: xs' => apply_macros_fuel fuel' sc e x :: on_list (S sc) e xs'
        end
      in
      match c with
      | AppCST (Symbol name sp) args asp =>
          match lookup_macro name env with
          | Some cases =>
              match apply_macro_cases next_sc cases args with
              | Some body => apply_macros_fuel fuel' (S next_sc) env body
              | None => AppCST (Symbol name sp) (on_list next_sc env args) asp
              end
          | None => AppCST (Symbol name sp) (on_list next_sc env args) asp
          end
      | Block stmts tail sp =>
          let (env', kept) := collect_macros_stmts stmts env in
          Block (on_list next_sc env' kept) (apply_macros_fuel fuel' (next_sc + List.length kept) env' tail) sp
      | Tuple elems sp => Tuple (on_list next_sc env elems) sp
      | ListLiteral elems sp => ListLiteral (on_list next_sc env elems) sp
      | SeqOf elems sp => SeqOf (on_list next_sc env elems) sp
      | LetCST n v next sp =>
          LetCST n (apply_macros_fuel fuel' next_sc env v) (apply_macros_fuel fuel' (S next_sc) env next) sp
      | VarCST n v next sp =>
          VarCST n (apply_macros_fuel fuel' next_sc env v) (apply_macros_fuel fuel' (S next_sc) env next) sp
      | AssignCST n v sp =>
          AssignCST n (apply_macros_fuel fuel' next_sc env v) sp
      | AppCST f args asp =>
          AppCST (apply_macros_fuel fuel' next_sc env f) (on_list (S next_sc) env args) asp
      | ImplicitAppCST f args asp =>
          ImplicitAppCST (apply_macros_fuel fuel' next_sc env f) (on_list (S next_sc) env args) asp
      | IfCST c0 t e sp =>
          IfCST (apply_macros_fuel fuel' next_sc env c0) (apply_macros_fuel fuel' (S next_sc) env t)
            (apply_macros_fuel fuel' (S (S next_sc)) env e) sp
      | DefCST n tps ps rt body sp =>
          DefCST n tps ps (apply_macros_fuel fuel' next_sc env rt)
            (apply_macros_fuel fuel' (S next_sc) env body) sp
      | LamCST n ty body sp =>
          let ty' :=
            match ty with
            | Some t => Some (apply_macros_fuel fuel' next_sc env t)
            | None => None
            end
          in
          LamCST n ty' (apply_macros_fuel fuel' (S next_sc) env body) sp
      | FieldAccessCST e f sp => FieldAccessCST (apply_macros_fuel fuel' next_sc env e) f sp
      | MatchCST e cases sp =>
          MatchCST (apply_macros_fuel fuel' next_sc env e)
            (map (fun p => (fst p, apply_macros_fuel fuel' (S next_sc) env (snd p))) cases) sp
      | DoCST op args sp =>
          DoCST (apply_macros_fuel fuel' next_sc env op) (on_list (S next_sc) env args) sp
      | HandleCST body eff shallow multishot hs sp =>
          HandleCST (apply_macros_fuel fuel' next_sc env body) eff shallow multishot
            (on_list (S next_sc) env hs) sp
      | BoxCST inner sp => BoxCST (apply_macros_fuel fuel' next_sc env inner) sp
      | UnboxCST inner sp => UnboxCST (apply_macros_fuel fuel' next_sc env inner) sp
      | ExtensionCST n tps tgt meths sp =>
          ExtensionCST n tps (apply_macros_fuel fuel' next_sc env tgt) (on_list (S next_sc) env meths) sp
      | ModuleCST n ps seal body sp =>
          let (env', kept) := collect_macros_stmts body env in
          ModuleCST n ps seal (on_list next_sc env' kept) sp
      | FunctorAppCST f args sp =>
          FunctorAppCST (apply_macros_fuel fuel' next_sc env f) (on_list (S next_sc) env args) sp
      | PackCST m sig sp =>
          PackCST (apply_macros_fuel fuel' next_sc env m) (apply_macros_fuel fuel' (S next_sc) env sig) sp
      | UnpackCST n sig e body sp =>
          UnpackCST n (apply_macros_fuel fuel' next_sc env sig)
            (apply_macros_fuel fuel' (S next_sc) env e)
            (apply_macros_fuel fuel' (S (S next_sc)) env body) sp
      | _ => c
      end
  end.

Definition apply_macros (env : MacroEnv) (c : CST) : CST :=
  apply_macros_fuel (cst_fuel c) 1 env c.

Definition expand_cst_top (expr : CST) : CST :=
  let expanded := fst (expand_cst (cst_fuel expr) [] expr) in
  apply_macros [] expanded.

Definition expand_cst_top_env (op_env : OpEnv) (expr : CST) : (CST * OpEnv) :=
  let (expanded, env') := expand_cst (cst_fuel expr) op_env expr in
  (apply_macros [] expanded, env').
