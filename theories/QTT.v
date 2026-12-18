From Stdlib Require Import Strings.String.
From Stdlib Require Import List.
From Stdlib Require Import Bool.
Import ListNotations.

Require Import Chester.AST.

(* ========================================================================== *)
(* Quantitative Type Theory (QTT) Multiplicities — Idris 2 / Atkey / McBride  *)
(*                                                                            *)
(* Quantities (0-1-ω rig):                                                    *)
(*   MultZero (0) : erased at run time (compile-time / type-level only)       *)
(*   MultOne  (1) : linear (must be used exactly once at run time)            *)
(*   MultMany (ω) : unrestricted (0, 1, or more uses)                         *)
(*                                                                            *)
(* All functions are structurally recursive (no fuel).                        *)
(* ========================================================================== *)

Inductive Multiplicity : Type :=
  | MultZero : Multiplicity
  | MultOne  : Multiplicity
  | MultMany : Multiplicity.

Definition mult_eqb (m1 m2 : Multiplicity) : bool :=
  match m1, m2 with
  | MultZero, MultZero | MultOne, MultOne | MultMany, MultMany => true
  | _, _ => false
  end.

Definition mult_add (m1 m2 : Multiplicity) : Multiplicity :=
  match m1, m2 with
  | MultZero, m => m
  | m, MultZero => m
  | _, _ => MultMany
  end.

Definition mult_mul (m1 m2 : Multiplicity) : Multiplicity :=
  match m1, m2 with
  | MultZero, _ | _, MultZero => MultZero
  | MultOne, m => m
  | m, MultOne => m
  | MultMany, MultMany => MultMany
  end.

(* Proved semiring laws for the 0-1-ω rig (no axioms). *)
Lemma mult_add_comm : forall a b, mult_add a b = mult_add b a.
Proof. destruct a, b; reflexivity. Qed.

Lemma mult_add_assoc : forall a b c, mult_add (mult_add a b) c = mult_add a (mult_add b c).
Proof. destruct a, b, c; reflexivity. Qed.

Lemma mult_add_0_l : forall a, mult_add MultZero a = a.
Proof. destruct a; reflexivity. Qed.

Lemma mult_mul_comm : forall a b, mult_mul a b = mult_mul b a.
Proof. destruct a, b; reflexivity. Qed.

Lemma mult_mul_assoc : forall a b c, mult_mul (mult_mul a b) c = mult_mul a (mult_mul b c).
Proof. destruct a, b, c; reflexivity. Qed.

Lemma mult_mul_1_l : forall a, mult_mul MultOne a = a.
Proof. destruct a; reflexivity. Qed.

Lemma mult_mul_0_l : forall a, mult_mul MultZero a = MultZero.
Proof. destruct a; reflexivity. Qed.

Lemma mult_distrib_l : forall a b c,
  mult_mul a (mult_add b c) = mult_add (mult_mul a b) (mult_mul a c).
Proof. destruct a, b, c; reflexivity. Qed.

(* Atkey (LICS '18 §2.1.1): positivity and zero-product property of the usage semiring. *)
Lemma mult_pos : forall a b,
  mult_add a b = MultZero -> a = MultZero /\ b = MultZero.
Proof. destruct a, b; simpl; intro H; try discriminate; split; reflexivity. Qed.

Lemma mult_zero_prod : forall a b,
  mult_mul a b = MultZero -> a = MultZero \/ b = MultZero.
Proof. destruct a, b; simpl; intro H; try discriminate; auto. Qed.

Lemma mult_add_0_r : forall a, mult_add a MultZero = a.
Proof. destruct a; reflexivity. Qed.

Lemma mult_mul_1_r : forall a, mult_mul a MultOne = a.
Proof. destruct a; reflexivity. Qed.

Lemma mult_mul_0_r : forall a, mult_mul a MultZero = MultZero.
Proof. destruct a; reflexivity. Qed.

Lemma mult_distrib_r : forall a b c,
  mult_mul (mult_add a b) c = mult_add (mult_mul a c) (mult_mul b c).
Proof. destruct a, b, c; reflexivity. Qed.

(* Peel multiplicity annotation encoded on parameter types (`#qtt_0` / `#qtt_1`). *)
Fixpoint peel_mult (ty : AST) {struct ty} : Multiplicity * AST :=
  match ty with
  | AstSpan _ inner => peel_mult inner
  | AstApp f [inner] =>
      match f with
      | AstRef "#qtt_0" => (MultZero, inner)
      | AstRef "#qtt_1" => (MultOne, inner)
      | AstSpan _ (AstRef "#qtt_0") => (MultZero, inner)
      | AstSpan _ (AstRef "#qtt_1") => (MultOne, inner)
      | _ => (MultMany, ty)
      end
  | _ => (MultMany, ty)
  end.

Definition wrap_mult (m : Multiplicity) (ty : AST) : AST :=
  match m with
  | MultZero => AstApp (AstRef "#qtt_0") [ty]
  | MultOne => AstApp (AstRef "#qtt_1") [ty]
  | MultMany => ty
  end.

Lemma peel_wrap_mult_zero : forall ty, peel_mult (wrap_mult MultZero ty) = (MultZero, ty).
Proof. reflexivity. Qed.

Lemma peel_wrap_mult_one : forall ty, peel_mult (wrap_mult MultOne ty) = (MultOne, ty).
Proof. reflexivity. Qed.

Definition qtt_pat_bounds (p : PatternAST) : list string :=
  match p with
  | PatWildcard => []
  | PatVar n => [n]
  | PatConstructor _ vs => vs
  end.

Definition qtt_str_in (x : string) (xs : list string) : bool :=
  existsb (String.eqb x) xs.

(* Check if an expression is a compile-time `decreases(...)` clause (erased). *)
Definition is_decreases_call (t : AST) : bool :=
  match t with
  | AstApp (AstRef "decreases") _ => true
  | AstApp (AstSpan _ (AstRef "decreases")) _ => true
  | AstSpan _ (AstApp (AstRef "decreases") _) => true
  | _ => false
  end.

(* Check if an erased (0-multiplicity) variable [x] is matched on directly. *)
Fixpoint matches_erased_var (x : string) (t : AST) {struct t} : bool :=
  match t with
  | AstSpan _ i => matches_erased_var x i
  | AstTuple xs => existsb (matches_erased_var x) xs
  | AstBlock stmts tail =>
      let fix go (ls : list AST) : bool :=
        match ls with
        | [] => matches_erased_var x tail
        | s :: rest =>
            match s with
            | AstLet n v | AstVar n v =>
                if String.eqb n x then matches_erased_var x v
                else orb (matches_erased_var x v) (go rest)
            | _ => orb (matches_erased_var x s) (go rest)
            end
        end
      in go stmts
  | AstApp f args =>
      if is_decreases_call t then false
      else orb (matches_erased_var x f) (existsb (matches_erased_var x) args)
  | AstImplicitApp f _ => matches_erased_var x f
  | AstLam n _ body => if String.eqb n x then false else matches_erased_var x body
  | AstDo e args => orb (matches_erased_var x e) (existsb (matches_erased_var x) args)
  | AstHandle e _ hs =>
      orb (matches_erased_var x e) (existsb (fun p => matches_erased_var x (snd p)) hs)
  | AstLet _ v | AstVar _ v | AstAssign _ v | AstBox v _ | AstUnbox v | AstFieldAccess v _ =>
      matches_erased_var x v
  | AstIf c th el =>
      orb (matches_erased_var x c) (orb (matches_erased_var x th) (matches_erased_var x el))
  | AstDef n _ ps _ body _ =>
      if qtt_str_in x (n :: map fst ps) then false else matches_erased_var x body
  | AstMatch scrut cases =>
      let scrut_is_x :=
        match scrut with
        | AstRef y => String.eqb x y
        | AstSpan _ (AstRef y) => String.eqb x y
        | _ => false
        end
      in
      orb scrut_is_x
        (orb (matches_erased_var x scrut)
             (existsb
                (fun c =>
                   if qtt_str_in x (qtt_pat_bounds (fst c)) then false
                   else matches_erased_var x (snd c))
                cases))
  | AstUnpack n _ e b =>
      orb (matches_erased_var x e)
          (if String.eqb n x then false else matches_erased_var x b)
  | _ => false
  end.

(* Extract parameter multiplicities of every `AstDef` / `AstFunTy` in an environment
   so `App` can implement Atkey's `Γ1 + π Γ2` scaling rule. *)
Definition fn_mults_of_params (ps : list (string * AST)) : list Multiplicity :=
  map (fun p => fst (peel_mult (snd p))) ps.

(* Compute runtime usage multiplicity of variable [x] in [t] under callee
   multiplicity environment [fn_mults], implementing Atkey's `Γ1 + π Γ2` scaling:
   - inl err : branch mismatch (e.g., linear var used in one branch of `if`/`match` but not another)
   - inr m   : runtime usage multiplicity m in {0, 1, ω}
   Note: type positions (`AstPi`, `AstFunTy`, type args in `AstImplicitApp`, `decreases(...)`)
   and 0-multiplicity argument positions contribute 0 runtime uses (erased). *)
Fixpoint runtime_usage (fn_mults : list (string * list Multiplicity)) (x : string) (t : AST)
    {struct t} : sum string Multiplicity :=
  let combine_res (r1 r2 : sum string Multiplicity) : sum string Multiplicity :=
    match r1, r2 with
    | inl e, _ => inl e
    | _, inl e => inl e
    | inr m1, inr m2 => inr (mult_add m1 m2)
    end
  in
  let scale_res (pi : Multiplicity) (r : sum string Multiplicity) : sum string Multiplicity :=
    match pi with
    | MultZero => inr MultZero
    | _ =>
        match r with
        | inl e => inl e
        | inr m => inr (mult_mul pi m)
        end
    end
  in
  let fix sum_list (ls : list AST) : sum string Multiplicity :=
    match ls with
    | [] => inr MultZero
    | a :: rest => combine_res (runtime_usage fn_mults x a) (sum_list rest)
    end
  in
  let fix sum_scaled_args (ms : list Multiplicity) (ls : list AST)
      : sum string Multiplicity :=
    match ms, ls with
    | [], [] => inr MultZero
    | [], a :: rest => combine_res (runtime_usage fn_mults x a) (sum_scaled_args [] rest)
    | pi :: ms', a :: rest =>
        combine_res (scale_res pi (runtime_usage fn_mults x a)) (sum_scaled_args ms' rest)
    | _ :: _, [] => inr MultZero
    end
  in
  match t with
  | AstSpan _ i => runtime_usage fn_mults x i
  | AstRef n => if String.eqb x n then inr MultOne else inr MultZero
  | AstUniverse _ | AstStringLit _ | AstIntLit _ | AstBoolLit _
  | AstMeta _ | AstError _ | AstImport _ _ _ _ | AstEnum _ _ _ | AstRecord _ _ _
  | AstFileImport _ _ | AstPi _ _ _ _ | AstFunTy _ _ _ _ | AstSignature _ _
  | AstModTy _ | AstSigVal _ _ _ _ _ | AstTypeDecl _ _ | AstSigWith _ _ =>
      inr MultZero
  | AstTuple xs => sum_list xs
  | AstBlock stmts tail =>
      let fix go (ls : list AST) : sum string Multiplicity :=
        match ls with
        | [] => runtime_usage fn_mults x tail
        | s :: rest =>
            match s with
            | AstLet n v =>
                if String.eqb n x then runtime_usage fn_mults x v
                else combine_res (runtime_usage fn_mults x v) (go rest)
            | AstVar n v =>
                if String.eqb n x then runtime_usage fn_mults x v
                else combine_res (runtime_usage fn_mults x v) (go rest)
            | AstSpan _ (AstLet n v) =>
                if String.eqb n x then runtime_usage fn_mults x v
                else combine_res (runtime_usage fn_mults x v) (go rest)
            | AstSpan _ (AstVar n v) =>
                if String.eqb n x then runtime_usage fn_mults x v
                else combine_res (runtime_usage fn_mults x v) (go rest)
            | _ => combine_res (runtime_usage fn_mults x s) (go rest)
            end
        end
      in go stmts
  | AstApp f args =>
      if is_decreases_call t then inr MultZero
      else
        let arg_ms :=
          match f with
          | AstRef fn =>
              match find (fun p => String.eqb (fst p) fn) fn_mults with
              | Some (_, ms) => ms
              | None => []
              end
          | AstSpan _ (AstRef fn) =>
              match find (fun p => String.eqb (fst p) fn) fn_mults with
              | Some (_, ms) => ms
              | None => []
              end
          | _ => []
          end
        in
        combine_res (runtime_usage fn_mults x f) (sum_scaled_args arg_ms args)
  | AstImplicitApp f _ =>
      (* Implicit type arguments are erased (0-multiplicity). *)
      runtime_usage fn_mults x f
  | AstLam n _ body =>
      if String.eqb n x then inr MultZero else runtime_usage fn_mults x body
  | AstDo e args => combine_res (runtime_usage fn_mults x e) (sum_list args)
  | AstHandle e _ hs =>
      let fix sum_hs (ls : list (string * AST)) : sum string Multiplicity :=
        match ls with
        | [] => inr MultZero
        | (_, b) :: rest => combine_res (runtime_usage fn_mults x b) (sum_hs rest)
        end
      in combine_res (runtime_usage fn_mults x e) (sum_hs hs)
  | AstLet _ v | AstVar _ v | AstAssign _ v | AstBox v _ | AstUnbox v | AstFieldAccess v _ =>
      runtime_usage fn_mults x v
  | AstIf c th el =>
      match runtime_usage fn_mults x c, runtime_usage fn_mults x th, runtime_usage fn_mults x el with
      | inl e, _, _ => inl e
      | _, inl e, _ => inl e
      | _, _, inl e => inl e
      | inr mc, inr mt, inr me =>
          if mult_eqb mt me then inr (mult_add mc mt)
          else inl ("Inconsistent usage of linear name '" ++ x ++ "' across if/else branches")%string
      end
  | AstDef n _ ps _ body _ =>
      if qtt_str_in x (n :: map fst ps) then inr MultZero
      else runtime_usage fn_mults x body
  | AstMatch scrut cases =>
      match runtime_usage fn_mults x scrut with
      | inl e => inl e
      | inr ms =>
          let fix check_cases (cs : list (PatternAST * AST))
              : sum string (option Multiplicity) :=
            match cs with
            | [] => inr None
            | (pat, b) :: rest =>
                let rb :=
                  if qtt_str_in x (qtt_pat_bounds pat) then inr MultZero
                  else runtime_usage fn_mults x b
                in
                match rb, check_cases rest with
                | inl e, _ => inl e
                | _, inl e => inl e
                | inr m1, inr None => inr (Some m1)
                | inr m1, inr (Some m2) =>
                    if mult_eqb m1 m2 then inr (Some m1)
                    else inl ("Inconsistent usage of linear name '" ++ x ++ "' across match branches")%string
                end
            end
          in
          match check_cases cases with
          | inl e => inl e
          | inr None => inr ms
          | inr (Some mb) => inr (mult_add ms mb)
          end
      end
  | AstExtension _ _ _ meths => sum_list meths
  | AstModule _ _ _ body => sum_list body
  | AstFunctorApp f args => combine_res (runtime_usage fn_mults x f) (sum_list args)
  | AstPack m _ => runtime_usage fn_mults x m
  | AstUnpack n _ e b =>
      if String.eqb n x then runtime_usage fn_mults x e
      else combine_res (runtime_usage fn_mults x e) (runtime_usage fn_mults x b)
  end.

(* Check QTT multiplicities for all parameters of a `def`.
   Returns [None] if valid, or [Some err] with an Idris 2-style diagnostic. *)
Definition check_def_qtt (fn_mults : list (string * list Multiplicity))
    (params : list (string * AST)) (body : AST) : option string :=
  let fix go (ps : list (string * AST)) : option string :=
    match ps with
    | [] => None
    | (pname, pty) :: rest =>
        match fst (peel_mult pty) with
        | MultMany => go rest
        | MultZero =>
            if matches_erased_var pname body then
              Some ("Attempt to match on erased argument '" ++ pname ++ "'")%string
            else
              match runtime_usage fn_mults pname body with
              | inr MultZero => go rest
              | _ => Some ("Erased variable '" ++ pname ++ "' is not accessible at run time")%string
              end
        | MultOne =>
            match runtime_usage fn_mults pname body with
            | inl err => Some err
            | inr MultOne => go rest
            | inr MultZero => Some ("There are 0 uses of linear name '" ++ pname ++ "'")%string
            | inr MultMany => Some ("There are 2 or more uses of linear name '" ++ pname ++ "'")%string
            end
        end
    end
  in go params.

(* Key QTT soundness properties (proved in Rocq, no axioms). *)
Lemma runtime_usage_universe_zero : forall fm x s,
  runtime_usage fm x (AstUniverse s) = inr MultZero.
Proof. reflexivity. Qed.

Lemma runtime_usage_pi_zero : forall fm x n a r e,
  runtime_usage fm x (AstPi n a r e) = inr MultZero.
Proof. reflexivity. Qed.

Lemma runtime_usage_decreases_zero : forall fm x args,
  runtime_usage fm x (AstApp (AstRef "decreases") args) = inr MultZero.
Proof. reflexivity. Qed.

Lemma check_def_qtt_unused_linear : forall fm x ty,
  check_def_qtt fm [(x, wrap_mult MultOne ty)] (AstIntLit 0) =
  Some ("There are 0 uses of linear name '" ++ x ++ "'")%string.
Proof. reflexivity. Qed.

Lemma check_def_qtt_dup_linear : forall x ty,
  check_def_qtt [] [(x, wrap_mult MultOne ty)] (AstApp (AstRef "int_add") [AstRef x; AstRef x]) =
  Some ("There are 2 or more uses of linear name '" ++ x ++ "'")%string.
Proof.
  intros x ty. unfold check_def_qtt. simpl.
  destruct (String.eqb x "int_add") eqn:E; rewrite String.eqb_refl; reflexivity.
Qed.

Lemma check_def_qtt_erased_ref : forall fm x ty,
  check_def_qtt fm [(x, wrap_mult MultZero ty)] (AstRef x) =
  Some ("Erased variable '" ++ x ++ "' is not accessible at run time")%string.
Proof.
  intros fm x ty. unfold check_def_qtt. simpl. rewrite String.eqb_refl. reflexivity.
Qed.
