From Stdlib Require Import Strings.String.
From Stdlib Require Import List.
From Stdlib Require Import Bool.
Import ListNotations.

Require Import Chester.AST.
Require Export Chester.Termination.
Require Export Chester.QTT.
Require Export Chester.Positivity.

(* An environment mapping variable names to their inferred types *)
Definition TypeEnv := list (string * AST).

(* Simple lookup function *)
Fixpoint lookup_type (name : string) (env : TypeEnv) : option AST :=
  match env with
  | [] => None
  | (k, v) :: rest => 
      if String.eqb name k then Some v else lookup_type name rest
  end.

(* Result type for type checking *)
Inductive TyResult (A : Type) :=
  | TyOk : A -> TyResult A
  | TyErr : string -> TyResult A.

Arguments TyOk {A}.
Arguments TyErr {A}.

(* A very naive equality checker for AST nodes. 
   In a real dependently typed language, this would be alpha-equivalence + beta-reduction. *)

From Stdlib Require Import Arith.PeanoNat.
Open Scope string_scope.

Definition string_in_list (s : string) (xs : list string) : bool :=
  existsb (String.eqb s) xs.


(* Free-name occurrence (stops under binders of the same name). *)
Fixpoint free_in (name : string) (t : AST) {struct t} : bool :=
  match t with
  | AstRef n => String.eqb n name
  | AstUniverse _ | AstStringLit _ | AstIntLit _ | AstBoolLit _
  | AstMeta _ | AstError _ | AstImport _ _ _ _ | AstEnum _ _ _ | AstRecord _ _ _ =>
      false
  | AstTuple elems => existsb (free_in name) elems
  | AstBlock stmts tail => orb (existsb (free_in name) stmts) (free_in name tail)
  | AstApp f args => orb (free_in name f) (existsb (free_in name) args)
  | AstImplicitApp f args => orb (free_in name f) (existsb (free_in name) args)
  | AstLam n ty body =>
      orb (free_in name ty)
        (if String.eqb n name then false else free_in name body)
  | AstPi n ty ret _ =>
      orb (free_in name ty)
        (if String.eqb n name then false else free_in name ret)
  | AstDo e effs => orb (free_in name e) (existsb (free_in name) effs)
  | AstHandle e _ hs =>
      orb (free_in name e) (existsb (fun p => free_in name (snd p)) hs)
  | AstLet n val => free_in name val
  | AstVar n val => free_in name val
  | AstAssign _ val => free_in name val
  | AstBox e _ => free_in name e
  | AstUnbox e => free_in name e
  | AstIf c th el => orb (free_in name c) (orb (free_in name th) (free_in name el))
  | AstDef _ _ params ret body effs =>
      orb (existsb (fun p => free_in name (snd p)) params)
        (orb (free_in name ret) (free_in name body))
  | AstFunTy _ params ret _ =>
      orb (existsb (fun p => free_in name (snd p)) params) (free_in name ret)
  | AstMatch e cases =>
      orb (free_in name e)
        (existsb
           (fun c =>
              let pat := fst c in
              let body := snd c in
              let bound :=
                match pat with
                | PatVar n => String.eqb n name
                | PatConstructor _ vs => string_in_list name vs
                | PatWildcard => false
                end
              in
              if bound then false else free_in name body)
           cases)
  | AstFieldAccess e _ => free_in name e
  | AstExtension _ _ tgt meths =>
      orb (free_in name tgt) (existsb (free_in name) meths)
  | AstModule _ params seal body =>
      orb (existsb (fun p => free_in name (snd p)) params)
        (orb (match seal with Some s => free_in name s | None => false end)
           (existsb (free_in name) body))
  | AstSignature _ decls => existsb (free_in name) decls
  | AstFunctorApp f args => orb (free_in name f) (existsb (free_in name) args)
  | AstModTy exports => existsb (fun p => free_in name (snd p)) exports
  | AstSigVal _ _ params ret _ =>
      orb (existsb (fun p => free_in name (snd p)) params) (free_in name ret)
  | AstTypeDecl _ (Some ty) => free_in name ty
  | AstTypeDecl _ None => false
  | AstSigWith s eqs =>
      orb (free_in name s) (existsb (fun p => free_in name (snd p)) eqs)
  | AstPack m s => orb (free_in name m) (free_in name s)
  | AstUnpack n s e b =>
      orb (free_in name s)
        (orb (free_in name e)
           (if String.eqb n name then false else free_in name b))
  | AstFileImport _ _ => false
  | AstSpan _ inner => free_in name inner
  end.

(* Rename free occurrences of [old] to [new] (capture-aware: stop under binder [old]). *)
Fixpoint rename_free (old new : string) (t : AST) {struct t} : AST :=
  match t with
  | AstRef n => if String.eqb n old then AstRef new else t
  | AstUniverse _ | AstStringLit _ | AstIntLit _ | AstBoolLit _
  | AstMeta _ | AstError _ | AstImport _ _ _ _ => t
  | AstTuple elems => AstTuple (map (rename_free old new) elems)
  | AstBlock stmts tail =>
      AstBlock (map (rename_free old new) stmts) (rename_free old new tail)
  | AstApp f args => AstApp (rename_free old new f) (map (rename_free old new) args)
  | AstImplicitApp f args =>
      AstImplicitApp (rename_free old new f) (map (rename_free old new) args)
  | AstLam n ty body =>
      let ty' := rename_free old new ty in
      if String.eqb n old then AstLam n ty' body
      else AstLam n ty' (rename_free old new body)
  | AstPi n ty ret effs =>
      let ty' := rename_free old new ty in
      if String.eqb n old then AstPi n ty' ret effs
      else AstPi n ty' (rename_free old new ret) effs
  | AstDo e effs => AstDo (rename_free old new e) (map (rename_free old new) effs)
  | AstHandle e eff hs =>
      AstHandle (rename_free old new e) eff
        (map (fun p => (fst p, rename_free old new (snd p))) hs)
  | AstLet n val => AstLet n (rename_free old new val)
  | AstVar n val => AstVar n (rename_free old new val)
  | AstAssign n val => AstAssign n (rename_free old new val)
  | AstBox e caps => AstBox (rename_free old new e) caps
  | AstUnbox e => AstUnbox (rename_free old new e)
  | AstIf c th el =>
      AstIf (rename_free old new c) (rename_free old new th) (rename_free old new el)
  | AstDef n tp params ret body effs =>
      AstDef n tp
        (map (fun p => (fst p, rename_free old new (snd p))) params)
        (rename_free old new ret) (rename_free old new body) effs
  | AstFunTy tp params ret effs =>
      AstFunTy tp
        (map (fun p => (fst p, rename_free old new (snd p))) params)
        (rename_free old new ret) effs
  | AstEnum n tp vars => AstEnum n tp vars
  | AstMatch e cases =>
      AstMatch (rename_free old new e)
        (map
           (fun c =>
              let pat := fst c in
              let body := snd c in
              let bound :=
                match pat with
                | PatVar n => String.eqb n old
                | PatConstructor _ vs => string_in_list old vs
                | PatWildcard => false
                end
              in
              if bound then c else (pat, rename_free old new body))
           cases)
  | AstRecord n tp fields => AstRecord n tp fields
  | AstFieldAccess e f => AstFieldAccess (rename_free old new e) f
  | AstExtension n tp tgt meths =>
      AstExtension n tp (rename_free old new tgt) (map (rename_free old new) meths)
  | AstModule n params seal body =>
      AstModule n
        (map (fun p => (fst p, rename_free old new (snd p))) params)
        (match seal with Some s => Some (rename_free old new s) | None => None end)
        (map (rename_free old new) body)
  | AstSignature n decls => AstSignature n (map (rename_free old new) decls)
  | AstFunctorApp f args =>
      AstFunctorApp (rename_free old new f) (map (rename_free old new) args)
  | AstModTy exports =>
      AstModTy (map (fun p => (fst p, rename_free old new (snd p))) exports)
  | AstSigVal n tp params ret effs =>
      AstSigVal n tp
        (map (fun p => (fst p, rename_free old new (snd p))) params)
        (rename_free old new ret) effs
  | AstTypeDecl n (Some ty) => AstTypeDecl n (Some (rename_free old new ty))
  | AstTypeDecl n None => AstTypeDecl n None
  | AstSigWith s eqs =>
      AstSigWith (rename_free old new s)
        (map (fun p => (fst p, rename_free old new (snd p))) eqs)
  | AstPack m s => AstPack (rename_free old new m) (rename_free old new s)
  | AstUnpack n s e b =>
      let s' := rename_free old new s in
      let e' := rename_free old new e in
      if String.eqb n old then AstUnpack n s' e' b
      else AstUnpack n s' e' (rename_free old new b)
  | AstFileImport n p => AstFileImport n p
  | AstSpan sp inner => AstSpan sp (rename_free old new inner)
  end.

Fixpoint max_str_len (xs : list string) {struct xs} : nat :=
  match xs with
  | [] => 0
  | s :: rest => PeanoNat.Nat.max (String.length s) (max_str_len rest)
  end.

Fixpoint repeat_prime (k : nat) {struct k} : string :=
  match k with
  | 0 => EmptyString
  | S k' => append "'" (repeat_prime k')
  end.

(* Sound fresh-name generator: tries short primed names first, and falls back
   to `base ++ repeat_prime (S (max_str_len avoid))` which is strictly longer
   than every string in [avoid] (proved in [fresh_name_not_in_avoid]). *)
Definition fresh_name (base : string) (avoid : list string) : string :=
  let fix go (cand : string) (rem : list string) {struct rem} : string :=
    match rem with
    | [] =>
        if string_in_list cand avoid then
          append base (repeat_prime (S (max_str_len avoid)))
        else cand
    | _ :: rest =>
        if string_in_list cand avoid then go (append cand "'") rest else cand
    end
  in
  go (append base "'") avoid.

Lemma repeat_prime_length : forall k, String.length (repeat_prime k) = k.
Proof. induction k; simpl; [reflexivity | f_equal; exact IHk]. Qed.

Lemma append_length : forall s1 s2,
  String.length (append s1 s2) = String.length s1 + String.length s2.
Proof. induction s1; intros; simpl; [reflexivity | f_equal; apply IHs1]. Qed.

Lemma string_in_list_gt_max : forall s xs,
  max_str_len xs < String.length s -> string_in_list s xs = false.
Proof.
  intros s xs. induction xs as [|y rest IH]; simpl; intro Hlt; [reflexivity|].
  destruct (String.eqb s y) eqn:E.
  - apply String.eqb_eq in E. subst.
    exfalso. apply PeanoNat.Nat.max_lub_lt_iff in Hlt as [H1 _].
    exact (PeanoNat.Nat.lt_irrefl _ H1).
  - apply IH. apply PeanoNat.Nat.max_lub_lt_iff in Hlt as [_ H2]. exact H2.
Qed.

Lemma fresh_name_not_in_avoid : forall base avoid,
  string_in_list (fresh_name base avoid) avoid = false.
Proof.
  intros base avoid. unfold fresh_name.
  assert (Hgo : forall rem cand,
    string_in_list
      ((fix go (cand0 : string) (rem0 : list string) {struct rem0} : string :=
          match rem0 with
          | [] =>
              if string_in_list cand0 avoid then
                append base (repeat_prime (S (max_str_len avoid)))
              else cand0
          | _ :: rest =>
              if string_in_list cand0 avoid then go (append cand0 "'") rest else cand0
          end) cand rem) avoid = false).
  { induction rem as [|r rest IH]; intros cand; simpl.
    - destruct (string_in_list cand avoid) eqn:E; [|exact E].
      apply string_in_list_gt_max.
      rewrite append_length. simpl. rewrite repeat_prime_length.
      rewrite PeanoNat.Nat.add_succ_r.
      apply PeanoNat.Nat.lt_le_trans with (m := S (max_str_len avoid));
        [apply PeanoNat.Nat.lt_succ_diag_r | apply le_n_S, PeanoNat.Nat.le_add_l].
    - destruct (string_in_list cand avoid) eqn:E; [apply IH | exact E]. }
  apply Hgo.
Qed.

(* Structurally collect all identifier names occurring in [t] (for capture avoidance). *)
Fixpoint collect_names_ast (t : AST) {struct t} : list string :=
  let fix go_list (ls : list AST) : list string :=
    match ls with
    | [] => []
    | x :: xs => app (collect_names_ast x) (go_list xs)
    end
  in
  let fix go_pairs (ps : list (string * AST)) : list string :=
    match ps with
    | [] => []
    | (k, v) :: xs => k :: app (collect_names_ast v) (go_pairs xs)
    end
  in
  let fix go_cases (cs : list (PatternAST * AST)) : list string :=
    match cs with
    | [] => []
    | (_, b) :: xs => app (collect_names_ast b) (go_cases xs)
    end
  in
  match t with
  | AstRef n => [n]
  | AstTuple xs => go_list xs
  | AstBlock ss tail => app (go_list ss) (collect_names_ast tail)
  | AstApp f args => app (collect_names_ast f) (go_list args)
  | AstImplicitApp f args => app (collect_names_ast f) (go_list args)
  | AstLam n ty b => n :: app (collect_names_ast ty) (collect_names_ast b)
  | AstPi n ty r _ => n :: app (collect_names_ast ty) (collect_names_ast r)
  | AstDo e args => app (collect_names_ast e) (go_list args)
  | AstHandle e _ hs => app (collect_names_ast e) (go_pairs hs)
  | AstLet n v | AstVar n v | AstAssign n v => n :: collect_names_ast v
  | AstBox e _ | AstUnbox e | AstFieldAccess e _ | AstSpan _ e => collect_names_ast e
  | AstIf c th el => app (collect_names_ast c) (app (collect_names_ast th) (collect_names_ast el))
  | AstDef n _ ps ret b _ => n :: app (go_pairs ps) (app (collect_names_ast ret) (collect_names_ast b))
  | AstFunTy _ ps ret _ => app (go_pairs ps) (collect_names_ast ret)
  | AstMatch e cs => app (collect_names_ast e) (go_cases cs)
  | AstExtension _ _ tgt ms => app (collect_names_ast tgt) (go_list ms)
  | AstModule _ ps seal b =>
      app (go_pairs ps)
          (app (match seal with Some s => collect_names_ast s | None => [] end) (go_list b))
  | AstSignature _ ds => go_list ds
  | AstFunctorApp f args => app (collect_names_ast f) (go_list args)
  | AstModTy ex => go_pairs ex
  | AstSigVal _ _ ps ret _ => app (go_pairs ps) (collect_names_ast ret)
  | AstTypeDecl _ (Some ty) => collect_names_ast ty
  | AstSigWith s eqs => app (collect_names_ast s) (go_pairs eqs)
  | AstPack m s => app (collect_names_ast m) (collect_names_ast s)
  | AstUnpack n s e b => n :: app (collect_names_ast s) (app (collect_names_ast e) (collect_names_ast b))
  | _ => []
  end.

Definition subst_avoid_list (binder : string) (rho : list (string * AST)) (body : AST)
  : list string :=
  binder :: app (map fst rho) (app (flat_map (fun p => collect_names_ast (snd p)) rho) (collect_names_ast body)).

Definition pat_bound_names (p : PatternAST) : list string :=
  match p with
  | PatWildcard => []
  | PatVar n => [n]
  | PatConstructor _ vs => vs
  end.

(* Capture-avoiding substitution: freshen binders that occur free in [v].
   Fuel is derived from [ast_size] (no hardcoded bound). *)
Fixpoint ast_size (t : AST) {struct t} : nat :=
  let fix sizes (xs : list AST) : nat :=
    match xs with
    | [] => 0
    | x :: rest => ast_size x + sizes rest
    end
  in
  let fix sizes_paired (xs : list (string * AST)) : nat :=
    match xs with
    | [] => 0
    | (_, a) :: rest => ast_size a + sizes_paired rest
    end
  in
  let fix sizes_cases (xs : list (PatternAST * AST)) : nat :=
    match xs with
    | [] => 0
    | (_, a) :: rest => ast_size a + sizes_cases rest
    end
  in
  let fix sizes_variants (xs : list (string * list AST * AST)) : nat :=
    match xs with
    | [] => 0
    | (_, fields, ret0) :: rest => sizes fields + ast_size ret0 + sizes_variants rest
    end
  in
  match t with
  | AstRef _ | AstUniverse _ | AstStringLit _ | AstIntLit _ | AstBoolLit _
  | AstMeta _ | AstError _ | AstImport _ _ _ _ =>
      1
  | AstEnum _ _ vars => S (sizes_variants vars)
  | AstRecord _ _ fields => S (sizes_paired fields)
  | AstTuple elems => S (sizes elems)
  | AstBlock stmts tail => S (sizes stmts + ast_size tail)
  | AstApp f args => S (ast_size f + sizes args)
  | AstImplicitApp f args => S (ast_size f + sizes args)
  | AstLam _ ty body => S (ast_size ty + ast_size body)
  | AstPi _ ty ret _ => S (ast_size ty + ast_size ret)
  | AstDo e effs => S (ast_size e + sizes effs)
  | AstHandle e _ hs => S (ast_size e + sizes_paired hs)
  | AstLet _ val | AstVar _ val | AstAssign _ val => S (ast_size val)
  | AstBox e _ | AstUnbox e | AstFieldAccess e _ | AstSpan _ e => S (ast_size e)
  | AstIf c th el => S (ast_size c + ast_size th + ast_size el)
  | AstDef _ _ params ret body effs =>
      S (sizes_paired params + ast_size ret + ast_size body)
  | AstFunTy _ params ret _ => S (sizes_paired params + ast_size ret)
  | AstMatch e cases => S (ast_size e + sizes_cases cases)
  | AstExtension _ _ tgt meths => S (ast_size tgt + sizes meths)
  | AstModule _ params seal body =>
      S (sizes_paired params
           + match seal with Some s => ast_size s | None => 0 end
           + sizes body)
  | AstSignature _ decls => S (sizes decls)
  | AstFunctorApp f args => S (ast_size f + sizes args)
  | AstModTy exports => S (sizes_paired exports)
  | AstSigVal _ _ params ret _ => S (sizes_paired params + ast_size ret)
  | AstTypeDecl _ (Some ty) => S (ast_size ty)
  | AstTypeDecl _ None => 1
  | AstSigWith s eqs => S (ast_size s + sizes_paired eqs)
  | AstPack m s => S (ast_size m + ast_size s)
  | AstUnpack _ s e b => S (ast_size s + ast_size e + ast_size b)
  | AstFileImport _ _ => 1
  end.

Definition subst_drop_name (n : string) (rho : list (string * AST))
  : list (string * AST) :=
  filter (fun p => negb (String.eqb (fst p) n)) rho.

Definition subst_drop_names (ns : list string) (rho : list (string * AST))
  : list (string * AST) :=
  filter (fun p => negb (string_in_list (fst p) ns)) rho.

Definition subst_captures (n : string) (rho : list (string * AST)) : bool :=
  existsb (fun p => free_in n (snd p)) rho.

(* Simultaneous capture-avoiding substitution: structurally recursive on [body]. *)
Fixpoint subst_ast_env (rho : list (string * AST)) (body : AST) {struct body} : AST :=
  match body with
  | AstRef name =>
      match find (fun p => String.eqb (fst p) name) rho with
      | Some (_, u) => u
      | None => body
      end
  | AstUniverse s =>
      let fix subst_s (r : list (string * AST)) (cur : Sort) {struct r} : Sort :=
        match r with
        | [] => cur
        | (k, AstIntLit n) :: rest => subst_s rest (sort_subst k (OrdFin n) cur)
        | (k, AstRef "omega") :: rest => subst_s rest (sort_subst k (OrdOmega 0) cur)
        | (k, AstRef y) :: rest => subst_s rest (sort_subst k (OrdVar y) cur)
        | _ :: rest => subst_s rest cur
        end
      in AstUniverse (subst_s rho s)
  | AstTuple elems => AstTuple (map (subst_ast_env rho) elems)
  | AstStringLit s => AstStringLit s
  | AstIntLit n => AstIntLit n
  | AstBoolLit b => AstBoolLit b
  | AstBlock stmts tail =>
      let fix subst_stmts (r : list (string * AST)) (ls : list AST) : list AST * list (string * AST) :=
        match ls with
        | [] => ([], r)
        | s :: rest =>
            let s' := subst_ast_env r s in
            let r' :=
              match s with
              | AstLet n _ | AstVar n _ | AstSpan _ (AstLet n _) | AstSpan _ (AstVar n _) =>
                  subst_drop_name n r
              | _ => r
              end
            in
            let (rest', r_final) := subst_stmts r' rest in
            (s' :: rest', r_final)
        end
      in
      let (stmts', rho_tail) := subst_stmts rho stmts in
      AstBlock stmts' (subst_ast_env rho_tail tail)
  | AstApp f args => AstApp (subst_ast_env rho f) (map (subst_ast_env rho) args)
  | AstImplicitApp f args =>
      AstImplicitApp (subst_ast_env rho f) (map (subst_ast_env rho) args)
  | AstLam argName argTy argBody =>
      let newTy := subst_ast_env rho argTy in
      let rho' := subst_drop_name argName rho in
      if subst_captures argName rho' then
        let z := fresh_name argName (subst_avoid_list argName rho' argBody) in
        AstLam z newTy (subst_ast_env ((argName, AstRef z) :: rho') argBody)
      else AstLam argName newTy (subst_ast_env rho' argBody)
  | AstPi argName argTy retTy effs =>
      let newTy := subst_ast_env rho argTy in
      let rho' := subst_drop_name argName rho in
      if subst_captures argName rho' then
        let z := fresh_name argName (subst_avoid_list argName rho' retTy) in
        AstPi z newTy (subst_ast_env ((argName, AstRef z) :: rho') retTy) effs
      else AstPi argName newTy (subst_ast_env rho' retTy) effs
  | AstDo e effs => AstDo (subst_ast_env rho e) (map (subst_ast_env rho) effs)
  | AstHandle e eff hs =>
      AstHandle (subst_ast_env rho e) eff
        (map (fun p => (fst p, subst_ast_env rho (snd p))) hs)
  | AstLet n val => AstLet n (subst_ast_env rho val)
  | AstVar n val => AstVar n (subst_ast_env rho val)
  | AstAssign n val => AstAssign n (subst_ast_env rho val)
  | AstBox e caps => AstBox (subst_ast_env rho e) caps
  | AstUnbox e => AstUnbox (subst_ast_env rho e)
  | AstIf c t e =>
      AstIf (subst_ast_env rho c) (subst_ast_env rho t) (subst_ast_env rho e)
  | AstDef n tp params ret b effs =>
      let params' := map (fun p => (fst p, subst_ast_env rho (snd p))) params in
      let ret' := subst_ast_env rho ret in
      let bound := n :: map fst params in
      let rho_base := subst_drop_names bound rho in
      let fix freshen_params (ps : list (string * AST)) (r : list (string * AST)) {struct ps}
        : list (string * AST) * list (string * AST) :=
        match ps with
        | [] => ([], r)
        | (pn, pty) :: rest =>
            if subst_captures pn rho_base then
              let z := fresh_name pn (pn :: app (map fst rest) (map fst rho_base)) in
              let (ps2, r2) := freshen_params rest ((pn, AstRef z) :: r) in
              ((z, pty) :: ps2, r2)
            else
              let (ps2, r2) := freshen_params rest r in
              ((pn, pty) :: ps2, r2)
        end
      in
      let (params'', rho1) := freshen_params params' rho_base in
      AstDef n tp params'' ret' (subst_ast_env rho1 b) effs
  | AstFunTy tp params ret effs =>
      let params' := map (fun p => (fst p, subst_ast_env rho (snd p))) params in
      let fix go (ps : list (string * AST)) (r : list (string * AST)) {struct ps}
        : list (string * AST) * list (string * AST) :=
        match ps with
        | [] => ([], r)
        | (pn, pty) :: rest =>
            let r' := subst_drop_name pn r in
            if subst_captures pn r' then
              let z := fresh_name pn (pn :: map fst r') in
              let (ps2, r2) := go rest ((pn, AstRef z) :: r') in
              ((z, pty) :: ps2, r2)
            else
              let (ps2, r2) := go rest r' in
              ((pn, pty) :: ps2, r2)
        end
      in
      let (ps', rho1) := go params' rho in
      AstFunTy tp ps' (subst_ast_env rho1 ret) effs
  | AstEnum n tp vars =>
      AstEnum n tp
        (map
           (fun variant =>
              match variant with
              | (ctor, fields, ret0) =>
                  (ctor,
                   map (subst_ast_env rho) fields,
                   subst_ast_env rho ret0)
              end)
           vars)
  | AstMatch expr cases =>
      AstMatch (subst_ast_env rho expr)
        (map
           (fun c =>
              let pat := fst c in
              let bdy := snd c in
              match pat with
              | PatWildcard => (pat, subst_ast_env rho bdy)
              | PatVar n =>
                  let rho' := subst_drop_name n rho in
                  if subst_captures n rho' then
                    let z := fresh_name n (n :: map fst rho') in
                    (PatVar z, subst_ast_env ((n, AstRef z) :: rho') bdy)
                  else (pat, subst_ast_env rho' bdy)
              | PatConstructor ctor vs =>
                  let rho_base := subst_drop_names vs rho in
                  let fix freshen_vs (xs : list string) (r : list (string * AST)) {struct xs}
                    : list string * list (string * AST) :=
                    match xs with
                    | [] => ([], r)
                    | vn :: rest =>
                        if subst_captures vn rho_base then
                          let z := fresh_name vn (vn :: app rest (map fst rho_base)) in
                          let (vs2, r2) := freshen_vs rest ((vn, AstRef z) :: r) in
                          (z :: vs2, r2)
                        else
                          let (vs2, r2) := freshen_vs rest r in
                          (vn :: vs2, r2)
                    end
                  in
                  let (vs', rho1) := freshen_vs vs rho_base in
                  (PatConstructor ctor vs', subst_ast_env rho1 bdy)
              end)
           cases)
  | AstRecord n tp fields => AstRecord n tp fields
  | AstFieldAccess expr f => AstFieldAccess (subst_ast_env rho expr) f
  | AstExtension n tp tgt meths =>
      AstExtension n tp (subst_ast_env rho tgt)
        (map (subst_ast_env rho) meths)
  | AstImport lang alias modp syms => AstImport lang alias modp syms
  | AstModule n params seal body =>
      AstModule n
        (map (fun p => (fst p, subst_ast_env rho (snd p))) params)
        (match seal with
         | Some s => Some (subst_ast_env rho s)
         | None => None
         end)
        (map (subst_ast_env rho) body)
  | AstSignature n decls =>
      AstSignature n (map (subst_ast_env rho) decls)
  | AstFunctorApp f args =>
      AstFunctorApp (subst_ast_env rho f) (map (subst_ast_env rho) args)
  | AstModTy exports =>
      AstModTy (map (fun p => (fst p, subst_ast_env rho (snd p))) exports)
  | AstSigVal n tp params ret effs =>
      AstSigVal n tp
        (map (fun p => (fst p, subst_ast_env rho (snd p))) params)
        (subst_ast_env rho ret) effs
  | AstTypeDecl n (Some ty) => AstTypeDecl n (Some (subst_ast_env rho ty))
  | AstTypeDecl n None => AstTypeDecl n None
  | AstSigWith s eqs =>
      AstSigWith (subst_ast_env rho s)
        (map (fun p => (fst p, subst_ast_env rho (snd p))) eqs)
  | AstPack m s =>
      AstPack (subst_ast_env rho m) (subst_ast_env rho s)
  | AstUnpack n s e b =>
      let s' := subst_ast_env rho s in
      let e' := subst_ast_env rho e in
      let rho' := subst_drop_name n rho in
      if subst_captures n rho' then
        let z := fresh_name n (subst_avoid_list n rho' b) in
        AstUnpack z s' e' (subst_ast_env ((n, AstRef z) :: rho') b)
      else AstUnpack n s' e' (subst_ast_env rho' b)
  | AstFileImport n p => AstFileImport n p
  | AstMeta m => AstMeta m
  | AstSpan sp inner => AstSpan sp (subst_ast_env rho inner)
  | AstError msg => AstError msg
  end.

Definition subst_ast (x : string) (v : AST) (body : AST) : AST :=
  subst_ast_env [(x, v)] body.

Definition as_bool_lit (e : AST) : option bool :=
  match e with
  | AstBoolLit b => Some b
  | AstRef "true" => Some true
  | AstRef "false" => Some false
  | _ => None
  end.

Fixpoint whnf_fuel (fuel : nat) (expr : AST) : AST :=
  match fuel with
  | 0 => expr
  | S fuel' =>
      match expr with
      | AstApp f args =>
          let f0 := whnf_fuel fuel' f in
          let f' :=
            match f0 with
            | AstTuple [inner] => whnf_fuel fuel' inner
            | _ => f0
            end
          in
          match f' with
          | AstLam argName argTy body =>
              match args with
              | arg :: rest =>
                  let body' := subst_ast argName arg body in
                  match rest with
                  | [] => whnf_fuel fuel' body'
                  | _ => whnf_fuel fuel' (AstApp body' rest)
                  end
              | [] => f'
              end
          | AstRef op =>
              match args with
              | [a] =>
                  let a' := whnf_fuel fuel' a in
                  if orb (String.eqb op "bool_not") (String.eqb op "not") then
                    match as_bool_lit a' with
                    | Some b => AstBoolLit (negb b)
                    | None => AstApp f' [a']
                    end
                  else if String.eqb op "nat_pred" then
                    match a' with
                    | AstIntLit n => AstIntLit (PeanoNat.Nat.pred n)
                    | _ => AstApp f' [a']
                    end
                  else AstApp f' args
              | [a; b] =>
                  let a' := whnf_fuel fuel' a in
                  let b' := whnf_fuel fuel' b in
                  if orb (String.eqb op "int_add") (String.eqb op "nat_add") then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstIntLit (m + n)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if orb (String.eqb op "int_sub") (String.eqb op "nat_sub") then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstIntLit (m - n)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if String.eqb op "int_mul" then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstIntLit (m * n)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if orb (String.eqb op "int_eq") (String.eqb op "nat_eq") then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstBoolLit (PeanoNat.Nat.eqb m n)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if orb (String.eqb op "int_ne") (String.eqb op "nat_ne") then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstBoolLit (negb (PeanoNat.Nat.eqb m n))
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if String.eqb op "int_lt" then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstBoolLit (PeanoNat.Nat.ltb m n)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if String.eqb op "int_le" then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstBoolLit (PeanoNat.Nat.leb m n)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if String.eqb op "int_gt" then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstBoolLit (PeanoNat.Nat.ltb n m)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if String.eqb op "int_ge" then
                    match a', b' with
                    | AstIntLit m, AstIntLit n => AstBoolLit (PeanoNat.Nat.leb n m)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if String.eqb op "bool_and" then
                    match as_bool_lit a', as_bool_lit b' with
                    | Some x, Some y => AstBoolLit (andb x y)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if String.eqb op "bool_or" then
                    match as_bool_lit a', as_bool_lit b' with
                    | Some x, Some y => AstBoolLit (orb x y)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else if String.eqb op "string_eq" then
                    match a', b' with
                    | AstStringLit s1, AstStringLit s2 => AstBoolLit (String.eqb s1 s2)
                    | _, _ => AstApp f' [a'; b']
                    end
                  else AstApp f' args
              | _ => AstApp f' args
              end
          | _ => AstApp f' args
          end
      | AstIf c t e =>
          match as_bool_lit (whnf_fuel fuel' c) with
          | Some true => whnf_fuel fuel' t
          | Some false => whnf_fuel fuel' e
          | None => expr
          end
      | AstBlock [] tail => whnf_fuel fuel' tail
      | AstBlock (AstLet x v :: rest) tail =>
          let v' := whnf_fuel fuel' v in
          whnf_fuel fuel' (subst_ast x v' (AstBlock rest tail))
      | AstSpan sp inner => whnf_fuel fuel' inner
      | _ => expr
      end
  end.

(* Fuel from term size (same idea as cst_fuel); no hardcoded magic constant. *)
Definition whnf (expr : AST) : AST :=
  whnf_fuel (Nat.mul (S (ast_size expr)) 8) expr.


Fixpoint strip_span (e : AST) : AST :=
  match e with
  | AstSpan _ inner => strip_span inner
  | AstTuple elems => AstTuple (map strip_span elems)
  | AstBlock stmts tail => AstBlock (map strip_span stmts) (strip_span tail)
  | AstApp f args => AstApp (strip_span f) (map strip_span args)
  | AstImplicitApp f args => AstImplicitApp (strip_span f) (map strip_span args)
  | AstLam n ty b => AstLam n (strip_span ty) (strip_span b)
  | AstPi n ty ret effs => AstPi n (strip_span ty) (strip_span ret) effs
  | AstDo e effs => AstDo (strip_span e) effs
  | AstHandle e eff hs => AstHandle (strip_span e) eff (map (fun p => (fst p, strip_span (snd p))) hs)
  | AstLet n val => AstLet n (strip_span val)
  | AstIf c t e => AstIf (strip_span c) (strip_span t) (strip_span e)
  | AstDef n tp p r b effs => AstDef n tp p r b effs
  | AstFunTy tp p r effs => AstFunTy tp p (strip_span r) effs
  | AstMatch expr cases => AstMatch (strip_span expr) cases
  | AstRecord n tp fields => AstRecord n tp fields
  | AstFieldAccess expr f => AstFieldAccess (strip_span expr) f
  | AstExtension n tp tgt meths => AstExtension n tp (strip_span tgt) meths
  | AstModule n params seal body =>
      AstModule n
        (map (fun p => (fst p, strip_span (snd p))) params)
        (match seal with Some s => Some (strip_span s) | None => None end)
        (map strip_span body)
  | AstSignature n decls => AstSignature n (map strip_span decls)
  | AstFunctorApp f args => AstFunctorApp (strip_span f) (map strip_span args)
  | AstModTy exports =>
      AstModTy (map (fun p => (fst p, strip_span (snd p))) exports)
  | AstSigVal n tp params ret effs =>
      AstSigVal n tp
        (map (fun p => (fst p, strip_span (snd p))) params)
        (strip_span ret) effs
  | AstTypeDecl n (Some ty) => AstTypeDecl n (Some (strip_span ty))
  | AstTypeDecl n None => AstTypeDecl n None
  | AstSigWith s eqs =>
      AstSigWith (strip_span s)
        (map (fun p => (fst p, strip_span (snd p))) eqs)
  | AstPack m s => AstPack (strip_span m) (strip_span s)
  | AstUnpack n s e b =>
      AstUnpack n (strip_span s) (strip_span e) (strip_span b)
  | AstFileImport n p => AstFileImport n p
  | _ => e
  end.

Fixpoint equiv_ast_raw (t1 t2 : AST) : bool :=
  match t1, t2 with
  | AstRef n1, AstRef n2 => String.eqb n1 n2
  | AstUniverse s1, AstUniverse s2 => sort_eqb s1 s2
  | AstStringLit s1, AstStringLit s2 => String.eqb s1 s2
  | AstIntLit n1, AstIntLit n2 => Nat.eqb n1 n2
  | AstBoolLit b1, AstBoolLit b2 => Bool.eqb b1 b2
  | AstApp f1 a1, AstApp f2 a2 =>
      let fix equiv_args (xs ys : list AST) : bool :=
        match xs, ys with
        | [], [] => true
        | x :: xs', y :: ys' => andb (equiv_ast_raw x y) (equiv_args xs' ys')
        | _, _ => false
        end
      in andb (equiv_ast_raw f1 f2) (equiv_args a1 a2)
  | AstLam _ ty1 b1, AstLam _ ty2 b2 =>
      andb (equiv_ast_raw ty1 ty2) (equiv_ast_raw b1 b2)
  | AstPi _ ty1 ret1 eff1, AstPi _ ty2 ret2 eff2 =>
      andb (equiv_ast_raw ty1 ty2)
        (andb (equiv_ast_raw ret1 ret2)
          (orb (effect_row_subsumes eff1 eff2) (effect_row_subsumes eff2 eff1)))
  | AstFunTy tp1 p1 r1 e1, AstFunTy tp2 p2 r2 e2 =>
      let fix equiv_strs (xs ys : list string) : bool :=
        match xs, ys with
        | [], [] => true
        | x :: xs', y :: ys' => andb (String.eqb x y) (equiv_strs xs' ys')
        | _, _ => false
        end
      in
      let fix equiv_params (xs ys : list (string * AST)) : bool :=
        match xs, ys with
        | [], [] => true
        | (_, tx) :: xs', (_, ty) :: ys' =>
            andb (equiv_ast_raw tx ty) (equiv_params xs' ys')
        | _, _ => false
        end
      in
      andb (equiv_strs tp1 tp2)
        (andb (equiv_params p1 p2)
          (andb (equiv_ast_raw r1 r2)
            (orb (effect_row_subsumes e1 e2) (effect_row_subsumes e2 e1))))
  | AstMeta m1, AstMeta m2 => Nat.eqb m1 m2
  | _, _ => false
  end.

Definition equiv_ast (t1 t2 : AST) : bool :=
  equiv_ast_raw (strip_span (whnf t1)) (strip_span (whnf t2)).

Definition TypeUniverse := AstRef "Type".
Definition IntType := AstRef "Integer".
Definition StringType := AstRef "String".
Definition BoolType := AstRef "Boolean".
Definition AnyType := AstRef "Any".
Definition UnitType := AstRef "Unit".

From Stdlib Require Import Ascii.

Definition name_is_upper (s : string) : bool :=
  match s with
  | EmptyString => false
  | String c _ =>
      let n := nat_of_ascii c in
      (PeanoNat.Nat.leb 65 n) && (PeanoNat.Nat.leb n 90)
  end.

Fixpoint string_starts_with (pre s : string) : bool :=
  match pre, s with
  | EmptyString, _ => true
  | String pc pre', String sc s' =>
      if Ascii.eqb pc sc then string_starts_with pre' s' else false
  | _, _ => false
  end.

Definition is_preamble_prim (name : string) : bool :=
  let fix in_list (xs : list string) : bool :=
    match xs with
    | [] => false
    | x :: rest => if String.eqb name x then true else in_list rest
    end
  in
  in_list
    ["int_add"; "int_sub"; "int_mul"; "int_div"; "int_mod"; "int_neg";
     "int_eq"; "int_ne"; "int_lt"; "int_gt"; "int_le"; "int_ge";
     "nat_add"; "nat_sub"; "nat_pred"; "nat_eq"; "nat_ne"; "nat_lt"; "nat_gt"; "nat_le"; "nat_ge";
     "ord_add"; "ord_sub"; "ord_pred"; "ord_eq"; "ord_ne"; "ord_lt"; "ord_gt"; "ord_le"; "ord_ge";
     "ord_is_zero"; "ord_is_succ"; "ord_is_limit"; "ord_offset"; "ordinal_from_nat";
     "bool_or"; "bool_and"; "bool_not";
     "string_eq"; "string_concat"; "string_length"; "string_substring";
     "string_char_at"; "string_append"; "string_to_int"; "int_to_string";
     "list_length"; "list_get"; "list_empty"; "list_insert_first"; "advance";
     "true"; "false"; "null"; "undefined"; "resume";
     "refl"; "sym"; "trans"; "cong";
     "fmt"; "math"; "os"; "console"].

(* Mirror the elaborator: uppercase names remain accepted for legacy type and
   constructor references, alongside explicit runtime hooks. *)
Definition is_allowed_unbound (name : string) : bool :=
  orb (name_is_upper name)
    (orb (is_preamble_prim name)
      (orb (string_starts_with "prim__" name)
        (string_starts_with "__" name))).

Definition is_universe_ty (t : AST) : bool :=
  match strip_span (whnf t) with
  | AstUniverse _ => true
  | AstRef n =>
      orb (String.eqb n "Type")
        (orb (String.eqb n "TypeUniverse")
          (orb (String.eqb n "Prop")
            (orb (String.eqb n "SSet")
              (orb (String.eqb n "OrdinalUniv") (String.eqb n "SizeUniv")))))
  | _ => false
  end.

Definition sort_of_ast_ty (t : AST) : Sort :=
  match strip_span (whnf t) with
  | AstUniverse s => s
  | AstRef "Prop" => SortUniv SortProp (OrdFin 0)
  | AstRef "SSet" => SortUniv SortSSet (OrdFin 0)
  | AstRef "OrdinalUniv" => SortOrdinalUniv
  | AstRef "SizeUniv" => SortSizeUniv
  | _ => SortType0
  end.

Definition is_type_param_ref (n : string) : bool :=
  (* Single uppercase letter — surface type-param names (T, A, B) before subst. *)
  match n with
  | String c EmptyString =>
      let k := nat_of_ascii c in
      andb (PeanoNat.Nat.leb 65 k) (PeanoNat.Nat.leb k 90)
  | _ => false
  end.

(** Explicit inference wildcards only ([Any], [Unknown]).
    Single-letter surface type params ([T], [A], …) are *not* wildcards:
    they compare by name (after env / seal subst). See LITERATURE §4 design. *)
Definition is_wildcard_ty (t : AST) : bool :=
  match strip_span (whnf t) with
  | AstRef n =>
      orb (String.eqb n "Any") (String.eqb n "Unknown")
  | _ => false
  end.

(** Core-side prenex instantiate: substitute [AstFunTy] type parameters with
    [Any] so applications like [Some(42)] do not require soft [T]≡[Int].
    Polymorphic *bodies* still see rigid [T] via env binders. *)
Fixpoint core_subst_tps (tps : list string) (params : list (string * AST))
    (rty : AST) {struct tps} : list (string * AST) * AST :=
  match tps with
  | [] => (params, rty)
  | tp :: tps' =>
      let params' :=
        map (fun p => (fst p, subst_ast tp AnyType (snd p))) params
      in
      core_subst_tps tps' params' (subst_ast tp AnyType rty)
  end.

Definition core_instantiate (ty : AST) : AST :=
  match strip_span (whnf ty) with
  | AstFunTy tps params ret effs =>
      let fr := core_subst_tps tps params ret in
      match fst fr with
      | [] => snd fr
      | _ => AstFunTy [] (fst fr) (snd fr) effs
      end
  | other => other
  end.

Definition is_meta_ty (t : AST) : bool :=
  match strip_span t with
  | AstMeta _ => true
  | _ => false
  end.

Definition is_any_ty (t : AST) : bool :=
  match strip_span (whnf t) with
  | AstRef n => String.eqb n "Any"
  | _ => false
  end.

Definition is_int_ty (t : AST) : bool :=
  match strip_span (whnf t) with
  | AstRef n =>
      orb (String.eqb n "Integer")
        (orb (String.eqb n "Int")
          (orb (String.eqb n "Nat") (String.eqb n "Ordinal")))
  | _ => false
  end.

Definition is_bool_ty (t : AST) : bool :=
  match strip_span (whnf t) with
  | AstRef n =>
      orb (String.eqb n "Bool")
        (orb (String.eqb n "Boolean") (String.eqb n "bool"))
  | _ => false
  end.

Definition is_unit_ty (t : AST) : bool :=
  match strip_span (whnf t) with
  | AstRef n => String.eqb n "Unit"
  | AstTuple [] => true
  | _ => false
  end.

(** Types that are definitely not functions. Applying a value of one of these
    is a type error rather than a soft FFI application. Wildcards ([Any] /
    [Unknown]) and unresolved refs stay permissive. *)
Definition is_non_function_ty (t : AST) : bool :=
  orb (is_int_ty t)
    (orb (is_bool_ty t)
      (orb (is_unit_ty t)
        (orb (is_universe_ty t)
          (match strip_span (whnf t) with
           | AstRef n => String.eqb n "String"
           | _ => false
           end)))).

(* ------------------------------------------------------------ *)
(* Unknown type names in annotations                            *)
(* ------------------------------------------------------------ *)

(** Type names the checker knows without a declaration. *)
Definition is_builtin_ty_name (n : string) : bool :=
  existsb (String.eqb n)
    ["Integer"; "Int"; "Nat"; "Ordinal"; "String"; "Bool"; "Boolean"; "bool"; "Unit";
     "Type"; "TypeUniverse"; "Prop"; "SSet"; "OrdinalUniv"; "SizeUniv"; "Eq";
     "Any"; "Unknown"; "List"; "Option"; "Pair"; "Result"; "Tuple"; "Span"].

(** Mangled module type components carry their hygiene context with '_'. *)
Fixpoint string_has_underscore (s : string) : bool :=
  match s with
  | EmptyString => false
  | String c rest =>
      orb (Nat.eqb (nat_of_ascii c) 95) (string_has_underscore rest)
  end.

(** Type names declared anywhere in a program (enums, type components,
    records), including nested modules and signatures. *)
Fixpoint declared_ty_names (t : AST) : list string :=
  match t with
  | AstEnum n _ _ => [n]
  | AstTypeDecl n _ => [n]
  | AstRecord n _ _ => [n]
  | AstBlock ss tail => app (flat_map declared_ty_names ss) (declared_ty_names tail)
  | AstSpan _ i => declared_ty_names i
  | AstModule _ _ _ b => flat_map declared_ty_names b
  | AstSignature _ ds => flat_map declared_ty_names ds
  | AstExtension _ _ _ ms => flat_map declared_ty_names ms
  | AstDef _ _ _ _ b _ => declared_ty_names b
  | AstSigWith s eqs =>
      app (declared_ty_names s)
          (flat_map (fun p => declared_ty_names (snd p)) eqs)
  | _ => []
  end.

(** Names mentioned by a type (used to recover declarations from the env). *)
Fixpoint ty_names_in_ty (t : AST) : list string :=
  match t with
  | AstRef n => [n]
  | AstApp f args | AstImplicitApp f args =>
      app (ty_names_in_ty f) (flat_map ty_names_in_ty args)
  | AstFunTy _ ps r _ =>
      app (flat_map (fun p => ty_names_in_ty (snd p)) ps) (ty_names_in_ty r)
  | AstPi _ a r _ => app (ty_names_in_ty a) (ty_names_in_ty r)
  | AstTuple xs => flat_map ty_names_in_ty xs
  | AstTypeDecl n o =>
      n :: (match o with Some d => ty_names_in_ty d | None => [] end)
  | AstFieldAccess e _ => ty_names_in_ty e
  | AstSpan _ i => ty_names_in_ty i
  | _ => []
  end.

(** Type names already mentioned by the accumulated environment (covers
    declarations from previously elaborated files). *)
Definition env_ty_names (env : list (string * AST)) : list string :=
  flat_map (fun kv => fst kv :: ty_names_in_ty (snd kv)) env.

Definition ty_param_names (params : list (string * AST)) : list string :=
  map fst (filter (fun p => is_universe_ty (snd p)) params).

Definition ty_name_ok (scope allowed : list string) (n : string) : bool :=
  orb (is_builtin_ty_name n)
    (orb (is_type_param_ref n)
      (orb (string_has_underscore n)
        (orb (existsb (String.eqb n) scope)
             (existsb (String.eqb n) allowed)))).

(** First offending type name in a type expression (structurally recursive). *)
Fixpoint first_unknown_name (scope allowed : list string)
    (t : AST) {struct t} : option string :=
  let fix go_list (ts : list AST) : option string :=
    match ts with
    | [] => None
    | x :: rest =>
        match first_unknown_name scope allowed x with
        | Some y => Some y
        | None => go_list rest
        end
    end
  in
  match t with
  | AstSpan _ i => first_unknown_name scope allowed i
  | AstRef n => if ty_name_ok scope allowed n then None else Some n
  | AstApp f args =>
      match strip_span f with
      | AstRef "Eq" =>
          (* Eq(a, b) has value arguments; Eq(T, a, b) has type arg T + two values. *)
          match args with
          | [ty_arg; _; _] => first_unknown_name scope allowed ty_arg
          | _ => None
          end
      | _ =>
          match first_unknown_name scope allowed f with
          | Some x => Some x
          | None => go_list args
          end
      end
  | AstImplicitApp f args =>
      match first_unknown_name scope allowed f with
      | Some x => Some x
      | None => go_list args
      end
  | AstTuple xs => go_list xs
  | AstFieldAccess _ _ => None
  | _ => None
  end.

Fixpoint first_unknown_list (scope allowed : list string)
    (ts : list AST) {struct ts} : option string :=
  match ts with
  | [] => None
  | x :: rest =>
      match first_unknown_name scope allowed x with
      | Some y => Some y
      | None => first_unknown_list scope allowed rest
      end
  end.

Fixpoint first_unknown_params (scope allowed : list string)
    (ps : list (string * AST)) {struct ps} : option string :=
  match ps with
  | [] => None
  | (_, ty) :: rest =>
      match first_unknown_name scope allowed (snd (peel_mult ty)) with
      | Some x => Some x
      | None => first_unknown_params scope allowed rest
      end
  end.

Fixpoint unknown_ty_in_variants (scope allowed : list string)
    (vs : list (string * list AST * AST)) {struct vs} : option string :=
  match vs with
  | [] => None
  | (_, fields, _) :: rest =>
      match first_unknown_list scope allowed fields with
      | Some x => Some x
      | None => unknown_ty_in_variants scope allowed rest
      end
  end.

Fixpoint unknown_ty_in_decl (allowed : list string) (d : AST)
    {struct d} : option string :=
  let fix go_decls (allow : list string) (ds : list AST) : option string :=
    match ds with
    | [] => None
    | x :: rest =>
        match unknown_ty_in_decl allow x with
        | Some y => Some y
        | None => go_decls allow rest
        end
    end
  in
  match d with
  | AstSpan _ i => unknown_ty_in_decl allowed i
  | AstDef _ tps params ret _ _ =>
      let scope := app tps (ty_param_names params) in
      match first_unknown_params scope allowed params with
      | Some x => Some x
      | None => first_unknown_name scope allowed ret
      end
  | AstSigVal _ tps params ret _ =>
      let scope := app tps (ty_param_names params) in
      match first_unknown_params scope allowed params with
      | Some x => Some x
      | None => first_unknown_name scope allowed ret
      end
  | AstEnum _ tps variants =>
      unknown_ty_in_variants tps allowed variants
  | AstRecord _ tps fields =>
      first_unknown_params tps allowed fields
  | AstTypeDecl _ (Some ty) => first_unknown_name [] allowed ty
  | AstTypeDecl _ None => None
  | AstBlock ss tail =>
      match go_decls allowed ss with
      | Some x => Some x
      | None => unknown_ty_in_decl allowed tail
      end
  | AstSignature _ ds => go_decls allowed ds
  | AstModule _ _ _ body => go_decls allowed body
  | AstExtension _ tps target methods =>
      match first_unknown_name tps allowed target with
      | Some x => Some x
      | None => go_decls (app tps allowed) methods
      end
  | _ => None
  end.

Definition unknown_ty_in_program (env : list (string * AST)) (prog : AST)
  : option string :=
  unknown_ty_in_decl
    (app (env_ty_names env) (declared_ty_names prog)) prog.

(** Top-level [def] names of a program (module bodies are separate scopes). *)
Fixpoint top_def_names (prog : AST) : list string :=
  match prog with
  | AstDef n _ _ _ _ _ => [n]
  | AstBlock ss _ => flat_map top_def_names ss
  | AstSpan _ i => top_def_names i
  | _ => []
  end.

Fixpoint first_dup (seen names : list string) {struct names} : option string :=
  match names with
  | [] => None
  | n :: rest =>
      if existsb (String.eqb n) seen then Some n
      else first_dup (n :: seen) rest
  end.

(** Two definitions of the same top-level name would emit duplicate Go
    functions, which [go build] rejects. *)
Definition duplicate_def_in_program (prog : AST) : option string :=
  first_dup [] (top_def_names prog).

(** Effect labels mentioned by declared rows on defs / signature members. *)
Fixpoint declared_effect_labels (prog : AST) : list EffectRef :=
  match prog with
  | AstDef _ _ _ _ _ effs => effs
  | AstSigVal _ _ _ _ effs => effs
  | AstBlock ss _ => flat_map declared_effect_labels ss
  | AstSpan _ i => declared_effect_labels i
  | AstModule _ _ _ b => flat_map declared_effect_labels b
  | AstSignature _ ds => flat_map declared_effect_labels ds
  | _ => []
  end.

Definition effect_label_known (declared : list string) (n : string) : bool :=
  orb (String.eqb n "div")
    (orb (String.eqb n "io") (existsb (String.eqb n) declared)).

(** A declared row such as [/ {nope}] must name a declared effect (or the
    builtin [div] / [io] classifiers). *)
Definition unknown_effect_label (declared : list string) (prog : AST)
  : option string :=
  let fix go (es : list EffectRef) : option string :=
    match es with
    | [] => None
    | EffectRowVar _ :: rest => go rest
    | UserEffect n :: rest =>
        if effect_label_known declared n then go rest else Some n
    | BuiltinEffect n :: rest =>
        if effect_label_known declared n then go rest else Some n
    end
  in go (declared_effect_labels prog).

(** Conservative exhaustiveness for the builtin enums: if every case is a
    constructor of the same builtin enum and a variant is missing, reject.
    Wildcards, variables and user enums stay permissive. *)
Definition match_missing_builtin_variant
    (cases : list (PatternAST * AST)) : option string :=
  let ctor_names : list (option string) :=
    map (fun c => match fst c with
                  | PatConstructor n _ => Some n
                  | _ => None
                  end) cases
  in
  if existsb (fun x => match x with None => true | Some _ => false end) ctor_names
  then None
  else
    let names : list string :=
      map (fun x => match x with Some n => n | None => EmptyString end) ctor_names
    in
    let all_in (vs : list string) : bool :=
      forallb (fun n => existsb (String.eqb n) vs) names
    in
    let missing (vs : list string) : option string :=
      find (fun v => negb (existsb (String.eqb v) names)) vs
    in
    if all_in ["Some"; "None"] then missing ["Some"; "None"]
    else if all_in ["Ok"; "Err"] then missing ["Ok"; "Err"]
    else None.

(** Check constructor pattern arity against the scrutinee's [enum] declaration
    in [env] (avoiding false clashes when two different enums share a constructor
    name such as [TokenKind.Symbol] vs [CST.Symbol]). *)
Definition match_ctor_arity_err (env : TypeEnv) (scrut_ty : AST)
    (cases : list (PatternAST * AST)) : option string :=
  let ename_opt :=
    match strip_span (whnf scrut_ty) with
    | AstRef n => Some n
    | AstApp f _ =>
        match strip_span f with
        | AstRef n => Some n
        | _ => None
        end
    | _ => None
    end
  in
  let variants_opt :=
    match ename_opt with
    | Some ename =>
        match find (fun p => String.eqb (fst p) ("#enum_" ++ ename)%string) env with
        | Some (_, AstEnum _ _ variants) => Some variants
        | _ => None
        end
    | None => None
    end
  in
  let fix go (cs : list (PatternAST * AST)) {struct cs} : option string :=
    match cs with
    | [] => None
    | (PatConstructor cname vs, _) :: rest =>
        match variants_opt with
        | Some variants =>
            match find (fun v => String.eqb (fst (fst v)) cname) variants with
            | Some ((_, fields), _) =>
                if Nat.eqb (List.length vs) (List.length fields) then go rest
                else Some ("Wrong number of fields for constructor: " ++ cname)%string
            | None => go rest
            end
        | None => go rest
        end
    | _ :: rest => go rest
    end
  in go cases.

(** Exhaustiveness for user-defined [enum]s registered in [env] as `"#enum_" ++ ename`. *)
Definition match_missing_user_enum_variant (env : TypeEnv) (scrut_ty : AST)
    (cases : list (PatternAST * AST)) : option string :=
  let ename_opt :=
    match strip_span (whnf scrut_ty) with
    | AstRef n => Some n
    | AstApp f _ =>
        match strip_span f with
        | AstRef n => Some n
        | _ => None
        end
    | _ => None
    end
  in
  match ename_opt with
  | None => None
  | Some ename =>
      match find (fun p => String.eqb (fst p) ("#enum_" ++ ename)%string) env with
      | Some (_, AstEnum _ _ variants) =>
          let vnames := map (fun v => fst (fst v)) variants in
          let has_catchall :=
            existsb
              (fun c =>
                 match fst c with
                 | PatWildcard => true
                 | PatVar n => negb (existsb (String.eqb n) vnames)
                 | PatConstructor _ _ => false
                 end)
              cases
          in
          if has_catchall then None
          else
            let covered :=
              flat_map
                (fun c =>
                   match fst c with
                   | PatConstructor n _ => [n]
                   | PatVar n => if existsb (String.eqb n) vnames then [n] else []
                   | PatWildcard => []
                   end)
                cases
            in
            find (fun v => negb (existsb (String.eqb v) covered)) vnames
      | _ => None
      end
  end.

Lemma match_missing_user_enum_wildcard : forall env scrut_ty body rest,
  match_missing_user_enum_variant env scrut_ty ((PatWildcard, body) :: rest) = None.
Proof.
  intros env scrut_ty body rest.
  unfold match_missing_user_enum_variant.
  destruct (match strip_span (whnf scrut_ty) with
            | AstRef n => Some n
            | AstApp f _ => match strip_span f with AstRef n => Some n | _ => None end
            | _ => None
            end); [|reflexivity].
  destruct (find (fun p => String.eqb (fst p) ("#enum_" ++ s)%string) env)
    as [[? [| | | | | | | | | | | | | | | | | | | | | | | | | | | | | | | | | | | | | | |]]|];
    try reflexivity.
Qed.

(** Peel [AstFunTy] params against a curried [AstPi] telescope (struct on params). *)
Fixpoint funty_pi_compat (params : list (string * AST)) (ret pi : AST) {struct params} : bool :=
  match params with
  | [] =>
      match strip_span (whnf pi) with
      | AstPi _ _ _ _ => false
      | _ =>
          (* Defer full types_compat to avoid mutual recursion; name aliases only. *)
          orb (equiv_ast_raw ret pi)
            (orb (is_any_ty ret)
              (orb (is_any_ty pi)
                (orb (andb (is_int_ty ret) (is_int_ty pi))
                  (orb (andb (is_bool_ty ret) (is_bool_ty pi))
                    (orb (andb (is_unit_ty ret) (is_unit_ty pi))
                      (andb (is_universe_ty ret) (is_universe_ty pi)))))))
      end
  | (_, ty) :: rest =>
      match strip_span (whnf pi) with
      | AstPi _ ty2 ret2 _ =>
          andb
            (orb (equiv_ast_raw ty ty2)
              (orb (is_any_ty ty) (is_any_ty ty2)))
            (funty_pi_compat rest ret ret2)
      | _ => false
      end
  end.

(* Soft equality: structural (equiv_ast / FunTy / App / Pi) plus Int/Bool/Unit/Type aliases.
   Effect row compatibility remains an approximation. *)
Fixpoint types_compat_raw (t1 t2 : AST) {struct t1} : bool :=
  orb (equiv_ast_raw t1 t2)
    (orb
      (match t1, t2 with
       | AstFunTy _ p1 r1 e1, AstFunTy _ p2 r2 e2 =>
           let fix params_ok (xs ys : list (string * AST)) : bool :=
             match xs, ys with
             | [], [] => true
             | (_, tx) :: xs', (_, ty) :: ys' =>
                 andb (types_compat_raw tx ty) (params_ok xs' ys')
             | _, _ => false
             end
           in
           andb (params_ok p1 p2)
             (andb (types_compat_raw r1 r2)
               (orb (effect_row_subsumes e1 e2) (effect_row_subsumes e2 e1)))
       | AstPi _ ty1 ret1 e1, AstPi _ ty2 ret2 e2 =>
           andb (types_compat_raw ty1 ty2)
             (andb (types_compat_raw ret1 ret2)
               (orb (effect_row_subsumes e1 e2) (effect_row_subsumes e2 e1)))
       | AstFunTy _ p1 r1 _, AstPi _ _ _ _ => funty_pi_compat p1 r1 t2
       | AstPi _ _ _ _, AstFunTy _ p2 r2 _ => funty_pi_compat p2 r2 t1
       | AstApp f1 a1, AstApp f2 a2 =>
           let fix args_ok (xs ys : list AST) : bool :=
             match xs, ys with
             | [], [] => true
             | x :: xs', y :: ys' =>
                 andb (types_compat_raw x y) (args_ok xs' ys')
             | _, _ => false
             end
           in andb (types_compat_raw f1 f2) (args_ok a1 a2)
       (* List literals are typed [List]; accept against [List(T)] / [List[T]]. *)
       | AstRef n, AstApp (AstRef n') _ => String.eqb n n'
       | AstApp (AstRef n') _, AstRef n => String.eqb n n'
       (* Module path types [M.t] vs [M.t] / bare [t]. *)
       | AstFieldAccess e1 f1, AstFieldAccess e2 f2 =>
           andb (String.eqb f1 f2) (types_compat_raw e1 e2)
       | AstFieldAccess _ f, AstRef n => String.eqb f n
       | AstRef n, AstFieldAccess _ f => String.eqb f n
       | _, _ => false
       end)
      (orb (is_wildcard_ty t1)
        (orb (is_wildcard_ty t2)
          (orb (andb (is_int_ty t1) (is_int_ty t2))
            (orb (andb (is_bool_ty t1) (is_bool_ty t2))
              (orb (andb (is_unit_ty t1) (is_unit_ty t2))
                (andb (is_universe_ty t1) (is_universe_ty t2)))))))).

Definition types_compat (t1 t2 : AST) : bool :=
  types_compat_raw (strip_span (whnf t1)) (strip_span (whnf t2)).

(* Post-elab check against an expected type. Soft aliases (Int/Integer) and
   explicit wildcards [Any]/[Unknown] are accepted; unsolved metas in the
   expected position are deferred (zonk should have removed them). *)
Definition meet_expected (got : AST) (expected : option AST) : TyResult AST :=
  match expected with
  | None => TyOk got
  | Some expTy =>
      if orb (is_wildcard_ty expTy)
           (orb (is_meta_ty expTy) (types_compat got expTy))
      then TyOk got
      else TyErr "type mismatch against expected"
  end.

(*
  Core bidirectional checker for elaborated ASTs (post-elaborator).
  Callers should zonk metas before checking when possible.
*)
(* Termination checking (`effect_has_div`, `check_terminates`,
   `check_scope_termination`) is provided by [Chester.Termination]. *)

(* Module export views are needed while checking nested module paths. *)
Fixpoint core_module_exports_decl (d : AST) {struct d} : list (string * AST) :=
  let fix go_list (ls : list AST) : list (string * AST) :=
    match ls with
    | [] => []
    | x :: xs => app (core_module_exports_decl x) (go_list xs)
    end
  in
  match d with
  | AstDef n tps ps ret _ effs => [(n, AstFunTy tps ps ret effs)]
  | AstSigVal n tps ps ret effs => [(n, AstFunTy tps ps ret effs)]
  | AstTypeDecl n opt => [(n, AstTypeDecl n opt)]
  | AstModule n _ seal body0 =>
      let ex :=
        match seal with
        | Some (AstModTy ex0) => ex0
        | _ => go_list body0
        end
      in [(n, AstModTy ex)]
  | AstSpan _ inner => core_module_exports_decl inner
  | _ => []
  end.

Definition core_module_exports (body : list AST) : list (string * AST) :=
  flat_map core_module_exports_decl body.

Definition peel_eq_ty (ty : AST) : option (AST * AST) :=
  match strip_span (whnf ty) with
  | AstApp f [a; b] =>
      match strip_span f with
      | AstRef "Eq" => Some (a, b)
      | _ => None
      end
  | AstApp f [_; a; b] =>
      match strip_span f with
      | AstRef "Eq" => Some (a, b)
      | _ => None
      end
  | _ => None
  end.

Definition def_eq_bool (a b : AST) : bool :=
  let a' := whnf a in
  let b' := whnf b in
  orb (equiv_ast_raw a' b')
    (match as_bool_lit a', as_bool_lit b' with
     | Some x, Some y => Bool.eqb x y
     | _, _ => false
     end).

(* Core bidirectional checker for elaborated ASTs (post-elaborator). *)
Fixpoint infer_check (env : TypeEnv) (expr : AST) (expected : option AST) {struct expr} : TyResult AST :=
  match expr with
  | AstSpan _ inner => infer_check env inner expected

  | AstRef name =>
      if String.eqb name "refl" then
        match expected with
        | Some exp =>
            match peel_eq_ty exp with
            | Some (lhs, rhs) =>
                if def_eq_bool lhs rhs then TyOk exp
                else TyErr "Proof failed: 'refl' cannot prove Eq — sides are not definitionally equal"
            | None => meet_expected AnyType expected
            end
        | None => TyOk AnyType
        end
      else
      match lookup_type name env with
      | Some ty => meet_expected (core_instantiate ty) expected
      | None =>
          (* [resume] is only in scope inside handler clauses, where the
             elaborator/CoreChecker bind it explicitly. *)
          if String.eqb name "resume" then TyErr "resume outside handler"
          else if is_allowed_unbound name then meet_expected AnyType expected
          else TyErr ("Unbound variable: " ++ name)
      end

  | AstIntLit _ => meet_expected IntType expected
  | AstStringLit _ => meet_expected StringType expected
  | AstBoolLit _ => meet_expected BoolType expected
  | AstUniverse s => meet_expected (AstUniverse (univSort s)) expected
  | AstMeta _ => meet_expected AnyType expected
  | AstError msg => TyErr msg
  | AstTuple elems =>
      (* List literals elaborate as AstTuple values with type List; empty
         tuples are Unit. Check elements, then meet against expected. *)
      let fix check_elems (es : list AST) : TyResult unit :=
        match es with
        | [] => TyOk tt
        | e :: es' =>
            match infer_check env e None with
            | TyOk _ => check_elems es'
            | TyErr err => TyErr err
            end
        end
      in
      match check_elems elems with
      | TyOk _ =>
          let got :=
            match elems with
            | [] => UnitType
            | _ => AstRef "List"%string
            end
          in meet_expected got expected
      | TyErr err => TyErr err
      end

  | AstLam argName argTy body =>
      match expected with
      | Some (AstPi _ expArgTy expRetTy _) =>
          (* Accept unsolved binder metas (elaborator may leave them when the
             lambda was typed under a soft [Any] callee) and ordinary compat. *)
          if orb (types_compat argTy expArgTy) (is_meta_ty argTy) then
            let argTy' := if is_meta_ty argTy then expArgTy else argTy in
            match infer_check ((argName, argTy') :: env) body (Some expRetTy) with
            | TyOk _ => TyOk (AstPi argName argTy' expRetTy [])
            | TyErr e => TyErr e
            end
          else TyErr "Lambda argument type does not match expected Pi type"
      | Some exp =>
          if is_any_ty exp then
            match infer_check ((argName, argTy) :: env) body None with
            | TyOk bodyTy => TyOk (AstPi argName argTy bodyTy [])
            | TyErr e => TyErr e
            end
          else TyErr "Expected Pi type for lambda"
      | None =>
          match infer_check ((argName, argTy) :: env) body None with
          | TyOk bodyTy => TyOk (AstPi argName argTy bodyTy [])
          | TyErr e => TyErr e
          end
      end

  | AstApp func args =>
      (* Dafny-style explicit termination measure: `decreases(e1, ...)`. *)
      let is_decreases :=
        match strip_span func with
        | AstRef "decreases" => true
        | _ => false
        end
      in
      if is_decreases then
        let fix check_meas (as_ : list AST) : TyResult AST :=
          match as_ with
          | [] => meet_expected UnitType expected
          | a :: as' =>
              match infer_check env a None with
              | TyOk _ => check_meas as'
              | TyErr e => TyErr e
              end
          end
        in check_meas args
      else
      (* Propositional equality type `Eq(a, b)` / `Eq(T, a, b)` and proof combinators
         `refl(x)`, `sym(p)`, `trans(p, q)`, `cong(f, p)`. *)
      match strip_span func, args with
      | AstRef "Eq", [a; b] =>
          match infer_check env a None, infer_check env b None with
          | TyOk _, TyOk _ => meet_expected (AstUniverse (SortUniv SortProp (OrdFin 0))) expected
          | TyErr e, _ | _, TyErr e => TyErr e
          end
      | AstRef "Eq", [t; a; b] =>
          match infer_check env t None, infer_check env a None, infer_check env b None with
          | TyOk _, TyOk _, TyOk _ => meet_expected (AstUniverse (SortUniv SortProp (OrdFin 0))) expected
          | TyErr e, _, _ | _, TyErr e, _ | _, _, TyErr e => TyErr e
          end
      | AstRef "refl", [x] =>
          match infer_check env x None with
          | TyErr e => TyErr e
          | TyOk _ =>
              match expected with
              | Some exp =>
                  match peel_eq_ty exp with
                  | Some (lhs, rhs) =>
                      if andb (def_eq_bool x lhs) (def_eq_bool lhs rhs) then TyOk exp
                      else TyErr "Proof failed: 'refl' cannot prove Eq — sides are not definitionally equal"
                  | None => meet_expected (AstApp (AstRef "Eq") [x; x]) expected
                  end
              | None => TyOk (AstApp (AstRef "Eq") [x; x])
              end
          end
      | AstRef "sym", [p] =>
          match infer_check env p None with
          | TyErr e => TyErr e
          | TyOk pty =>
              match peel_eq_ty pty with
              | Some (a, b) => meet_expected (AstApp (AstRef "Eq") [b; a]) expected
              | None => TyErr "Proof failed: 'sym' expects an Eq proof"
              end
          end
      | AstRef "trans", [p; q] =>
          match infer_check env p None, infer_check env q None with
          | TyErr e, _ | _, TyErr e => TyErr e
          | TyOk pty, TyOk qty =>
              match peel_eq_ty pty, peel_eq_ty qty with
              | Some (a, b1), Some (b2, c) =>
                  if def_eq_bool b1 b2 then
                    meet_expected (AstApp (AstRef "Eq") [a; c]) expected
                  else TyErr "Proof failed: 'trans' middle terms are not definitionally equal"
              | _, _ => TyErr "Proof failed: 'trans' expects two Eq proofs"
              end
          end
      | AstRef "cong", [fn_e; p] =>
          match infer_check env fn_e None, infer_check env p None with
          | TyErr e, _ | _, TyErr e => TyErr e
          | TyOk _, TyOk pty =>
              match peel_eq_ty pty with
              | Some (a, b) =>
                  meet_expected (AstApp (AstRef "Eq") [AstApp fn_e [a]; AstApp fn_e [b]]) expected
              | None => TyErr "Proof failed: 'cong' expects an Eq proof"
              end
          end
      | _, _ =>
      (* Builtin type constructors have fixed arity: [List(T)], [Option(T)],
         [Pair(A, B)], [Result(T, E)]. *)
      let ctor_arity_ok :=
        match strip_span func with
        | AstRef n =>
            if String.eqb n "List" then Nat.eqb (length args) 1
            else if String.eqb n "Option" then Nat.eqb (length args) 1
            else if String.eqb n "Pair" then Nat.eqb (length args) 2
            else if String.eqb n "Result" then Nat.eqb (length args) 2
            else true
        | _ => true
        end
      in
      if negb ctor_arity_ok then TyErr "Wrong number of type arguments" else
      (* Always infer a lambda through its body before applying it. A shortcut
         that supplied [Any] as the return type skipped body validation. *)
      let apply_pi (argName : string) (argTy retTy : AST) : TyResult AST :=
        match args with
        | [] => meet_expected (AstPi argName argTy retTy []) expected
        | arg :: rest =>
            match infer_check env arg (Some argTy) with
            | TyOk _ =>
                let nextTy := subst_ast argName arg retTy in
                let fix check_extra (ty : AST) (xs : list AST) {struct xs}
                    : TyResult AST :=
                  match xs with
                  | [] => meet_expected ty expected
                  | x :: xs' =>
                      match strip_span (whnf ty) with
                      | AstPi n2 a2 r2 _ =>
                          match infer_check env x (Some a2) with
                          | TyOk _ => check_extra (subst_ast n2 x r2) xs'
                          | TyErr e => TyErr e
                          end
                      | AstFunTy tps ((pn, pty) :: ps) rty effs =>
                          match infer_check env x (Some pty) with
                          | TyOk _ =>
                              let ps' :=
                                map (fun p => (fst p, subst_ast pn x (snd p))) ps
                              in
                              let rty' := subst_ast pn x rty in
                              match ps' with
                              | [] => check_extra rty' xs'
                              | _ => check_extra (AstFunTy tps ps' rty' effs) xs'
                              end
                          | TyErr e => TyErr e
                          end
                      | AstMeta _ =>
                          match infer_check env x None with
                          | TyOk _ => check_extra AnyType xs'
                          | TyErr e => TyErr e
                          end
                      | AstRef n =>
                          if orb (String.eqb n "Any") (String.eqb n "Unknown") then
                            match infer_check env x None with
                            | TyOk _ => check_extra AnyType xs'
                            | TyErr e => TyErr e
                            end
                          else TyErr "too many arguments"
                      | _ => TyErr "too many arguments"
                      end
                  end
                in check_extra nextTy rest
            | TyErr e => TyErr e
            end
        end
      in
      match infer_check env func None with
      | TyOk fty0 =>
          match strip_span (whnf fty0) with
          | AstPi argName argTy retTy _ =>
              apply_pi argName argTy retTy
          | AstFunTy tps params ret_ty effs =>
              let fr := core_subst_tps tps params ret_ty in
              let paramsI := fst fr in
              let retI := snd fr in
              let fix check_args (ps : list (string * AST)) (rty : AST)
                  (as_ : list AST) {struct as_} : TyResult AST :=
                match as_ with
                | [] =>
                    match ps with
                    | [] => meet_expected rty expected
                    | _ => meet_expected (AstFunTy [] ps rty effs) expected
                    end
                | a :: as' =>
                    match ps with
                    | [] => TyErr "too many arguments"
                    | (pn, pty) :: ps' =>
                        let pty' := snd (peel_mult pty) in
                        match infer_check env a (Some pty') with
                        | TyOk _ =>
                            let ps'' :=
                              map (fun p => (fst p, subst_ast pn a (snd p))) ps'
                            in
                            let rty' := subst_ast pn a rty in
                            check_args ps'' rty' as'
                        | TyErr e => TyErr e
                        end
                    end
                end
              in check_args paramsI retI args
          | AstMeta _ =>
              let fix check_args (as_ : list AST) {struct as_} : TyResult AST :=
                match as_ with
                | [] => meet_expected AnyType expected
                | a :: as' =>
                    match infer_check env a None with
                    | TyOk _ => check_args as'
                    | TyErr e => TyErr e
                    end
                end
              in check_args args
          | AstRef n =>
              (* Soft apply for wildcards and residual ref callees (FFI), but
                 never apply a value whose type is a known non-function.
                 [resume] is only bound by handler clauses. *)
              if String.eqb n "resume" then TyErr "resume outside handler"
              else if is_non_function_ty (AstRef n) then
                match args with
                | [] => meet_expected (AstRef n) expected
                | _ => TyErr "call on non-function"
                end
              else
                let fix check_args (as_ : list AST) {struct as_} : TyResult AST :=
                  match as_ with
                  | [] => meet_expected (AstRef n) expected
                  | a :: as' =>
                      match infer_check env a None with
                      | TyOk _ => check_args as'
                      | TyErr e => TyErr e
                      end
                  end
                in check_args args
          | _ =>
              (* Soft apply when re-inference did not rebuild Pi/FunTy. *)
              let fix check_args (as_ : list AST) {struct as_} : TyResult AST :=
                match as_ with
                | [] => meet_expected fty0 expected
                | a :: as' =>
                    match infer_check env a None with
                    | TyOk _ => check_args as'
                    | TyErr e => TyErr e
                    end
                end
              in check_args args
          end
      | TyErr e => TyErr e
      end
      end

  | AstImplicitApp func args =>
      match infer_check env func None with
      | TyOk ty =>
          let fix check_args (as_ : list AST) : TyResult AST :=
            match as_ with
            | [] => meet_expected ty expected
            | a :: as' =>
                match infer_check env a None with
                | TyOk _ => check_args as'
                | TyErr e => TyErr e
                end
            end
          in check_args args
      | TyErr e => TyErr e
      end

  | AstPi argName argTy retTy effs =>
      match infer_check env argTy None with
      | TyOk argK =>
          if negb (is_universe_ty argK) then TyErr "Argument type of Pi is not a Universe"
          else
            match infer_check ((argName, argTy) :: env) retTy None with
            | TyOk retK =>
                if negb (is_universe_ty retK) then TyErr "Return type of Pi is not a Universe"
                else
                  let s1 := sort_of_ast_ty argK in
                  let s2 := sort_of_ast_ty retK in
                  meet_expected (AstUniverse (piSort argName s1 s2)) expected
            | TyErr e => TyErr e
            end
      | TyErr e => TyErr e
      end

  | AstFunTy _ params ret_ty _ =>
      let fix check_params (ps : list (string * AST)) (e : TypeEnv) : TyResult TypeEnv :=
        match ps with
        | [] => TyOk e
        | (pname, pty) :: rest =>
            match infer_check e pty None with
            | TyOk _ => check_params rest ((pname, pty) :: e)
            | TyErr err => TyErr err
            end
        end
      in
      match check_params params env with
      | TyOk e' =>
          match infer_check e' ret_ty None with
          | TyOk _ => meet_expected TypeUniverse expected
          | TyErr err => TyErr err
          end
      | TyErr err => TyErr err
      end

  | AstBlock stmts ret_expr =>
      match check_scope_termination None stmts with
      | Some err => TyErr err
      | None =>
      let fix prebind (ls : list AST) (e : TypeEnv) : TypeEnv :=
        match ls with
        | [] => e
        | x :: xs =>
            match x with
            | AstDef name tps params ret_ty _ effs =>
                prebind xs ((name, AstFunTy tps params ret_ty effs) :: e)
            | AstSpan _ (AstDef name tps params ret_ty _ effs) =>
                prebind xs ((name, AstFunTy tps params ret_ty effs) :: e)
            | AstTypeDecl name opt =>
                prebind xs ((name, AstTypeDecl name opt) :: e)
            | AstSpan _ (AstTypeDecl name opt) =>
                prebind xs ((name, AstTypeDecl name opt) :: e)
            | AstModule name _ seal body =>
                let fix exports_of (ls : list AST) : list (string * AST) :=
                  match ls with
                  | [] => []
                  | AstDef n tps params ret_ty _ effs :: xs =>
                      (n, AstFunTy tps params ret_ty effs) :: exports_of xs
                  | AstSigVal n tps params ret_ty effs :: xs =>
                      (n, AstFunTy tps params ret_ty effs) :: exports_of xs
                  | AstTypeDecl n opt :: xs =>
                      (n, AstTypeDecl n opt) :: exports_of xs
                  | AstSpan _ (AstDef n tps params ret_ty _ effs) :: xs =>
                      (n, AstFunTy tps params ret_ty effs) :: exports_of xs
                  | AstSpan _ (AstSigVal n tps params ret_ty effs) :: xs =>
                      (n, AstFunTy tps params ret_ty effs) :: exports_of xs
                  | AstSpan _ (AstTypeDecl n opt) :: xs =>
                      (n, AstTypeDecl n opt) :: exports_of xs
                  | AstSpan _ (AstModule n _ seal0 body0) :: xs =>
                      let ex :=
                        match seal0 with
                        | Some (AstModTy ex0) => ex0
                        | _ => core_module_exports body0
                        end
                      in (n, AstModTy ex) :: exports_of xs
                  | AstModule n _ seal0 body0 :: xs =>
                      let ex :=
                        match seal0 with
                        | Some (AstModTy ex0) => ex0
                        | _ => core_module_exports body0
                        end
                      in (n, AstModTy ex) :: exports_of xs
                  | _ :: xs => exports_of xs
                  end
                in
                let ex :=
                  match seal with
                  | Some (AstSignature _ decls) =>
                      let full := exports_of body in
                      let fix filter_sig (ds : list AST) : list (string * AST) :=
                        match ds with
                        | [] => []
                        | AstSigVal n _ _ _ _ :: rest =>
                            match find (fun p => String.eqb (fst p) n) full with
                            | Some p => p :: filter_sig rest
                            | None => filter_sig rest
                            end
                        | AstDef n _ _ _ _ _ :: rest =>
                            match find (fun p => String.eqb (fst p) n) full with
                            | Some p => p :: filter_sig rest
                            | None => filter_sig rest
                            end
                        | AstTypeDecl n _ :: rest =>
                            match find (fun p => String.eqb (fst p) n) full with
                            | Some p => p :: filter_sig rest
                            | None => filter_sig rest
                            end
                        | _ :: rest => filter_sig rest
                        end
                      in filter_sig decls
                  | Some (AstModTy ex0) => ex0
                  | _ => exports_of body
                  end
                in
                prebind xs ((name, AstModTy ex) :: e)
            | AstSignature name decls =>
                prebind xs ((name, AstSignature name decls) :: e)
            | AstFunctorApp _ _ => prebind xs e
            | AstImport _ _ _ syms =>
                let fix bind_syms (ss : list string) (e0 : TypeEnv) : TypeEnv :=
                  match ss with
                  | [] => e0
                  | s :: ss' => bind_syms ss' ((s, AnyType) :: e0)
                  end
                in prebind xs (bind_syms syms e)
            | AstEnum name type_params variants =>
                let enum_ret :=
                  match type_params with
                  | [] => AstRef name
                  | _ => AstApp (AstRef name) (map (fun tp => AstRef tp) type_params)
                  end
                in
                let fix bind_ctors (vs : list (string * list AST * AST)) (e0 : TypeEnv)
                    : TypeEnv :=
                  match vs with
                  | [] => e0
                  | (cname, argTys, _) :: vs' =>
                      let ps := map (fun ty => ("_"%string, ty)) argTys in
                      bind_ctors vs'
                        ((cname, AstFunTy type_params ps enum_ret []) :: e0)
                  end
                in prebind xs (bind_ctors variants (("#enum_" ++ name, AstEnum name type_params variants) :: (name, TypeUniverse) :: e))
            | AstRecord name _ _ => prebind xs ((name, TypeUniverse) :: e)
            | AstExtension _ _ _ meths =>
                let fix bind_meths (ms : list AST) (e0 : TypeEnv) : TypeEnv :=
                  match ms with
                  | [] => e0
                  | m :: ms' =>
                      match m with
                      | AstDef name tps params ret_ty _ effs =>
                          bind_meths ms' ((name, AstFunTy tps params ret_ty effs) :: e0)
                      | AstSpan _ (AstDef name tps params ret_ty _ effs) =>
                          bind_meths ms' ((name, AstFunTy tps params ret_ty effs) :: e0)
                      | _ => bind_meths ms' e0
                      end
                  end
                in prebind xs (bind_meths meths e)
            | _ => prebind xs e
            end
        end
      in
      let env0 := prebind stmts env in
      let fix check_stmts (current_env : TypeEnv) (ls : list AST) : TyResult TypeEnv :=
        match ls with
        | [] => TyOk current_env
        | x :: xs =>
            match x with
            | AstLet name value =>
                match infer_check current_env value None with
                | TyOk valTy => check_stmts ((name, valTy) :: current_env) xs
                | TyErr e => TyErr e
                end
            | AstVar name value =>
                match infer_check current_env value None with
                | TyOk valTy => check_stmts ((name, valTy) :: current_env) xs
                | TyErr e => TyErr e
                end
            | _ =>
                match infer_check current_env x None with
                | TyOk _ => check_stmts current_env xs
                | TyErr e => TyErr e
                end
            end
        end
      in
      match check_stmts env0 stmts with
      | TyOk final_env => infer_check final_env ret_expr expected
      | TyErr e => TyErr e
      end
      end

  | AstLet _ _ => meet_expected UnitType expected
  | AstVar _ value =>
      match infer_check env value None with
      | TyOk _ => meet_expected UnitType expected
      | TyErr e => TyErr e
      end
  | AstAssign _ value =>
      match infer_check env value None with
      | TyOk _ => meet_expected UnitType expected
      | TyErr e => TyErr e
      end

  | AstIf cond thenB elseB =>
      match infer_check env cond None with
      | TyOk condTy =>
          (* The guard must be a Bool; wildcards/metas stay permissive for
             dynamic FFI values. *)
          if orb (is_bool_ty condTy)
               (orb (is_wildcard_ty condTy) (is_meta_ty condTy))
          then
            match infer_check env thenB expected with
            | TyOk thenTy =>
                match infer_check env elseB (Some thenTy) with
                | TyOk _ => TyOk thenTy
                | TyErr e => TyErr e
                end
            | TyErr e => TyErr e
            end
          else TyErr "If condition is not Bool"
      | TyErr e => TyErr e
      end

  | AstDef name type_params params ret_ty body effs =>
      let fix build_env (ps : list (string * AST)) (e : TypeEnv) : TypeEnv :=
        match ps with
        | [] => e
        | (pname, pty) :: rest => build_env rest ((pname, snd (peel_mult pty)) :: e)
        end
      in
      let fun_ty := AstFunTy type_params params ret_ty effs in
      let body_env := (name, fun_ty) :: build_env params env in
      (* QTT multiplicity checking (0 erased, 1 linear, ω unrestricted) with
         Atkey's Γ1 + π Γ2 call-site scaling from [body_env]. *)
      let fn_mults :=
        flat_map
          (fun p =>
             match strip_span (snd p) with
             | AstFunTy _ ps _ _ => [(fst p, fn_mults_of_params ps)]
             | _ => []
             end)
          body_env
      in
      match check_def_qtt fn_mults params body with
      | Some qtt_err => TyErr qtt_err
      | None =>
      (* Structurally decreasing recursion is total. Anything else needs a
         concrete [div] label ([UserEffect] from [/ [div]], or [BuiltinEffect]). *)
      if negb (orb (check_terminates name params body) (effect_has_div effs)) then
        TyErr ("Termination check failed: recursive function '" ++ name ++ "' must declare the 'div' effect")
      else
        match infer_check body_env body (Some ret_ty) with
        | TyOk _ => TyOk fun_ty
        | TyErr e => TyErr e
        end
      end

  | AstMatch expr cases =>
      match infer_check env expr None with
      | TyOk scrut_ty =>
          let fix peel_ctor (ty : AST) (n : nat) {struct n}
              : list AST :=
            match n with
            | 0 => []
            | S n' =>
                match strip_span (whnf ty) with
                | AstPi _ a r _ => a :: peel_ctor r n'
                | AstFunTy _ ((_, a) :: ps) r e =>
                    a :: peel_ctor (AstFunTy [] ps r e) n'
                | _ =>
                    let fix fill (k : nat) : list AST :=
                      match k with
                      | 0 => []
                      | S k' => AnyType :: fill k'
                      end
                    in fill (S n')
                end
            end
          in
          let fix bind_pat (pat : PatternAST) : list (string * AST) :=
            match pat with
            | PatVar n => [(n, scrut_ty)]
            | PatWildcard => []
            | PatConstructor cname vs =>
                let ctor_ty0 :=
                  match find (fun p => String.eqb (fst p) cname) env with
                  | Some (_, ty) => ty
                  | None => AnyType
                  end
                in
                let ctor_ty := core_instantiate ctor_ty0 in
                let tys := peel_ctor ctor_ty (List.length vs) in
                let fix zip (xs : list string) (ys : list AST)
                    : list (string * AST) :=
                  match xs, ys with
                  | [], _ => []
                  | x :: xs', y :: ys' => (x, y) :: zip xs' ys'
                  | x :: xs', [] => (x, AnyType) :: zip xs' []
                  end
                in zip vs tys
            end
          in
          let fix check_cases (cs : list (PatternAST * AST)) : TyResult AST :=
            match cs with
            | [] => TyErr "Empty match"
            | [(pat, body)] =>
                infer_check (app (bind_pat pat) env) body expected
            | (pat, body) :: rest =>
                match infer_check (app (bind_pat pat) env) body expected with
                | TyOk ty_body =>
                    match check_cases rest with
                    | TyOk _ => TyOk ty_body
                    | err => err
                    end
                | err => err
                end
            end
          in
          match match_ctor_arity_err env scrut_ty cases with
          | Some err => TyErr err
          | None =>
              match match_missing_builtin_variant cases with
              | Some v => TyErr ("Non-exhaustive match: missing " ++ v)
              | None =>
                  match match_missing_user_enum_variant env scrut_ty cases with
                  | Some v => TyErr ("Non-exhaustive match: missing " ++ v)
                  | None => check_cases cases
                  end
              end
          end
      | err => err
      end

  | AstDo op args =>
      (* Effect perform: op name/registry checked by the elaborator; here we
         only walk argument subterms. Pending effects are not tracked in CoreChecker. *)
      let fix check_args (as_ : list AST) : TyResult AST :=
        match as_ with
        | [] => meet_expected AnyType expected
        | a :: as' =>
            match infer_check env a None with
            | TyOk _ => check_args as'
            | TyErr e => TyErr e
            end
        end
      in
      match op with
      | AstRef _ => check_args args
      | AstSpan _ (AstRef _) => check_args args
      | _ =>
          match infer_check env op None with
          | TyOk _ => check_args args
          | TyErr e => TyErr e
          end
      end
  | AstHandle e _ hs =>
      (* Lexical handler: body runs under the capability; clauses bind resume
         at [opRet → answer]. Deep stack truncation is runtime-only here. *)
      match hs with
      | [] => TyErr "handle requires at least one handler clause"
      | _ =>
          match infer_check env e expected with
          | TyOk ty =>
              let resume_ty := AstPi "v" AnyType ty [] in
              let fix check_hs (xs : list (string * AST)) : TyResult AST :=
                match xs with
                | [] => TyOk ty
                | (_, h) :: xs' =>
                    match infer_check (("resume", resume_ty) :: env) h None with
                    | TyOk _ => check_hs xs'
                    | TyErr err => TyErr err
                    end
                end
              in check_hs hs
          | TyErr err => TyErr err
          end
      end
  | AstBox e _ =>
      (* Capture evidence for claimed caps at the box site (runtime evidence).
         Caps list is trusted from elaboration; we still check the body. *)
      match infer_check env e None with
      | TyOk ty => meet_expected ty expected
      | TyErr err => TyErr err
      end
  | AstUnbox e =>
      (* Install captured evidence then run; body typing only here. *)
      match infer_check env e None with
      | TyOk ty => meet_expected ty expected
      | TyErr err => TyErr err
      end

  | AstEnum name _ variants =>
      match check_enum_positivity name variants with
      | Some err => TyErr err
      | None => meet_expected UnitType expected
      end
  | AstRecord _ _ _ => meet_expected UnitType expected
  | AstExtension _ _ _ meths =>
      let fix check_meths (ms : list AST) : TyResult AST :=
        match ms with
        | [] => meet_expected UnitType expected
        | m :: ms' =>
            match infer_check env m None with
            | TyOk _ => check_meths ms'
            | TyErr err => TyErr err
            end
        end
      in check_meths meths
  | AstModule mname _ _ body =>
      match check_scope_termination (Some mname) body with
      | Some err => TyErr err
      | None =>
      let fix check_body (e : TypeEnv) (ls : list AST) : TyResult AST :=
        match ls with
        | [] => meet_expected UnitType expected
        | m :: ms' =>
            match infer_check e m None with
            | TyOk _ =>
                let e' :=
                  match m with
                  | AstTypeDecl n opt => (n, AstTypeDecl n opt) :: e
                  | AstDef n tps params ret_ty _ effs =>
                      (n, AstFunTy tps params ret_ty effs) :: e
                  | AstSpan _ (AstTypeDecl n opt) =>
                      (n, AstTypeDecl n opt) :: e
                  | AstSpan _ (AstDef n tps params ret_ty _ effs) =>
                      (n, AstFunTy tps params ret_ty effs) :: e
                  | _ => e
                  end
                in check_body e' ms'
            | TyErr err => TyErr err
            end
        end
      in check_body env body
      end
  | AstSignature _ decls =>
      let fix check_decls (e : TypeEnv) (ls : list AST) : TyResult AST :=
        match ls with
        | [] => meet_expected UnitType expected
        | m :: ms' =>
            match infer_check e m None with
            | TyOk _ =>
                let e' :=
                  match m with
                  | AstTypeDecl n opt => (n, AstTypeDecl n opt) :: e
                  | AstSpan _ (AstTypeDecl n opt) =>
                      (n, AstTypeDecl n opt) :: e
                  | _ => e
                  end
                in check_decls e' ms'
            | TyErr err => TyErr err
            end
        end
      in check_decls env decls
  | AstFunctorApp f args =>
      match infer_check env f None with
      | TyOk _ =>
          let fix check_args (ls : list AST) : TyResult AST :=
            match ls with
            | [] => meet_expected UnitType expected
            | a :: as_ =>
                match infer_check env a None with
                | TyOk _ => check_args as_
                | TyErr err => TyErr err
                end
            end
          in check_args args
      | TyErr err => TyErr err
      end
  | AstModTy _ => meet_expected TypeUniverse expected
  | AstSigVal _ _ params ret _ =>
      let fix check_params (ps : list (string * AST)) (e : TypeEnv) : TyResult TypeEnv :=
        match ps with
        | [] => TyOk e
        | (_, ty) :: rest =>
            match infer_check e ty None with
            | TyOk _ => check_params rest e
            | TyErr err => TyErr err
            end
        end
      in
      match check_params params env with
      | TyOk e' =>
          match infer_check e' ret None with
          | TyOk _ => meet_expected UnitType expected
          | TyErr err => TyErr err
          end
      | TyErr err => TyErr err
      end
  | AstTypeDecl _ (Some ty) =>
      match infer_check env ty None with
      | TyOk _ => meet_expected TypeUniverse expected
      | TyErr err => TyErr err
      end
  | AstTypeDecl _ None => meet_expected TypeUniverse expected
  | AstSigWith s eqs =>
      match infer_check env s None with
      | TyOk _ =>
          let fix check_eqs (es : list (string * AST)) : TyResult AST :=
            match es with
            | [] => meet_expected TypeUniverse expected
            | (_, ty) :: rest =>
                match infer_check env ty None with
                | TyOk _ => check_eqs rest
                | TyErr err => TyErr err
                end
            end
          in check_eqs eqs
      | TyErr err => TyErr err
      end
  | AstPack m s =>
      match infer_check env m None with
      | TyOk _ =>
          match infer_check env s None with
          | TyOk sty => meet_expected sty expected
          | TyErr err => TyErr err
          end
      | TyErr err => TyErr err
      end
  | AstUnpack x s e b =>
      match infer_check env s None with
      | TyOk sty =>
          (* Packed values must be [AstModTy] (or check against signature view). *)
          let pack_ok :=
            match infer_check env e (Some sty) with
            | TyOk _ => true
            | TyErr _ =>
                match infer_check env e None with
                | TyOk (AstModTy _) => true
                | TyOk _ =>
                    (* Elaborator may leave pack as a sealed ModTy under a
                       signature ascription; accept Signature/ModTy views. *)
                    match strip_span sty with
                    | AstSignature _ _ | AstModTy _ => true
                    | _ => false
                    end
                | TyErr _ => false
                end
            end
          in
          if negb pack_ok then TyErr "unpack value does not match signature"
          else
            let mod_ty :=
              match strip_span sty with
              | AstSignature _ decls =>
                  let fix sig_one (a : AST) : list (string * AST) :=
                    match a with
                    | AstSigVal n tps params ret_ty effs =>
                        [(n, AstFunTy tps params ret_ty effs)]
                    | AstTypeDecl n opt => [(n, AstTypeDecl n opt)]
                    | AstSpan _ inner => sig_one inner
                    | _ => []
                    end
                  in
                  let fix sig_exports (ds : list AST) : list (string * AST) :=
                    match ds with
                    | [] => []
                    | a :: rest => app (sig_one a) (sig_exports rest)
                    end
                  in AstModTy (sig_exports decls)
              | AstModTy _ as m => m
              | _ => AstModTy []
              end
            in
            infer_check ((x, mod_ty) :: env) b expected
      | TyErr err => TyErr err
      end
  | AstFileImport _ _ => meet_expected UnitType expected
  | AstImport _ _ _ syms =>
      (* Extern/import symbols are elaborated into the env; surface as Unit. *)
      let _ := syms in meet_expected UnitType expected
  | AstFieldAccess expr field =>
      match infer_check env expr None with
      | TyOk (AstModTy exports) =>
          let fix lookup (xs : list (string * AST)) : option AST :=
            match xs with
            | [] => None
            | (n, ty) :: rest =>
                if String.eqb n field then Some ty else lookup rest
            end
          in
          match lookup exports with
          | Some ty => meet_expected ty expected
          | None => TyErr ("module has no export: " ++ field)
          end
      | TyOk _ =>
          (* FFI / extension residual: elaborator should have resolved modules. *)
          meet_expected AnyType expected
      | err => err
      end
  end.

Definition infer (env : TypeEnv) (expr : AST) : TyResult AST :=
  infer_check env expr None.

Definition check (env : TypeEnv) (expr : AST) (expected : AST) : TyResult unit :=
  match infer_check env expr (Some expected) with
  | TyOk _ => TyOk tt
  | TyErr e => TyErr e
  end.

(* 
  --- Tests ---
*)
Require Import String.
Definition test_env : TypeEnv := 
  [ ("Bool"%string, AstUniverse SortType0);
    ("true"%string, AstRef "Bool"%string) ].

Definition test_func : AST := 
  AstLam "b"%string (AstRef "Bool"%string) (AstIf (AstRef "b"%string) (AstRef "Int"%string) (AstRef "String"%string)).

Definition test_app_true : AST := 
  AstApp test_func [AstRef "true"%string].

Definition test_whnf_app : AST := whnf test_app_true.

Eval compute in test_whnf_app.

(* Binder / capture notes for string subst (freshen binders; LN still the long-term plan). *)
Example subst_stops_at_shadowing :
  subst_ast "x" (AstIntLit 1)
    (AstLam "x" (AstRef "Int") (AstRef "x"))
  = AstLam "x" (AstRef "Int") (AstRef "x").
Proof. reflexivity. Qed.

Example subst_under_distinct_binder :
  subst_ast "x" (AstIntLit 1)
    (AstLam "y" (AstRef "Int") (AstRef "x"))
  = AstLam "y" (AstRef "Int") (AstIntLit 1).
Proof. reflexivity. Qed.

(* Classic capture case: freshen binder `y` so free `y` in the substitutend stays free. *)
Example subst_avoids_capture :
  subst_ast "x" (AstRef "y")
    (AstLam "y" (AstRef "Int") (AstRef "x"))
  = AstLam "y'" (AstRef "Int") (AstRef "y").
Proof. reflexivity. Qed.

