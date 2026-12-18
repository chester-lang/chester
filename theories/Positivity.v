From Stdlib Require Import Strings.String.
From Stdlib Require Import List.
From Stdlib Require Import Bool.
Import ListNotations.

Require Import Chester.AST.

(* ========================================================================== *)
(* Strict Positivity Checker for Inductive `enum` Types                       *)
(*                                                                            *)
(* In dependent type theories (Agda, Rocq, Idris 2), allowing an inductive    *)
(* type `T` to occur to the left of an arrow in one of its own constructors   *)
(* (e.g. `enum Bad { case MkBad(f: (x: Bad) -> Integer) }`) is inconsistent   *)
(* and permits non-termination without `div`.                                 *)
(*                                                                            *)
(* All functions are structurally recursive (no fuel).                        *)
(* ========================================================================== *)

Fixpoint occurs_in_ty (name : string) (ty : AST) {struct ty} : bool :=
  let fix occurs_list (ls : list AST) : bool :=
    match ls with
    | [] => false
    | x :: xs => orb (occurs_in_ty name x) (occurs_list xs)
    end
  in
  let fix occurs_pairs (ps : list (string * AST)) : bool :=
    match ps with
    | [] => false
    | (_, v) :: xs => orb (occurs_in_ty name v) (occurs_pairs xs)
    end
  in
  match ty with
  | AstSpan _ inner => occurs_in_ty name inner
  | AstRef n => String.eqb name n
  | AstTuple xs => occurs_list xs
  | AstApp f args => orb (occurs_in_ty name f) (occurs_list args)
  | AstImplicitApp f args => orb (occurs_in_ty name f) (occurs_list args)
  | AstPi _ argTy retTy _ => orb (occurs_in_ty name argTy) (occurs_in_ty name retTy)
  | AstFunTy _ params retTy _ => orb (occurs_pairs params) (occurs_in_ty name retTy)
  | AstLam _ argTy body => orb (occurs_in_ty name argTy) (occurs_in_ty name body)
  | AstFieldAccess e _ => occurs_in_ty name e
  | AstBox e _ | AstUnbox e => occurs_in_ty name e
  | AstTypeDecl _ (Some t) => occurs_in_ty name t
  | _ => false
  end.

(* Strict positivity: [name] may only appear in strictly positive positions
   (never anywhere in the domain of an `AstPi` or `AstFunTy`). *)
Fixpoint strictly_positive_in (name : string) (ty : AST) {struct ty} : bool :=
  let fix sp_list (ls : list AST) : bool :=
    match ls with
    | [] => true
    | x :: xs => andb (strictly_positive_in name x) (sp_list xs)
    end
  in
  let fix no_occ_params (ps : list (string * AST)) : bool :=
    match ps with
    | [] => true
    | (_, pty) :: xs => andb (negb (occurs_in_ty name pty)) (no_occ_params xs)
    end
  in
  match ty with
  | AstSpan _ inner => strictly_positive_in name inner
  | AstPi _ argTy retTy _ =>
      andb (negb (occurs_in_ty name argTy)) (strictly_positive_in name retTy)
  | AstFunTy _ params retTy _ =>
      andb (no_occ_params params) (strictly_positive_in name retTy)
  | AstApp f args =>
      andb (strictly_positive_in name f) (sp_list args)
  | AstImplicitApp f args =>
      andb (strictly_positive_in name f) (sp_list args)
  | AstTuple xs => sp_list xs
  | AstBox e _ | AstUnbox e => strictly_positive_in name e
  | AstTypeDecl _ (Some t) => strictly_positive_in name t
  | _ => true
  end.

Definition check_enum_positivity (ename : string)
    (variants : list (string * list AST * AST)) : option string :=
  let fix check_fields (cname : string) (fs : list AST) : option string :=
    match fs with
    | [] => None
    | fty :: rest =>
        if strictly_positive_in ename fty then check_fields cname rest
        else Some ("Non-strictly-positive occurrence of '" ++ ename ++ "' in constructor '" ++ cname ++ "'")%string
    end
  in
  let fix go (vs : list (string * list AST * AST)) : option string :=
    match vs with
    | [] => None
    | (cname, fields, _) :: rest =>
        match check_fields cname fields with
        | Some err => Some err
        | None => go rest
        end
    end
  in go variants.

(* ========================================================================== *)
(* Proved Positivity Properties (axiom-free, zero Admitted)                   *)
(* ========================================================================== *)

Lemma strictly_positive_accepts_self : forall name,
  strictly_positive_in name (AstRef name) = true.
Proof. reflexivity. Qed.

Lemma strictly_positive_accepts_list_self : forall name,
  strictly_positive_in name (AstApp (AstRef "List") [AstRef name]) = true.
Proof. reflexivity. Qed.

Lemma strictly_positive_rejects_neg_pi : forall name x ret effs,
  strictly_positive_in name (AstPi x (AstRef name) ret effs) = false.
Proof.
  intros name x ret effs. simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma strictly_positive_rejects_neg_funty : forall name tps x ret effs,
  strictly_positive_in name (AstFunTy tps [(x, AstRef name)] ret effs) = false.
Proof.
  intros name tps x ret effs. simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma strictly_positive_rejects_nested_neg_pi : forall name x y a ret effs1 effs2,
  strictly_positive_in name (AstPi x (AstPi y (AstRef name) a effs1) ret effs2) = false.
Proof.
  intros name x y a ret effs1 effs2. simpl. rewrite String.eqb_refl. reflexivity.
Qed.

Lemma occurs_false_implies_strictly_positive : forall name ty,
  occurs_in_ty name ty = false -> strictly_positive_in name ty = true.
Proof.
  intro name.
  fix IH 1.
  intro ty.
  destruct ty; simpl; intro H; try reflexivity.
  - (* AstTuple *)
    induction l as [|x xs IHl]; simpl in *; [reflexivity|].
    apply orb_false_iff in H as [Hx Hxs].
    rewrite IH by exact Hx. exact (IHl Hxs).
  - (* AstApp *)
    apply orb_false_iff in H as [Hf Hargs].
    rewrite IH by exact Hf.
    induction l as [|x xs IHl]; simpl in *; [reflexivity|].
    apply orb_false_iff in Hargs as [Hx Hxs].
    rewrite IH by exact Hx. exact (IHl Hxs).
  - (* AstImplicitApp *)
    apply orb_false_iff in H as [Hf Hargs].
    rewrite IH by exact Hf.
    induction l as [|x xs IHl]; simpl in *; [reflexivity|].
    apply orb_false_iff in Hargs as [Hx Hxs].
    rewrite IH by exact Hx. exact (IHl Hxs).
  - (* AstPi *)
    apply orb_false_iff in H as [Ha Hr].
    rewrite Ha, IH by exact Hr. reflexivity.
  - (* AstFunTy *)
    apply orb_false_iff in H as [Hp Hr].
    rewrite IH by exact Hr.
    rewrite andb_true_r.
    induction l0 as [|[pn pty] xs IHl]; simpl in *; [reflexivity|].
    apply orb_false_iff in Hp as [Hpty Hxs].
    rewrite Hpty. exact (IHl Hxs).
  - (* AstBox *)
    apply IH. exact H.
  - (* AstUnbox *)
    apply IH. exact H.
  - (* AstTypeDecl *)
    destruct o as [t|]; [apply IH; exact H | reflexivity].
  - (* AstSpan *)
    apply IH. exact H.
Qed.

Lemma check_enum_positivity_rejects_bad : forall ename cname ret effs,
  check_enum_positivity ename [(cname, [AstPi "x" (AstRef ename) ret effs], AstRef ename)] =
  Some ("Non-strictly-positive occurrence of '" ++ ename ++ "' in constructor '" ++ cname ++ "'")%string.
Proof.
  intros ename cname ret effs. unfold check_enum_positivity. simpl.
  rewrite String.eqb_refl. reflexivity.
Qed.
