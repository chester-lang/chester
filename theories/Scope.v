From Stdlib Require Import Strings.String.
From Stdlib Require Import List.
From Stdlib Require Import Bool.
From Stdlib Require Import Arith.PeanoNat.
Import ListNotations.

(* ========================================================================== *)
(* Binding as Sets of Scopes (Matthew Flatt, POPL 2016)                       *)
(*                                                                            *)
(* Every identifier occurrence carries a finite set of scope stamps           *)
(* (`ScopeSet := list ScopeId`).                                              *)
(*                                                                            *)
(* Resolution rule:                                                           *)
(*   A binding `(name, b_scopes)` matches a reference `(name, r_scopes)`      *)
(*   iff `b_scopes ⊆ r_scopes` (`scope_subset b_scopes r_scopes = true`).     *)
(*   Among matching bindings, resolution selects the most specific            *)
(*   (largest `scope_card b_scopes`, with innermost binding breaking ties).   *)
(*                                                                            *)
(* Macro hygiene:                                                             *)
(*   Each macro expansion stamps macro-introduced syntax with a fresh         *)
(*   introduction scope `sc` (`scope_add sc` / `scope_flip sc`), while        *)
(*   leaving user arguments unstamped. Because `{sc} ⊈ {}`, macro-introduced  *)
(*   binders cannot capture user references, and vice versa.                  *)
(*                                                                            *)
(* All functions are structurally recursive (no fuel).                        *)
(* ========================================================================== *)

Definition ScopeId := nat.
Definition ScopeSet := list ScopeId.

Fixpoint scope_mem (sc : ScopeId) (s : ScopeSet) {struct s} : bool :=
  match s with
  | [] => false
  | x :: xs => if Nat.eqb sc x then true else scope_mem sc xs
  end.

Definition scope_add (sc : ScopeId) (s : ScopeSet) : ScopeSet :=
  if scope_mem sc s then s else sc :: s.

Fixpoint scope_remove (sc : ScopeId) (s : ScopeSet) {struct s} : ScopeSet :=
  match s with
  | [] => []
  | x :: xs => if Nat.eqb sc x then scope_remove sc xs else x :: scope_remove sc xs
  end.

(* Flatt's scope flip (symmetric difference with {sc}):
   used for macro introduction scopes so nested macro expansions cancel cleanly. *)
Definition scope_flip (sc : ScopeId) (s : ScopeSet) : ScopeSet :=
  if scope_mem sc s then scope_remove sc s else sc :: s.

(* Set inclusion: s1 ⊆ s2 *)
Fixpoint scope_subset (s1 s2 : ScopeSet) {struct s1} : bool :=
  match s1 with
  | [] => true
  | x :: xs => andb (scope_mem x s2) (scope_subset xs s2)
  end.

Definition scope_eqb (s1 s2 : ScopeSet) : bool :=
  andb (scope_subset s1 s2) (scope_subset s2 s1).

(* Deduplicated cardinality of a scope set (for maximal-subset specificity). *)
Fixpoint scope_card (s : ScopeSet) {struct s} : nat :=
  match s with
  | [] => 0
  | x :: xs => if scope_mem x xs then scope_card xs else S (scope_card xs)
  end.

(* Flatt's sets-of-scopes resolution over an environment `list ((string * ScopeSet) * A)`:
   finds the most specific binding `(name, b_scopes)` with `b_scopes ⊆ r_scopes`
   (maximizing `scope_card b_scopes`; innermost binding wins ties). *)
Definition resolve_scope_set {A : Type} (env : list ((string * ScopeSet) * A))
    (name : string) (r_scopes : ScopeSet) : option (A * ScopeSet) :=
  let fix go (ls : list ((string * ScopeSet) * A))
      (best : option (A * ScopeSet * nat)) {struct ls} : option (A * ScopeSet) :=
    match ls with
    | [] =>
        match best with
        | Some (v, bs, _) => Some (v, bs)
        | None => None
        end
    | ((bname, b_scopes), v) :: rest =>
        if andb (String.eqb bname name) (scope_subset b_scopes r_scopes) then
          let card := scope_card b_scopes in
          let best' :=
            match best with
            | None => Some (v, b_scopes, card)
            | Some (_, _, best_card) =>
                (* Strictly greater specificity replaces earlier match;
                   innermost (earlier in env) wins ties. *)
                if Nat.ltb best_card card then Some (v, b_scopes, card)
                else best
            end
          in go rest best'
        else go rest best
    end
  in go env None.

(* ========================================================================== *)
(* Proved Scope-Set & Hygiene Laws (axiom-free, zero Admitted)                *)
(* ========================================================================== *)

Lemma scope_mem_add_eq : forall sc s, scope_mem sc (scope_add sc s) = true.
Proof.
  intros sc s. unfold scope_add.
  destruct (scope_mem sc s) eqn:H; [exact H|].
  simpl. rewrite Nat.eqb_refl. reflexivity.
Qed.

Lemma scope_mem_add_other : forall sc x s,
  scope_mem x s = true -> scope_mem x (scope_add sc s) = true.
Proof.
  intros sc x s Hx. unfold scope_add.
  destruct (scope_mem sc s); [exact Hx|].
  simpl. destruct (Nat.eqb x sc); [reflexivity | exact Hx].
Qed.

Lemma scope_subset_nil : forall s, scope_subset [] s = true.
Proof. reflexivity. Qed.

Lemma scope_subset_cons_r : forall sc s1 s2,
  scope_subset s1 s2 = true -> scope_subset s1 (sc :: s2) = true.
Proof.
  intros sc s1 s2. induction s1 as [|x xs IH]; simpl; intro H; [reflexivity|].
  apply andb_true_iff in H as [Hx Hxs].
  apply andb_true_iff; split.
  - destruct (Nat.eqb x sc); [reflexivity | exact Hx].
  - exact (IH Hxs).
Qed.

Lemma scope_subset_refl : forall s, scope_subset s s = true.
Proof.
  induction s as [|x xs IH]; simpl; [reflexivity|].
  rewrite Nat.eqb_refl. simpl.
  apply scope_subset_cons_r. exact IH.
Qed.

Lemma scope_subset_mem : forall x s1 s2,
  scope_mem x s1 = true -> scope_subset s1 s2 = true -> scope_mem x s2 = true.
Proof.
  intros x s1 s2. induction s1 as [|y ys IH]; simpl; intro Hm; [discriminate|].
  intro Hsub. apply andb_true_iff in Hsub as [Hy Hys].
  destruct (Nat.eqb x y) eqn:E.
  - apply Nat.eqb_eq in E. subst. exact Hy.
  - exact (IH Hm Hys).
Qed.

Lemma scope_subset_trans : forall s1 s2 s3,
  scope_subset s1 s2 = true -> scope_subset s2 s3 = true -> scope_subset s1 s3 = true.
Proof.
  intros s1 s2 s3. induction s1 as [|x xs IH]; simpl; intros H12 H23; [reflexivity|].
  apply andb_true_iff in H12 as [Hx Hxs].
  apply andb_true_iff; split.
  - exact (scope_subset_mem x s2 s3 Hx H23).
  - exact (IH Hxs H23).
Qed.

Lemma scope_add_subset : forall sc s, scope_subset s (scope_add sc s) = true.
Proof.
  intros sc s. unfold scope_add.
  destruct (scope_mem sc s).
  - apply scope_subset_refl.
  - apply scope_subset_cons_r. apply scope_subset_refl.
Qed.

Lemma scope_mem_remove_eq : forall sc s, scope_mem sc (scope_remove sc s) = false.
Proof.
  intros sc s. induction s as [|x xs IH]; simpl; [reflexivity|].
  destruct (Nat.eqb sc x) eqn:E; [exact IH|].
  simpl. rewrite E. exact IH.
Qed.

Lemma scope_mem_remove_other : forall sc x s,
  Nat.eqb sc x = false -> scope_mem x (scope_remove sc s) = scope_mem x s.
Proof.
  intros sc x s Hneq. induction s as [|y ys IH]; simpl; [reflexivity|].
  destruct (Nat.eqb sc y) eqn:Ey.
  - apply Nat.eqb_eq in Ey. subst.
    rewrite Nat.eqb_sym in Hneq. rewrite Hneq. exact IH.
  - simpl. destruct (Nat.eqb x y); [reflexivity | exact IH].
Qed.

(* Hygiene Law 1: A macro-introduced binder with introduction scope `sc`
   cannot capture a user-site reference with empty scope set `{}`. *)
Lemma hygiene_macro_intro_isolated : forall sc,
  scope_subset [sc] [] = false.
Proof. reflexivity. Qed.

(* Hygiene Law 2: A top-level/definition-site binding `{}` remains visible
   inside a macro template stamped with `{sc}`. *)
Lemma hygiene_outer_visible_in_macro : forall sc,
  scope_subset [] [sc] = true.
Proof. reflexivity. Qed.

(* Hygiene Law 3: Two distinct macro expansions `sc1 <> sc2` cannot capture
   each other's introduced bindings. *)
Lemma hygiene_distinct_expansions_isolated : forall sc1 sc2,
  Nat.eqb sc1 sc2 = false -> scope_subset [sc1] [sc2] = false.
Proof.
  intros sc1 sc2 Hneq. simpl. rewrite Hneq. reflexivity.
Qed.

(* Resolution soundness: a macro-introduced binding `(x, [sc])` is NOT resolved
   by a user reference `(x, [])`; instead resolution finds the outer `(x, [])`. *)
Lemma resolve_scope_set_hygienic : forall (A : Type) (x : string) (sc : ScopeId) (v_macro v_user : A),
  resolve_scope_set [((x, [sc]), v_macro); ((x, []), v_user)] x [] = Some (v_user, []).
Proof.
  intros A x sc v_macro v_user.
  unfold resolve_scope_set. simpl.
  rewrite String.eqb_refl. simpl. reflexivity.
Qed.

(* Specificity: when both `(x, [])` and `(x, [sc])` are in scope for a reference
   carrying `[sc]`, the more specific `(x, [sc])` wins regardless of order. *)
Lemma resolve_scope_set_most_specific : forall (A : Type) (x : string) (sc : ScopeId) (v_outer v_inner : A),
  resolve_scope_set [((x, []), v_outer); ((x, [sc]), v_inner)] x [sc] = Some (v_inner, [sc]).
Proof.
  intros A x sc v_outer v_inner.
  unfold resolve_scope_set. simpl.
  rewrite String.eqb_refl, Nat.eqb_refl. simpl. reflexivity.
Qed.
