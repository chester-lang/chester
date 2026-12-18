From Stdlib Require Import Strings.String.
From Stdlib Require Import List.
From Stdlib Require Import Bool.
From Stdlib Require Import PeanoNat.
Import ListNotations.

Require Import Chester.CST.

(* A unique identifier for meta variables *)
Definition MetaId := nat.

(* 
  Meta variables (holes, schematic variables) can be in one of three states:
  1. Unsolved: No information is known yet.
  2. Constrained (Partial): Some information is known. For example, during effect 
     inference, we might know that a hole MUST contain at least the 'IO' effect, 
     but there might be others discovered later.
  3. Solved: The final, exact information is known.
*)
Inductive MetaState (A : Type) (Partial : Type) :=
  | Unsolved : MetaState A Partial
  | Constrained : Partial -> MetaState A Partial
  | Solved : A -> MetaState A Partial.

Arguments Unsolved {A} {Partial}.
Arguments Constrained {A} {Partial}.
Arguments Solved {A} {Partial}.

(* An effect reference in the Chester language *)
Inductive EffectRef :=
  | BuiltinEffect : string -> EffectRef
  | UserEffect : string -> EffectRef
  (* Koka-lite open row variable μ — stands for an unknown effect tail. *)
  | EffectRowVar : string -> EffectRef.

(*
  EffectSet on AstPi / AstFunTy = capabilities / open effect row (Effekt ∩ Koka).
  Lexical handlers install capabilities; perform uses the nearest matching capability.
  Deep (default) and multishot both use answer-stream re-entry in the TS/Go runtime
  (`fork` always re-enters; shallow reinstalls an **empty** answer-only handler map so
  subsequent performs search outer frames); one-shot errors on a second resume. Deep
  truncates the matched frame (and above) before a clause so clause effects escape
  outward (Plotkin/Pretnar operational). Limitation: replay is only the answer-stream
  prefix of the body, not delimited-continuation capture (Hillerström et al.).
  EffectRowVar (μ) is a Koka-lite open *tail* marker on inferred rows: it does **not**
  make `effect_row_has` accept every label (concrete labels must still appear). Unify
  uses `effect_row_subsumes`; call sites push concrete labels into pending.
  box records capture labels on AstBox; if those caps are active at the box site
  the type is sealed (pure) and unbox need not re-require them (evidence escape).
  Otherwise unbox re-requires the caps. Missing claimed caps panic/throw at box.
  Go emit + go_preamble mirror the TS runtime.
*)
Definition EffectSet := list EffectRef.

(* Concrete labels only (ignore open-row vars). *)
Fixpoint effect_labels (es : EffectSet) : list EffectRef :=
  match es with
  | [] => []
  | EffectRowVar _ :: xs => effect_labels xs
  | x :: xs => x :: effect_labels xs
  end.

Definition effect_row_is_open (es : EffectSet) : bool :=
  let fix go (xs : EffectSet) : bool :=
    match xs with
    | [] => false
    | EffectRowVar _ :: _ => true
    | _ :: rest => go rest
    end
  in go es.

(* Does [provided] cover concrete label [n]? Open-row vars are skipped (not
   “accepts every label”); ⟨State | μ⟩ has State, bare ⟨μ⟩ does not. *)
Fixpoint effect_row_has (n : EffectRef) (ps : EffectSet) : bool :=
  match ps with
  | [] => false
  | EffectRowVar _ :: ps' => effect_row_has n ps'
  | p :: ps' =>
      match n, p with
      | UserEffect a, UserEffect b => if string_dec a b then true else effect_row_has n ps'
      | BuiltinEffect a, BuiltinEffect b => if string_dec a b then true else effect_row_has n ps'
      | _, _ => effect_row_has n ps'
      end
  end.

(* Row subsumption: every concrete label in `needed` appears in `provided`.
   Open variables in `needed` are ignored. *)
Fixpoint effect_row_subsumes (needed provided : EffectSet) : bool :=
  match needed with
  | [] => true
  | EffectRowVar _ :: rest => effect_row_subsumes rest provided
  | n :: rest =>
      if effect_row_has n provided then effect_row_subsumes rest provided else false
  end.

Inductive PatternAST : Type :=
  | PatWildcard : PatternAST
  | PatVar : string -> PatternAST
  | PatConstructor : string -> list string -> PatternAST.

(* ========================================================================== *)
(* Agda-inspired Ordinal-Indexed Sort System (Pure Type System)               *)
(*                                                                            *)
(* Ordinals:                                                                  *)
(*   OrdFin n     : finite ordinal n (0, 1, 2, ...)                           *)
(*   OrdOmega i   : transfinite ordinal ω + i (ω₀ = ω, ω₁ = ω + 1, ...)       *)
(*   OrdVar x     : universe-polymorphic ordinal variable ℓ : Ordinal         *)
(*   OrdSucc l    : successor ordinal lsuc(l)                                 *)
(*   OrdMax l1 l2 : supremum ordinal l1 ⊔ l2                                  *)
(*                                                                            *)
(* Sorts:                                                                     *)
(*   SortUniv SortType l : Type(l) / Agda Set l                               *)
(*   SortUniv SortProp l : Prop(l) / Agda Prop l                              *)
(*   SortUniv SortSSet l : SSet(l) / Agda SSet l                              *)
(*   SortOrdinalUniv     : Agda LevelUniv (sort of Ordinal)                   *)
(*   SortSizeUniv        : Agda SizeUniv                                      *)
(* ========================================================================== *)

Inductive OrdinalLevel : Type :=
  | OrdFin : nat -> OrdinalLevel
  | OrdOmega : nat -> OrdinalLevel
  | OrdVar : string -> OrdinalLevel
  | OrdSucc : OrdinalLevel -> OrdinalLevel
  | OrdMax : OrdinalLevel -> OrdinalLevel -> OrdinalLevel.

Inductive SortKind : Type :=
  | SortType : SortKind
  | SortProp : SortKind
  | SortSSet : SortKind.

Inductive Sort : Type :=
  | SortUniv : SortKind -> OrdinalLevel -> Sort
  | SortOrdinalUniv : Sort
  | SortSizeUniv : Sort.

Definition SortType0 : Sort := SortUniv SortType (OrdFin 0).

Definition sort_kind_eqb (k1 k2 : SortKind) : bool :=
  match k1, k2 with
  | SortType, SortType | SortProp, SortProp | SortSSet, SortSSet => true
  | _, _ => false
  end.

Fixpoint ord_eqb (l1 l2 : OrdinalLevel) {struct l1} : bool :=
  match l1, l2 with
  | OrdFin a, OrdFin b => Nat.eqb a b
  | OrdOmega a, OrdOmega b => Nat.eqb a b
  | OrdVar a, OrdVar b => String.eqb a b
  | OrdSucc a, OrdSucc b => ord_eqb a b
  | OrdMax a1 a2, OrdMax b1 b2 => andb (ord_eqb a1 b1) (ord_eqb a2 b2)
  | _, _ => false
  end.

Definition sort_eqb (s1 s2 : Sort) : bool :=
  match s1, s2 with
  | SortUniv k1 l1, SortUniv k2 l2 => andb (sort_kind_eqb k1 k2) (ord_eqb l1 l2)
  | SortOrdinalUniv, SortOrdinalUniv => true
  | SortSizeUniv, SortSizeUniv => true
  | _, _ => false
  end.

Fixpoint ord_free_in (x : string) (l : OrdinalLevel) {struct l} : bool :=
  match l with
  | OrdFin _ | OrdOmega _ => false
  | OrdVar y => String.eqb x y
  | OrdSucc l' => ord_free_in x l'
  | OrdMax l1 l2 => orb (ord_free_in x l1) (ord_free_in x l2)
  end.

Definition sort_free_in (x : string) (s : Sort) : bool :=
  match s with
  | SortUniv _ l => ord_free_in x l
  | SortOrdinalUniv | SortSizeUniv => false
  end.

Definition ord_succ (l : OrdinalLevel) : OrdinalLevel :=
  match l with
  | OrdFin n => OrdFin (S n)
  | OrdOmega i => OrdOmega (S i)
  | other => OrdSucc other
  end.

Definition ord_max (l1 l2 : OrdinalLevel) : OrdinalLevel :=
  match l1, l2 with
  | OrdFin n1, OrdFin n2 => OrdFin (Nat.max n1 n2)
  | OrdOmega i1, OrdOmega i2 => OrdOmega (Nat.max i1 i2)
  | OrdOmega i, _ => OrdOmega i
  | _, OrdOmega i => OrdOmega i
  | OrdFin 0, l => l
  | l, OrdFin 0 => l
  | _, _ => if ord_eqb l1 l2 then l1 else OrdMax l1 l2
  end.

Fixpoint ord_subst (x : string) (v : OrdinalLevel) (l : OrdinalLevel) {struct l}
  : OrdinalLevel :=
  match l with
  | OrdFin n => OrdFin n
  | OrdOmega i => OrdOmega i
  | OrdVar y => if String.eqb x y then v else OrdVar y
  | OrdSucc l' => ord_succ (ord_subst x v l')
  | OrdMax l1 l2 => ord_max (ord_subst x v l1) (ord_subst x v l2)
  end.

Definition sort_subst (x : string) (v : OrdinalLevel) (s : Sort) : Sort :=
  match s with
  | SortUniv k l => SortUniv k (ord_subst x v l)
  | SortOrdinalUniv => SortOrdinalUniv
  | SortSizeUniv => SortSizeUniv
  end.

(* Agda's U ↝ U': SSet if either is SSet, otherwise U'. *)
Definition sort_kind_combine (u1 u2 : SortKind) : SortKind :=
  match u1, u2 with
  | SortSSet, _ | _, SortSSet => SortSSet
  | _, u => u
  end.

(* Agda's PTS axiom: s : univSort s *)
Definition univSort (s : Sort) : Sort :=
  match s with
  | SortUniv SortProp l => SortUniv SortType (ord_succ l)
  | SortUniv SortType l => SortUniv SortType (ord_succ l)
  | SortUniv SortSSet l => SortUniv SortSSet (ord_succ l)
  | SortOrdinalUniv => SortUniv SortType (OrdFin 1)
  | SortSizeUniv => SortUniv SortType (OrdOmega 0)
  end.

(* Agda's PTS non-dependent function sort rule: (s1, s2, funSort s1 s2) *)
Definition funSort (s1 s2 : Sort) : Sort :=
  match s1, s2 with
  | SortUniv u1 l1, SortUniv u2 l2 =>
      SortUniv (sort_kind_combine u1 u2) (ord_max l1 l2)
  | SortOrdinalUniv, SortUniv u (OrdOmega i) => SortUniv u (OrdOmega i)
  | SortOrdinalUniv, SortUniv u _ => SortUniv u (OrdOmega 0)
  | SortOrdinalUniv, SortOrdinalUniv => SortOrdinalUniv
  | SortSizeUniv, SortSizeUniv => SortSizeUniv
  | SortUniv _ (OrdOmega i), _ => SortUniv SortType (OrdOmega i)
  | _, SortSizeUniv => SortSizeUniv
  | SortSizeUniv, SortUniv u l => SortUniv u l
  | _, _ => SortUniv SortType (OrdOmega 0)
  end.

(* Agda's dependent Π-type sort rule: piSort x s1 s2 *)
Definition piSort (x : string) (s1 s2 : Sort) : Sort :=
  if negb (sort_free_in x s2) then funSort s1 s2
  else
    match s1 with
    | SortUniv _ (OrdOmega i) => SortUniv SortType (OrdOmega i)
    | _ => SortUniv SortType (OrdOmega 0)
    end.

Lemma univSort_fin : forall n,
  univSort (SortUniv SortType (OrdFin n)) = SortUniv SortType (OrdFin (S n)).
Proof. reflexivity. Qed.

Lemma univSort_omega : forall i,
  univSort (SortUniv SortType (OrdOmega i)) = SortUniv SortType (OrdOmega (S i)).
Proof. reflexivity. Qed.

Lemma funSort_omega_absorbs : forall i n,
  funSort (SortUniv SortType (OrdOmega i)) (SortUniv SortType (OrdFin n)) =
  SortUniv SortType (OrdOmega i).
Proof. reflexivity. Qed.

Lemma piSort_level_poly :
  piSort "l"%string SortOrdinalUniv (SortUniv SortType (OrdVar "l"%string)) =
  SortUniv SortType (OrdOmega 0).
Proof. reflexivity. Qed.

Lemma ord_eqb_refl : forall l, ord_eqb l l = true.
Proof.
  induction l; simpl.
  - apply Nat.eqb_refl.
  - apply Nat.eqb_refl.
  - apply String.eqb_refl.
  - exact IHl.
  - rewrite IHl1, IHl2. reflexivity.
Qed.

Lemma sort_eqb_refl : forall s, sort_eqb s s = true.
Proof.
  destruct s as [[| |] l | |]; simpl; try reflexivity.
  all: apply ord_eqb_refl.
Qed.

Lemma ord_max_0_l : forall l, ord_max (OrdFin 0) l = l.
Proof. destruct l; simpl; reflexivity. Qed.

Lemma ord_max_0_r : forall l, ord_max l (OrdFin 0) = l.
Proof. destruct l as [n | | | |]; [destruct n; reflexivity | ..]; simpl; reflexivity. Qed.

Lemma ord_max_omega_l : forall i l,
  match l with
  | OrdOmega j => ord_max (OrdOmega i) l = OrdOmega (Nat.max i j)
  | _ => ord_max (OrdOmega i) l = OrdOmega i
  end.
Proof. destruct l; simpl; reflexivity. Qed.

Lemma univSort_neq_fin : forall n,
  sort_eqb (SortUniv SortType (OrdFin n)) (univSort (SortUniv SortType (OrdFin n))) = false.
Proof.
  intro n. simpl. induction n as [|n IH]; simpl; [reflexivity | exact IH].
Qed.

Lemma univSort_neq_omega : forall i,
  sort_eqb (SortUniv SortType (OrdOmega i)) (univSort (SortUniv SortType (OrdOmega i))) = false.
Proof.
  intro i. simpl. induction i as [|i IH]; simpl; [reflexivity | exact IH].
Qed.

Lemma piSort_nondep : forall x s1 s2,
  sort_free_in x s2 = false -> piSort x s1 s2 = funSort s1 s2.
Proof.
  intros x s1 s2 Hfree. unfold piSort. rewrite Hfree. reflexivity.
Qed.

(* 
  The Abstract Syntax Tree (AST). 
  Notice how it includes Meta variables that point to the solver's state. 
*)
Inductive AST : Type :=
  | AstRef : string -> AST
  | AstUniverse : Sort -> AST
  | AstTuple : list AST -> AST
  | AstStringLit : string -> AST
  | AstIntLit : nat -> AST
  | AstBoolLit : bool -> AST
  | AstBlock : list AST -> AST -> AST
  | AstApp : AST -> list AST -> AST
  | AstImplicitApp : AST -> list AST -> AST
  | AstLam : string -> AST -> AST -> AST (* argName, argTy, body *)
  | AstPi : string -> AST -> AST -> EffectSet -> AST (* argName, argTy, retTy, effects *)
  | AstDo : AST -> list AST -> AST (* perform an effect operation *)
  | AstHandle : AST -> EffectRef -> list (string * AST) -> AST
  
  (* New nodes for stdlib/bootstrap *)
  | AstLet : string -> AST -> AST (* name, value — immutable *)
  | AstVar : string -> AST -> AST (* name, value — mutable cell *)
  | AstAssign : string -> AST -> AST (* name := value *)
  | AstIf : AST -> AST -> AST -> AST (* cond, then, else *)
  | AstDef : string -> list string -> list (string * AST) -> AST -> AST -> EffectSet -> AST (* name, type_params, params, ret_ty, body, effects *)
  | AstFunTy : list string -> list (string * AST) -> AST -> EffectSet -> AST (* type_params, params, ret_ty, effects — non-curried *)
  | AstEnum : string -> list string -> list (string * list AST * AST) -> AST (* name, type_params, variants *)
  | AstMatch : AST -> list (PatternAST * AST) -> AST (* expr, cases *)
  | AstRecord : string -> list string -> list (string * AST) -> AST (* name, type_params, fields *)
  | AstFieldAccess : AST -> string -> AST (* expr, field_name *)
  | AstExtension : string -> list string -> AST -> list AST -> AST (* name, type_params, target_ty, methods *)
  | AstBox : AST -> EffectSet -> AST (* first-class value capturing required capabilities *)
  | AstUnbox : AST -> AST
  | AstImport : string -> string -> string -> list string -> AST
  (* lang, alias, module_path, named symbols (empty => namespace import) *)
  
  (* Module System (SML-core + extensions) *)
  (* name, functor_params, seal (None | opaque/transparent marker apps), body *)
  | AstModule : string -> list (string * AST) -> option AST -> list AST -> AST
  | AstSignature : string -> list AST -> AST
  | AstFunctorApp : AST -> list AST -> AST
  | AstModTy : list (string * AST) -> AST
  | AstSigVal : string -> list string -> list (string * AST) -> AST -> EffectSet -> AST
  (* name, type_params, params, ret_ty, declared effects *)
  (* Type component: name, Some def (transparent) | None (abstract) *)
  | AstTypeDecl : string -> option AST -> AST
  (* Signature enrichment: S with type t = T ... *)
  | AstSigWith : AST -> list (string * AST) -> AST
  (* First-class modules *)
  | AstPack : AST -> AST -> AST (* structure expr, ascribed signature *)
  | AstUnpack : string -> AST -> AST -> AST -> AST
  (* binder, signature, packed value, body *)
  (* File-as-module import (resolved by host / elaborator to AstModule) *)
  | AstFileImport : string -> string -> AST (* binder, path *)

  | AstMeta : MetaId -> AST
  
  (* Wrapper to preserve source code locations *)
  | AstSpan : Span -> AST -> AST
  
  | AstError : string -> AST.

(* 
  The Solver Environment 
  Maps a MetaId to its current state. For this example, we specialize it 
  to inferring effect sets, where both Partial and Final information are EffectSets.
*)
Record SolverState : Type := mkSolverState {
  type_metas : MetaId -> MetaState AST AST;
  effect_metas : MetaId -> MetaState EffectSet EffectSet
}.

Definition empty_state : SolverState :=
  mkSolverState (fun _ => Unsolved) (fun _ => Unsolved).

(* 
  Constraint Solving Operations 
*)

(* Update the effect state of a specific MetaId in the solver environment *)
Definition update_effect_state (id : MetaId) (new_state : MetaState EffectSet EffectSet) (st : SolverState) : SolverState :=
  mkSolverState (type_metas st) (fun x => if Nat.eqb x id then new_state else effect_metas st x).

(* Update the type state of a specific MetaId in the solver environment *)
Definition update_type_state (id : MetaId) (new_state : MetaState AST AST) (st : SolverState) : SolverState :=
  mkSolverState (fun x => if Nat.eqb x id then new_state else type_metas st x) (effect_metas st).

(* 
  Add an effect to a meta variable.
  This models the transition: Unsolved -> Constrained -> Solved 
*)
Definition add_effect_constraint (id : MetaId) (eff : EffectRef) (st : SolverState) : SolverState :=
  match effect_metas st id with
  | Unsolved => 
      (* Transition from Unsolved to Constrained with a single effect *)
      update_effect_state id (Constrained [eff]) st
  | Constrained effs =>
      (* Add the new effect to the partial knowledge *)
      update_effect_state id (Constrained (eff :: effs)) st
  | Solved effs =>
      (* If it's already fully solved, we might just verify or ignore. 
         For simplicity, we leave it as is, or we could return an error state. *)
      st
  end.

(* Finalize a constrained meta variable, cementing its partial knowledge as the final solved state *)
Definition finalize_meta (id : MetaId) (st : SolverState) : SolverState :=
  match effect_metas st id with
  | Unsolved => update_effect_state id (Solved []) st
  | Constrained effs => update_effect_state id (Solved effs) st
  | Solved effs => st
  end.
