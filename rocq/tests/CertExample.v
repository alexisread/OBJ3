(** A hand-made certificate, and the same certificate tampered with. *)

From Stdlib Require Import List String.
From Obj3 Require Import Cert.Logic.
Import ListNotations.
Open Scope string_scope.

Definition a := App "a" [].
Definition zero := App "0" [].
Definition plus x y := App "+" [x; y].

(** [+] is associative and commutative; one equation [X + 0 = X]. *)
Definition S : Sig := {| sassoc := String.eqb "+"; scomm := String.eqb "+" |}.
Definition E : list Eqn := [{| lhs := plus (Var "X") zero; rhs := Var "X"; conds := [] |}].

Definition rewrite_at (path : list nat) : CStep :=
  {| cs_rule := 0; cs_subst := [("X", a)]; cs_path := path; cs_before := []; cs_after := [];
     cs_conds := []; cs_node := None |}.

(** [0 + (a + 0) --> 0 + a --> a]: the second step uses commutativity. *)
Definition cert (result : T) : Cert :=
  {| c_trusted := []; c_conds := []; c_start := plus zero (plus a zero); c_result := result;
     c_steps := [rewrite_at [1]; rewrite_at []] |}.

Example accepted : check S E (cert a) = true.
Proof. vm_compute; reflexivity. Qed.

Example rejected : check S E (cert zero) = false.
Proof. vm_compute; reflexivity. Qed.

(** What acceptance means: [check_sound] turns it into a derivation. *)
Example derivation : Derives S E (plus zero (plus a zero)) a.
Proof. exact (check_sound S E (cert a) accepted). Qed.

(** The soundness theorem rests on no axioms. *)
Print Assumptions check_sound.
