module Proof :
  Generic.Proof.S
    with type t = Generic.Proof.Make(Seq).t
     and type seq_t = Seq.t
     and type node_t = Generic.Proofnode.Make(Seq).t

module Rule :
  Generic.Proofrule.S
    with type seq_t = Seq.t
     and type proof_t = Generic.Proof.Make(Seq).t

module Seqtactics : Generic.Seqtactics.S with type seq_t = Seq.t

val product_subsumed_upto_tags : Prod.t -> Prod.t -> bool
val ex_falso_axiom : Rule.t
val id_axiom : Rule.t
val axioms : Rule.t ref
val eq_subst_rule : Seqtactics.t
val simplify_eqs : Seqtactics.t
val bijections : Lib.Strng.Set.t
val bij_eqs : Seqtactics.t
val func_eqs : Seqtactics.t
val eq_ex_subst_rule : Seqtactics.t
val simpl_rhs : Seqtactics.t
val simplify_rules : Seqtactics.t list
val simplify_seq : Seqtactics.t
val simplify : Rule.t
val wrap : Seqtactics.t -> Rule.t
val lhs_disj_to_products : Rule.t
val rhs_conj_to_atoms : Rule.t
val instantiate_ex : Rule.t
val matches_ident : string -> Prod.elt -> bool
val args_of_ipred : Prod.elt -> Term.t list
val gen_right_rules : string * Case.t list -> Rule.t list
val gen_left_rules : string * Case.t list -> Rule.t

val matches_fun :
  Seq.t -> Seq.t -> ((Generic.Tagpairs.t * string) * Term.substitution) list

val subst_rule : Term.substitution -> Seq.t -> Seqtactics.t
val weaken : Seq.t -> Seqtactics.t
val dobackl : int -> Rule.proof_t -> (int list * Rule.proof_t) list
val fold : string * Case.t list -> Rule.t
val rules : Rule.t ref
val setup : Defs.t -> unit
