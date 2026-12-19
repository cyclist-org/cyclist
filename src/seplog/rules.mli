module SH = Heap

exception Not_symheap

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

val set_default_select_f : int -> unit
val default_select_f_descr : ?line_prefix:string -> unit -> string

type t_lemma_level = NO_LEMMAS | ONLY_WITH_PREDICATES | NON_EMPTY | ANY

val lemma_equal : t_lemma_level -> t_lemma_level -> bool
val lemma_level : t_lemma_level ref
val set_lemma_level : int -> unit
val lemma_option_descr_str : ?line_prefix:string -> unit -> string
val id_axiom : Rule.t
val preddefs : Defs.t ref
val ex_falso_axiom : Rule.t
val lhs_disj_to_symheaps : Rule.t
val rhs_disj_to_symheaps_rl : Seqtactics.t
val rhs_disj_to_symheaps : Rule.t
val lhs_instantiate_ex_tags : Seqtactics.t
val lhs_instantiate_ex_vars : Seqtactics.t
val lhs_instantiation_rules : Seqtactics.t list
val lhs_instantiate_seq : Seqtactics.t
val lhs_instantiate : Rule.t
val eq_subst_rule : Seqtactics.t
val eq_ex_subst_rule : Seqtactics.t
val eq_simplify : Seqtactics.t
val deq_simplify : Seqtactics.t
val constraint_simplify : Seqtactics.t
val norm : Seqtactics.t
val simplify_rules : Seqtactics.t list
val simplify_seq : Seqtactics.t
val simplify : Rule.t
val wrap : Seqtactics.t -> Rule.t
val pto_intro_rule : Rule.t
val pred_intro_rule : Rule.t
val instantiate_pto : Rule.t
val constraint_match_tag_instantiate : Rule.t
val upper_bound_tag_instantiate : Rule.t
val bounds_intro_rl : Seqtactics.t
val bounds_intro : Rule.t
val ruf_rl : Defs.t -> Seqtactics.t
val ruf : Defs.t -> Rule.t
val luf : Defs.t -> Rule.t
val matches : Seq.t -> Seq.t -> Unify.Unidirectional.state list
val subst_rule : Subst.t * Generic.Tagpairs.t -> Seq.t -> Seqtactics.t
val weaken : Seq.t -> Seqtactics.t
val left_transform_rule : Seq.t -> Seqtactics.t
val right_transform_rule : Seq.t -> Seqtactics.t
val apply_lemma : Seq.t * Seq.t -> Seqtactics.t

val mk_backlink_rule_seq :
  Subst.t * Generic.Tagpairs.t -> Seq.t -> int * Seq.t -> Rule.t

val mk_lemma_rule_seq :
  Subst.t * Generic.Tagpairs.t -> Seq.t -> int * Seq.t -> Rule.t

type backlink_t = FULL of Rule.t | PARTIAL of Rule.t

val dest_taggedrule : backlink_t -> Rule.t
val cmp_taggedrule : backlink_t -> backlink_t -> int
val dobackl : int -> Rule.proof_t -> (int list * Rule.proof_t) list
val axioms : Rule.t ref
val rules : Rule.t ref
val use_invalidity_heuristic : bool ref
val setup : Defs.t -> unit
