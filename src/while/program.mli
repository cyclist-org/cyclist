module SH = Seplog.Heap

val termination : bool ref

module Field : sig
  type t = string

  val equal : t -> t -> bool
  val compare : t -> t -> int
  val add : t -> unit
  val get_index : t -> int
  val get_fields : unit -> t list
  val get_no_fields : unit -> int
  val pp_fields : Format.formatter -> Lib.Strng.FList.t -> unit
  val pp : Format.formatter -> unit -> unit
  val reset : unit -> unit
  val parse : (t, 'a) MParser.t
end

exception WrongCmd

val is_prog_var : Seplog.Term.t -> bool
val is_prog_term : Seplog.Term.t -> bool

module Cond : sig
  type t =
    | Eq of Seplog.Term.t * Seplog.Term.t
    | Deq of Seplog.Term.t * Seplog.Term.t
    | Non_det

  val mk_eq : Seplog.Term.t -> Seplog.Term.t -> t
  val mk_deq : Seplog.Term.t -> Seplog.Term.t -> t
  val mk_non_det : unit -> t
  val is_deq : t -> bool
  val is_eq : t -> bool
  val is_non_det : t -> bool
  val is_det : t -> bool
  val dest : t -> Seplog.Term.t * Seplog.Term.t
  val terms : t -> Seplog.Term.Set.t
  val vars : t -> Seplog.Term.Set.t
  val equal : t -> t -> bool
  val subst : Seplog.Subst.t -> t -> t
  val pp : Format.formatter -> t -> unit
  val fork : SH.t -> t -> SH.t * SH.t
  val validated_by : SH.t -> t -> bool
  val invalidated_by : SH.t -> t -> bool
  val parse : (t, 'a) MParser.t
end

module Cmd : sig
  type cmd_t =
    | Stop
    | Return
    | Skip
    | Assign of Seplog.Term.t * Seplog.Term.t
    | Load of Seplog.Term.t * Seplog.Term.t * string
    | Store of Seplog.Term.t * string * Seplog.Term.t
    | New of Seplog.Term.t
    | Free of Seplog.Term.t
    | If of Cond.t * t
    | IfElse of Cond.t * t * t
    | While of Cond.t * t
    | ProcCall of string * Seplog.Term.FList.t
    | Assert of Seplog.Form.t

  and basic_t = { label : int option; cmd : cmd_t }
  and t = basic_t list

  val get_cmd : t -> cmd_t
  val get_cont : t -> t
  val split : t -> t * t
  val is_empty : t -> bool
  val is_not_empty : t -> bool
  val is_assign : t -> bool
  val is_load : t -> bool
  val is_store : t -> bool
  val is_new : t -> bool
  val is_free : t -> bool
  val is_stop : t -> bool
  val is_return : t -> bool
  val is_skip : t -> bool
  val is_proc_call : t -> bool
  val is_assert : t -> bool
  val is_basic : t -> bool
  val is_final : t -> bool
  val is_if : t -> bool
  val is_ifelse : t -> bool
  val is_while : t -> bool
  val mklc : cmd_t -> basic_t
  val mk_basic : cmd_t -> t
  val mk_assign : Seplog.Term.t -> Seplog.Term.t -> t
  val mk_load : Seplog.Term.t -> Seplog.Term.t -> string -> t
  val mk_store : Seplog.Term.t -> string -> Seplog.Term.t -> t
  val mk_new : Seplog.Term.t -> t
  val mk_free : Seplog.Term.t -> t
  val mk_stop : t
  val mk_return : t
  val mk_skip : t
  val mk_proc_call : string -> Seplog.Term.FList.t -> t
  val mk_assert : Seplog.Form.t -> t
  val mk_if : Cond.t -> t -> t
  val mk_ifelse : Cond.t -> t -> t -> t
  val mk_while : Cond.t -> t -> t
  val mk_seq : t -> t -> t
  val mk_from_list : t list -> t
  val parse_cmd_opt : (cmd_t option, 'a) MParser.t
  val parse : (t, 'a) MParser.t
  val dest_cmd : (cmd_t -> 'a) -> t -> 'a
  val dest_stop : t -> unit
  val dest_return : t -> unit
  val dest_skip : t -> unit
  val dest_assign : t -> Seplog.Term.t * Seplog.Term.t
  val dest_load : t -> Seplog.Term.t * Seplog.Term.t * string
  val dest_store : t -> Seplog.Term.t * string * Seplog.Term.t
  val dest_new : t -> Seplog.Term.t
  val dest_free : t -> Seplog.Term.t
  val dest_deref : t -> Seplog.Term.t
  val dest_if : t -> Cond.t * t
  val dest_ifelse : t -> Cond.t * t * t
  val dest_while : t -> Cond.t * t
  val dest_branching : t -> Cond.t
  val dest_proc_call : t -> string * Seplog.Term.FList.t
  val dest_assert : t -> Seplog.Form.t
  val dest_empty : t -> unit
  val number : t -> t
  val cmd_terms : cmd_t -> Seplog.Term.Set.t
  val terms : t -> Seplog.Term.Set.t
  val vars : t -> Seplog.Term.Set.t
  val locals : Seplog.Term.Set.t -> t -> Seplog.Term.Set.t
  val cmd_modifies : ?strict:bool -> cmd_t -> Seplog.Term.Set.t
  val modifies : ?strict:bool -> t -> Seplog.Term.Set.t
  val cmd_equal : cmd_t -> cmd_t -> bool
  val equal : t -> t -> bool
  val subst_cmd : Seplog.Subst.t -> cmd_t -> cmd_t
  val subst : Seplog.Subst.t -> t -> t
  val number_width : int ref
  val indent_by : int ref
  val pp_label : ?abbr:bool -> int -> Format.formatter -> basic_t -> unit
  val pp_cmd : ?abbr:bool -> int -> Format.formatter -> basic_t -> unit
  val pp_lcmd : ?abbr:bool -> int -> Format.formatter -> basic_t -> unit
  val pp : ?abbr:bool -> int -> Format.formatter -> t -> unit
  val to_string : t -> string
  val strip_asserts : t -> t
  val is_while_prog : t -> bool
  val get_dependencies : t -> Lib.Strng.Set.t
end

val program_pp : Format.formatter -> Cmd.t -> unit
val pp_cmd : Format.formatter -> Cmd.t -> unit

module Seq : sig
  type t = Seplog.Form.t * Cmd.t

  val tagset_one : Generic.Tags.t
  val tagpairs_one : Generic.Tagpairs.t
  val tags : t -> Generic.Tags.t
  val tag_pairs : t -> Generic.Tagpairs.t
  val vars : t -> Seplog.Term.Set.t
  val terms : t -> Seplog.Term.Set.t
  val subst : Seplog.Subst.t -> t -> t
  val to_string : t -> string
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val equal_upto_tags : t -> t -> bool
  val subsumed : t -> t -> bool
  val subsumed_upto_tags : t -> t -> bool
  val subst_tags : Generic.Tagpairs.t -> t -> t
end

val program_vars : Seplog.Term.Set.t ref
val set_program : Cmd.t -> unit
val vars_of_program : unit -> Seplog.Term.Set.t
val fresh_fvar : Seplog.Term.Set.t -> Seplog.Term.t
val fresh_fvars : Seplog.Term.Set.t -> int -> Seplog.Term.t list
val fresh_evar : Seplog.Term.Set.t -> Seplog.Term.t
val fresh_evars : Seplog.Term.Set.t -> int -> Seplog.Term.t list
val freshen_case_by_seq : Seq.t -> Seplog.Indrule.t -> Seplog.Indrule.t
val parse_fields : (unit, 'a) MParser.t
val parse_precondition : ?allow_tags:bool -> (Seplog.Form.t, 'a) MParser.t
val parse : (Seq.t, 'a) MParser.t
val of_channel : in_channel -> Seq.t
