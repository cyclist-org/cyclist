val opts : unit -> unit Cmdliner.Term.t
(** Options for the Separation logic entailment prover.
    These include the backlink selection fuction, which level of lemma
    speculation to try, whether the use the invalidity heuristic, and whether to
    use partition strengthening the invalidity heuristic. *)

val cmd : unit Cmdliner.Cmd.t
(** The [cyclist sl prove] subcommand. *)
