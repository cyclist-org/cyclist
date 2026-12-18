val z3_path : string ref
(** Path to the z3 executable, looked up in PATH by default. *)

val times : int ref
val is_unsat : string -> bool
