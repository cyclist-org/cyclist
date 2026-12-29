(** Runs a benchmark case for the proof-trace expect tests. *)

val run : string list -> unit
(** [run args] runs cyclist with [args], and the flags that make it print a
    proof and set its timeout, from the root of the build tree, where the paths
    in [args] are resolved, and prints its exit code, then its standard output
    and standard error with the lines that vary from run to run removed. *)
