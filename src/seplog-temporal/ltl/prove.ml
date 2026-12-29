open Generic

let default_defs_path = "examples/sl.defs"

module Prover = Prover.Make(Program.Seq)
module F = Frontend.Make(Prover)

let run defs_path prog_path () () =
  let (seq, prog, tfext) = Program.of_channel (open_in prog_path) in
  let prog = Program.Cmd.number prog in
  Program.set_program prog ;
  Rules.setup (Seplog.Defs.of_channel (open_in defs_path));
  F.exit (F.prove_seq !Rules.axioms !Rules.rules (seq, prog, tfext))

let cmd =
  let open Cmdliner in
  let defs =
    Arg.(
      value & opt file default_defs_path
      & info [ "D"; "defs" ] ~docv:"FILE"
          ~doc:"Read inductive definitions from $(docv).")
  in
  let prog =
    Arg.(
      required
      & opt (some file) None
      & info [ "P"; "program" ] ~docv:"FILE"
          ~doc:"Prove safety of the program in $(docv).")
  in
  Cmd.v
    (Cmd.info "prove" ~doc:"Prove a CTL property of a while program"
       ~exits:Frontend.exits)
    Term.(const run $ defs $ prog $ F.common_term () $ Seplog.Prove.opts ())
