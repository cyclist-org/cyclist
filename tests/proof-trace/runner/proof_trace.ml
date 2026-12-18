(* How long to wait before killing a case. checkproof takes no timeout, and a
   prover's own may fail to fire. *)
let deadline = 65.

(* The flags that make a case print its evidence, and bound its run. Must
   match evidence_flags in ../choose-cases.py. *)
let evidence_flags = function
  | "checkproof" :: _ -> []
  | _ -> [ "-p"; "-t"; "60" ]

let exe = Filename.concat "src" (Filename.concat "cli" "cyclist.exe")

(* The root of the build tree: the closest ancestor of the test's directory
   that holds the cyclist executable. *)
let rec find_root dir =
  if Sys.file_exists (Filename.concat dir exe) then dir
  else
    let parent = Filename.dirname dir in
    if parent = dir then failwith "proof_trace: cyclist.exe not found"
    else find_root parent

let root = lazy (find_root (Sys.getcwd ()))

(* With TERM set, cyclist lays proofs out to the width of the terminal. *)
let env =
  lazy
    (Unix.environment () |> Array.to_list
    |> List.filter (fun v ->
        not
          (List.exists
             (fun p -> String.starts_with ~prefix:p v)
             [ "TERM="; "LC_ALL="; "OCAMLRUNPARAM=" ]))
    |> List.append [ "TERM=dumb"; "LC_ALL=C" ]
    |> Array.of_list)

let noise = [ "Execution time:"; "z3 called"; "Total time taken" ]

let print_normalised file =
  let text = In_channel.with_open_bin file In_channel.input_all in
  let text =
    if String.ends_with ~suffix:"\n" text then
      String.sub text 0 (String.length text - 1)
    else text
  in
  if text <> "" then
    String.split_on_char '\n' text
    |> List.iter (fun line ->
        if
          not
            (List.exists (fun prefix -> String.starts_with ~prefix line) noise)
        then print_endline line)

(* Wait for [pid], killing it if it is still running at [deadline]. *)
let rec wait pid until =
  match Unix.waitpid [ Unix.WNOHANG ] pid with
  | 0, _ when Unix.gettimeofday () > until ->
      Unix.kill pid Sys.sigkill;
      ignore (Unix.waitpid [] pid);
      None
  | 0, _ ->
      Unix.sleepf 0.01;
      wait pid until
  | _, Unix.WEXITED code -> Some code
  | _, (Unix.WSIGNALED _ | Unix.WSTOPPED _) -> None

let run args =
  let root = Lazy.force root in
  let out = Filename.temp_file "proof-trace" ".out" in
  let err = Filename.temp_file "proof-trace" ".err" in
  let open_out f = Unix.openfile f [ O_WRONLY; O_TRUNC ] 0 in
  let stdin = Unix.openfile "/dev/null" [ O_RDONLY ] 0 in
  let fd_out = open_out out and fd_err = open_out err in
  let cwd = Sys.getcwd () in
  Sys.chdir root;
  let pid =
    Fun.protect
      ~finally:(fun () -> Sys.chdir cwd)
      (fun () ->
        Unix.create_process_env exe
          (Array.of_list ((exe :: args) @ evidence_flags args))
          (Lazy.force env) stdin fd_out fd_err)
  in
  List.iter Unix.close [ stdin; fd_out; fd_err ];
  let code = wait pid (Unix.gettimeofday () +. deadline) in
  Printf.printf "exit: %s\n"
    (match code with None -> "killed" | Some c -> string_of_int c);
  print_normalised out;
  if (Unix.stat err).st_size > 0 then (
    print_endline "--- stderr";
    print_normalised err);
  Sys.remove out;
  Sys.remove err
