open Misc

module Make (T : Utilsigs.BasicType) = struct
  include Map.Make (T)

  let equal eq m m' = m == m' || equal eq m m'
  let compare comp m m' = if m == m' then 0 else compare comp m m'

  let hash_fold_t hash_fold_v state map =
    fold
      (fun k v st -> hash_fold_v (T.hash_fold_t st k) v)
      map
      (Ppx_hash_lib.Std.Hash.fold_int state (cardinal map))

  let rec fixpoint eq f x =
    let y = f x in
    if equal eq x y then x else fixpoint eq f y

  (* NB this prioritises bindings of the first argument *)
  let union m m' =
    merge
      (fun _k v_opt v_opt' ->
        match (v_opt, v_opt') with Some _, _ -> v_opt | _, _ -> v_opt')
      m m'

  let find_map (type a) (f : key -> 'v -> a option) (s : 'v t) =
    let exception Found of a option in
    try
      iter
        (fun k v -> match f k v with None -> () | some -> raise (Found some))
        s;
      None
    with Found some -> some

  let pp pp_val fmt m =
    let aux fmt m =
      iter (fun k v -> Format.fprintf fmt "@[(%a->%a);@]@ " T.pp k pp_val v) m
    in
    Format.fprintf fmt "@[%a@]" aux m

  let to_string val_to_string m =
    let pp_val fmt v = Format.pp_print_string fmt (val_to_string v) in
    mk_to_string (pp pp_val) m

  let submap eq m m' = for_all (fun k v -> mem k m' && eq v (find k m')) m

  let add_bindings bs m = List.fold_left (fun m (k, v) -> add k v m) m bs
end
