module CharMap = Map.Make (Char)
module IntMap = Map.Make (Int)

let waypt_map =
  CharMap.(
    empty
    |> add 'r' 0
    |> add 'o' 1
    |> add 'y' 2
    |> add 'g' 3
    |> add 'b' 4
    |> add 'v' 5)
;;

let waypt_rev_map =
  IntMap.(
    empty
    |> add 0 'r'
    |> add 1 'o'
    |> add 2 'y'
    |> add 3 'g'
    |> add 4 'b'
    |> add 5 'v')
;;

let instr_count_map : int CharMap.t = CharMap.empty

let rec count_instrs instr_count_map program =
  match Seq.uncons program with
  | None -> instr_count_map
  | Some (instr, program) ->
    let updated_counts =
      CharMap.update
        instr
        (fun k ->
           match k with
           | None -> Some 1
           | Some v -> Some (v + 1))
        instr_count_map
    in
    count_instrs updated_counts program
;;

let get_diff curr_wpt next_wpt waypt_map =
  let open CharMap in
  let diff = find next_wpt waypt_map - find curr_wpt waypt_map in
  if diff > 0 then diff else 6 - Int.abs diff
;;

let rec get_pref_idxs start_idx end_idx i lst =
  if i = end_idx
  then List.rev (i :: lst)
  else if i = 0
  then get_pref_idxs start_idx end_idx 5 (i :: lst)
  else get_pref_idxs start_idx end_idx (i - 1) (i :: lst)
;;

let rec construct_instr pref_instrs instr_count_map =
  match pref_instrs with
  | [] -> failwith "no prefs???"
  | pref :: pref_instrs ->
    (match CharMap.find_opt pref instr_count_map with
     | None -> construct_instr pref_instrs instr_count_map
     | Some cnt ->
       if cnt > 0
       then CharMap.add pref (cnt - 1) instr_count_map, pref
       else construct_instr pref_instrs instr_count_map)
;;

let rec construct_program curr_waypt program instr_count_map =
  let open CharMap in
  let start_idx = find curr_waypt waypt_map in
  let pref_instrs =
    get_pref_idxs start_idx ((start_idx + 1) mod 6) start_idx []
    |> List.map (fun x -> IntMap.find x waypt_rev_map)
  in
  let instr_count_map, instr = construct_instr pref_instrs instr_count_map in
  if exists (fun k v -> if v > 0 then true else false) instr_count_map
  then construct_program instr (instr :: program) instr_count_map
  else instr :: program
;;

let run () =
  match
    In_channel.with_open_text "./inputs/day2_test.txt" In_channel.input_line
  with
  | None -> failwith "empty test file??"
  | Some txt ->
    txt
  |> String.to_seq
  |> count_instrs instr_count_map
  |> construct_program 'r' []
  |> List.rev
  |> List.to_seq
  |> Seq.fold_left
       (fun acc c ->
          let diff = get_diff (fst acc) c waypt_map in
          c, snd acc + diff)
       ('r', 0)
  |> snd
;;
