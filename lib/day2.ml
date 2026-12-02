module CharMap = Map.Make (Char)

let waypt_map =
  CharMap.(
    empty |> add 'r' 0 |> add 'o' 1 |> add 'y' 2 |> add 'g' 3 |> add 'b' 4
    |> add 'v' 5 )

let get_diff curr_wpt next_wpt waypt_map =
  let open CharMap in
  let diff = find next_wpt waypt_map - find curr_wpt waypt_map in
  if diff > 0 then diff else 6 - Int.abs diff

let run () =
  match
    In_channel.with_open_text "./inputs/day2_test.txt" In_channel.input_line
  with
  | None ->
      failwith "empty test file??"
  | Some txt ->
      txt |> String.to_seq
      |> Seq.fold_left
           (fun acc c ->
             let diff = get_diff (fst acc) c waypt_map in
             (c, snd acc + diff) )
           ('r', 0)
      |> snd
