module StringMap = Map.Make (String)

let smap : int StringMap.t = StringMap.empty
let print_map m = StringMap.iter (fun k v -> Printf.printf "%s -> %d\n" k v) m

let run () =
  In_channel.with_open_text "./inputs/day1_test.txt" In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter (fun s -> String.length s > 0)
  |> List.fold_left
       (fun acc elem ->
          StringMap.update
            elem
            (fun mapped_elem ->
               match mapped_elem with
               | None -> Some 1
               | Some v -> Some (v + 1))
            acc)
       smap
  |> StringMap.bindings
  |> List.sort (fun a b -> if snd a > snd b then 1 else if snd a < snd b then -1 else 0)
  |> List.take 3
  |> List.fold_left (fun acc cnt_pair -> (cnt_pair |> fst |> int_of_string) * acc) 1
;;
