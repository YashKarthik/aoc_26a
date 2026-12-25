let get_nth grid ~x ~y =
  match List.nth_opt grid y with
  | None -> None
  | Some line -> List.nth_opt line x
;;

let check_nth_sq grid ~root_x ~root_y n =
  let hori = get_nth grid ~x:(root_x + n) ~y:root_y in
  let vert = get_nth grid ~x:root_x ~y:(root_y + n) in
  let corn = get_nth grid ~x:(root_x + n) ~y:(root_y + n) in
  match hori, vert, corn with
  | Some '#', Some '#', Some '#' -> true
  | _ -> false
;;

let count_from_node grid ~root_x ~root_y =
  match get_nth grid ~x:root_x ~y:root_y with
  | Some '#' ->
    let rec next_n n cnt =
      if root_y + n >= List.length grid
        then cnt
      else if root_x + n >= ((List.nth grid 0) |> List.length)
        then cnt
      else (
        match check_nth_sq grid ~root_x ~root_y n with
        | true -> next_n (n + 1) (cnt + 1)
        | false -> next_n (n + 1) cnt)
    in
    next_n 1 0
  | _ -> 0
;;

let run () =
  let x = In_channel.with_open_text "./inputs/day3_test.txt" In_channel.input_lines
  |> List.map (fun line -> String.to_seq line |> List.of_seq) in

  let count = ref 0 in
  for i=0 to (List.length x) - 1 do
    for j=0 to List.(length (nth x i)) - 1 do
      count := !count + count_from_node x ~root_x:i ~root_y:j
    done
  done;
  !count
;;
