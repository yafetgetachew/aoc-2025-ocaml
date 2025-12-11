let read_lines filename =
  let chan = open_in filename in
  try
    let rec read_loop acc =
      try
        let line = input_line chan in
        read_loop (line :: acc)
      with End_of_file ->
        close_in chan;
        List.rev acc
    in
    read_loop []
  with e ->
    close_in_noerr chan;
    raise e

(* let find_max_pair list = *)
(* let rec aux max_pair max_seen = function *)
(* | [] -> max_pair *)
(* | x :: tail -> *)
(* let potential_pair = (max_seen * 10) + x in *)
(**)
(* let new_max_pair = *)
(* if potential_pair > max_pair then potential_pair else max_pair *)
(* in *)
(**)
(* let new_max_seen = if x > max_seen then x else max_seen in *)
(**)
(* aux new_max_pair new_max_seen tail *)
(* in *)
(* aux (-1) (-1) list *)

let rec split_after target = function
  | [] -> []
  | h :: t -> if h = target then t else split_after target t

let get_max_in_range k list =
  let rec aux i current_max = function
    | [] -> current_max
    | h :: t ->
        if i >= k then current_max
        else
          let new_max = if h > current_max then h else current_max in
          aux (i + 1) new_max t
  in
  aux 0 (-1) list

let rec max_12 needed list =
  if needed = 0 then []
  else
    let available = List.length list in
    let range = available - needed + 1 in
    let best_digit = get_max_in_range range list in
    let remaining_list = split_after best_digit list in
    best_digit :: max_12 (needed - 1) remaining_list

let into_list line =
  line |> String.to_seq |> List.of_seq |> List.map (fun i -> Char.code i - 48)

let banks = read_lines "banks-2.txt"
let digits l = List.fold_left (fun acc x -> (acc * 10) + x) 0 l

let () =
  (* let max_list = List.map (fun l -> find_max_pair (into_list l)) banks in *)
  let max_list = List.map (fun l -> max_12 12 (into_list l)) banks in
  let sum = max_list |> List.map digits |> List.fold_left ( + ) 0 in
  Printf.printf "%d" sum

