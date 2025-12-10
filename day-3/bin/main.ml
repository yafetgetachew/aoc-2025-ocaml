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

let find_max_pair list =
  let rec aux max_pair max_seen = function
    | [] -> max_pair
    | x :: tail ->
        let potential_pair = (max_seen * 10) + x in

        let new_max_pair =
          if potential_pair > max_pair then potential_pair else max_pair
        in

        let new_max_seen = if x > max_seen then x else max_seen in

        aux new_max_pair new_max_seen tail
  in
  aux (-1) (-1) list

let into_list line =
  line |> String.to_seq |> List.of_seq |> List.map (fun i -> Char.code i - 48)

let banks = read_lines "banks.txt"

let () =
  let max_list = List.map (fun l -> find_max_pair (into_list l)) banks in
  let sum = List.fold_left (fun acc x -> acc + x) 0 max_list in
  Printf.printf "%d" sum
(* let max = List.fold_left(fun acc x -> acc + x) max_list *)
(* let sum = List.fold_left(fun x -> ) *)
