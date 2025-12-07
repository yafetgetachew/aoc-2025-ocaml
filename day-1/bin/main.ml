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

let parse_manual s =
  let prefix = s.[0] in
  let num_str = String.sub s 1 (String.length s - 1) in
  (prefix, int_of_string num_str)

let calcmove n =
  let res = n mod 100 in
  if res < 0 then res + 100 else res

let move pos seq =
  match parse_manual seq with
  | d, c when d = 'L' ->
      let dist_past_zero = c - pos - 1 in
      let passes =
        if dist_past_zero < 0 then 0 else 1 + (dist_past_zero / 100)
      in
      (calcmove (pos - c), passes)
  | d, c when d = 'R' -> (calcmove (pos + c), (pos + c) / 100)
  | _ -> (pos, 0)

let rec aux pos pass = function
  | [] -> pass
  | h :: t ->
      let n_pos, r = move pos h in
      aux n_pos (pass + r) t

let () =
  let filename = "moves.txt" in
  let moves = read_lines filename in
  let x = aux 50 0 moves in
  Printf.printf "password %d \n" x
