let rows = Csv.load "ids.txt"
let ids = List.flatten rows
(* let () = List.iter (fun item -> print_endline item) ids *)

let rec check_pattern pat str =
  match str with
  | "" -> true
  | _ ->
      let p_len = String.length pat in
      let s_len = String.length str in

      if s_len < p_len then false
      else
        let prefix = String.sub str 0 p_len in
        if prefix = pat then
          check_pattern pat (String.sub str p_len (s_len - p_len))
        else false

let check_invalid s =
  let len = String.length s in
  let rec try_pattern n =
    if n > len / 2 then false
    else if len mod n = 0 then
      if check_pattern (String.sub s 0 n) s then true else try_pattern (n + 1)
    else try_pattern (n + 1)
  in
  try_pattern 1

(**)
(* let check_invalid n = *)
(* match string_of_int n with *)
(* | "" -> 0 *)
(* | s -> *)
(* if String.length s mod 2 <> 0 then 0 *)
(* else *)
(* let len = String.length s in *)
(* let mid = len / 2 in *)
(* let part_a = String.sub s 0 mid in *)
(* let part_b = String.sub s mid (len - mid) in *)
(* if String.equal part_a part_b then int_of_string s else 0 *)
(**)

let to_range r =
  let s, e =
    match String.split_on_char '-' r with
    | s :: e :: _ -> (int_of_string s, int_of_string e)
    | [ s ] -> (int_of_string s, 0)
    | [] -> (0, 0)
  in
  (s, e)

let list_bw_range r =
  let s, e = to_range r in
  let len = e - s + 1 in
  let lst = List.init len (fun i -> i + s) in
  lst

(* let check_bw_range rl = List.map check_pattern rl *)

let rec iter_over sum = function
  | [] -> sum
  | h :: t ->
      if check_invalid (string_of_int h) then iter_over (sum + h) t
      else iter_over sum t

let check_bw_range rl = List.map (iter_over 0) rl

let () =
  let rl = List.map list_bw_range ids in
  let validity_list = check_bw_range rl in
  (* List.iter (fun i -> Printf.printf "%b" i) (List.flatten validity_list) *)

  let rec aux count validity_list =
    match validity_list with [] -> count | h :: t -> aux (count + h) t
  in
  let result = aux 0 validity_list in

  Printf.printf "%d" result
