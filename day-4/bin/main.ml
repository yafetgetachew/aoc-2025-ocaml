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

let to_grid lines =
  match lines with
  | [] -> [||] 
  | first_line :: _ ->
      let rows = List.length lines in
      let cols = String.length first_line in
      let grid = Array.make_matrix rows cols '.' in
      
      List.iteri (fun r line ->
        String.iteri (fun c char -> 
          grid.(r).(c) <- char
        ) line
      ) lines;
      
      grid

let accessible r c grid =
  let rows = Array.length grid in
  let cols = Array.length grid.(0) in

  if grid.(r).(c) <> '@' then false
  else begin
    
    let is_paper nr nc =
      if nr < 0 || nr >= rows || nc < 0 || nc >= cols then 
        false 
      else 
        grid.(nr).(nc) = '@'
    in

    let offsets = [
      (-1, -1); (-1, 0); (-1, 1);
      (0, -1);           (0, 1);
      (1, -1);  (1, 0);  (1, 1)
    ] in

    let neighbor_count = 
      List.fold_left (fun count (dr, dc) -> 
        if is_paper (r + dr) (c + dc) then count + 1 else count
      ) 0 offsets
    in

    neighbor_count < 4
  end

let solve grid =
  let rows = Array.length grid in
  let cols = Array.length grid.(0) in

  let rec run_generation total_acc =
    let to_remove = ref [] in
    for r = 0 to rows - 1 do
      for c = 0 to cols - 1 do
        if accessible r c grid then 
          to_remove := (r, c) :: !to_remove
      done
    done;

    match !to_remove with
    | [] -> total_acc     | candidates ->
        List.iter (fun (r, c) -> grid.(r).(c) <- '.') candidates;
        
        run_generation (total_acc + List.length candidates)
  in
  
  run_generation 0

let () =
  let lines = read_lines "grid.txt" in
  let grid = to_grid lines in

  Printf.printf "%d \n" (solve grid)
