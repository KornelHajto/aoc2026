(* Day 3: Foggy Forest *)
let read_lines ic =
  let rec loop acc =
    match input_line ic with
    | line -> loop (line :: acc)
    | exception End_of_file -> List.rev acc
  in
  loop []

let solve lines =
  let lines = List.filter (fun l -> String.trim l <> "") lines in
  let grid = Array.of_list (List.map String.trim lines) in
  let rows = Array.length grid in
  let tree r c =
    r < rows && c < String.length grid.(r) && grid.(r).[c] = '#'
  in
  (* For each row, the column indices of its trees. *)
  let cols_of row =
    let acc = ref [] in
    String.iteri (fun c ch -> if ch = '#' then acc := c :: !acc) row;
    Array.of_list (List.rev !acc)
  in
  let count = ref 0 in
  Array.iteri
    (fun r row ->
      let cs = cols_of row in
      let n = Array.length cs in
      (* Each pair of trees on the same row is a candidate top edge. *)
      for i = 0 to n - 2 do
        for j = i + 1 to n - 1 do
          let c1 = cs.(i) and c2 = cs.(j) in
          let d = c2 - c1 in
          if tree (r + d) c1 && tree (r + d) c2 then incr count
        done
      done)
    grid;
  !count

(* Part 2: squares at any rotation.*)
let solve2 lines =
  let lines = List.filter (fun l -> String.trim l <> "") lines in
  let grid = Array.of_list (List.map String.trim lines) in
  let rows = Array.length grid in
  let tree x y =
    y >= 0 && y < rows && x >= 0 && x < String.length grid.(y)
    && grid.(y).[x] = '#'
  in
  let pts = ref [] in
  Array.iteri
    (fun y row -> String.iteri (fun x ch -> if ch = '#' then pts := (x, y) :: !pts) row)
    grid;
  let pts = Array.of_list !pts in
  let n = Array.length pts in
  let count = ref 0 in
  for i = 0 to n - 1 do
    let x0, y0 = pts.(i) in
    for j = 0 to n - 1 do
      let x1, y1 = pts.(j) in
      let a = x1 - x0 and b = y1 - y0 in
      if a > 0 && b >= 0 && tree (x1 - b) (y1 + a) && tree (x0 - b) (y0 + a)
      then incr count
    done
  done;
  !count

let () =
  let ic = if Array.length Sys.argv > 1 then open_in Sys.argv.(1) else stdin in
  let lines = read_lines ic in
  if ic != stdin then close_in ic;
  Printf.printf "Part 1: %d\nPart 2: %d\n" (solve lines) (solve2 lines)
