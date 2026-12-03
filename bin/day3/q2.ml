open Lib

let grid =
    Sys.argv.(1) |> File.read_list_of_line CCString.to_array |> CCArray.of_list
;;

let is_square (x, y) (diff_x, diff_y) grid =
    let (ax, ay) = (x, y) in
    let (bx, by) = (ax + diff_x, ay + diff_y) in
    let (cx, cy) = (bx - diff_y, by + diff_x) in
    let (dx, dy) = (cx - diff_x, cy - diff_y) in

    let a = grid.(ay).(ax) in

    let b = Matrix.get_safe grid by bx |> CCOption.get_or ~default:'.' in
    let c = Matrix.get_safe grid cy cx |> CCOption.get_or ~default:'.' in
    let d = Matrix.get_safe grid dy dx |> CCOption.get_or ~default:'.' in

    a = '#' && b = '#' && c = '#' && d = '#'
;;

let rows = Array.length grid
let cols = Array.length grid.(0)

let count = ref 0

let trees =
    grid
    |> Matrix.foldi
         (fun acc (r, c) v ->
            if v = '#' then
              (c, r) :: acc
            else
              acc )
         []
    |> CCList.rev
    |> CCArray.of_list
;;

let tree_count = CCArray.length trees

let count = ref 0;;

for f_p = 0 to tree_count - 2 do
  for s_p = f_p + 1 to tree_count - 1 do
    let (fx, fy) = trees.(f_p) in
    let (sx, sy) = trees.(s_p) in

    let (diff_x, diff_y) = (Int.abs (sx - fx), Int.abs (sy - fy)) in

    if sx >= fx && sy > fy && is_square (fx, fy) (diff_x, diff_y) grid then
      count := !count + 1
  done
done;

print_endline (CCInt.to_string !count)
