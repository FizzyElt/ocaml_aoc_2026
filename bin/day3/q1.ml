open Lib

let grid =
    Sys.argv.(1) |> File.read_list_of_line CCString.to_array |> CCArray.of_list
;;

let is_square (x, y) w grid =
    let tl = grid.(y).(x) in
    let tr = Matrix.get_safe grid y (x + w) |> CCOption.value ~default:'.' in
    let bl = Matrix.get_safe grid (y + w) x |> CCOption.value ~default:'.' in
    let br =
        Matrix.get_safe grid (y + w) (x + w) |> CCOption.value ~default:'.'
    in

    tl = '#' && tr = '#' && bl = '#' && br = '#'
;;

let rows = Array.length grid
let cols = Array.length grid.(0)

let count = ref 0;;

for y = 0 to rows - 1 do
  for x = 0 to cols - 1 do
    if grid.(y).(x) = '#' then
      for s = x + 1 to cols - 1 do
        let w = cols - s in
        if is_square (x, y) w grid then count := !count + 1
      done
  done
done;

print_endline (CCInt.to_string !count)
