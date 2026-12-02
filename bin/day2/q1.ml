open Lib

let to_code = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> invalid_arg "unknown color"
;;

let _ =
    let list =
        Sys.argv.(1) |> File.read_file |> CCString.to_list |> CCList.map to_code
    in

    let (_, total) =
        list
        |> CCList.fold_left
             (fun (curr, acc) next ->
                let d = (next - curr + 6) mod 6 in

                let d =
                    if d = 0 then
                      6
                    else
                      d
                in

                (next, acc + d) )
             (to_code 'r', 0)
    in

    print_int total
;;
