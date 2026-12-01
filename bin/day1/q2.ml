open Lib

module M = CCMap.Make (CCInt)

let group (l : int list) : int M.t =
    let increment_count counts n =
        M.update
          n
          (function
            | None -> Some 1
            | Some count -> Some (count + 1) )
          counts
    in
    List.fold_left increment_count M.empty l
;;

let last_three (counts : int M.t) : (int * int) list =
    let lower (_n1, c1) (_n2, c2) = c1 < c2 in
    let rec insert entry = function
      | [] -> [ entry ]
      | head :: tail as entries ->
        if lower entry head then
          entry :: entries
        else
          head :: insert entry tail
    in
    M.fold
      (fun number count top -> insert (number, count) top |> CCList.take 3)
      counts
      []
;;
CCInt.of_string;;
let _ =
    let list = Sys.argv.(1) |> File.read_list_of_line CCInt.of_string_exn in
    let list = list |> group |> last_three |> List.map fst in

    let res = CCList.fold_left (fun acc n -> acc * n) 1 list in

    print_endline (CCInt.to_string res)
;;
