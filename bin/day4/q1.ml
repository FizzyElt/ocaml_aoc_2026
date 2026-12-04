open Lib
let is_valid barcode k =
    let n = CCString.length barcode in
    let pattern = CCArray.make k None in
    let rec check i =
        if i >= n then
          true
        else (
          match barcode.[i] with
          | '?' -> check (i + 1)
          | ch ->
            let pos = i mod k in
            ( match pattern.(pos) with
              | None ->
                pattern.(pos) <- Some ch;
                check (i + 1)
              | Some existing when existing = ch -> check (i + 1)
              | Some _ -> false )
        )
    in
    check 0
;;

let min_instructions barcode =
    let n = CCString.length barcode in
    if n = 0 then
      0
    else (
      let rec find_k k =
          if k >= n || is_valid barcode k then
            k
          else
            find_k (k + 1)
      in
      find_k 1
    )
;;

let list = Sys.argv.(1) |> File.read_list_of_line CCString.trim

let res =
    list
    |> CCList.fold_left (fun acc barcode -> acc + min_instructions barcode) 0
;;

let len =
    CCList.fold_left (fun acc barcode -> acc + CCString.length barcode) 0 list
;;

print_endline (CCInt.to_string res);;
print_endline (CCInt.to_string len)
