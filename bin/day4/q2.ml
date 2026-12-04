open Lib

let min_instructions barcode =
    let n = CCString.length barcode in
    if n = 0 then
      0
    else (
      (* 1. 預先收集所有非 '?' 的 (索引, 字元)，之後不用重複掃 '?' *)
      let known_list = ref [] in
      for i = n - 1 downto 0 do
        let ch = barcode.[i] in
        if ch <> '?' then known_list := (i, ch) :: !known_list
      done;
      let known = CCArray.of_list !known_list in
      let m = CCArray.length known in
      if m <= 1 then
        1
      else (
        (* 2. 全程共用這兩個陣列，用 stamp.(pos) = k 判斷這輪有沒有填過 *)
        let stamp = CCArray.make n 0 in
        let color = CCArray.make n '\000' in
        let is_valid k =
            let rec check j =
                if j >= m then
                  true
                else (
                  let (idx, ch) = known.(j) in
                  let pos = idx mod k in
                  if stamp.(pos) <> k then (
                    stamp.(pos) <- k;
                    color.(pos) <- ch;
                    check (j + 1)
                  ) else if color.(pos) = ch then
                    check (j + 1)
                  else
                    false
                )
            in
            check 0
        in
        let rec find_k k =
            if k >= n || is_valid k then
              k
            else
              find_k (k + 1)
        in
        find_k 1
      )
    )
;;

let long_barcode =
    Sys.argv.(1) |> File.read_list_of_line CCString.trim |> CCString.concat ""
;;

let res = min_instructions long_barcode;;

print_endline (CCInt.to_string res)
