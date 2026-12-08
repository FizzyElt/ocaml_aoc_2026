let tri n = Int64.div (Int64.mul n (Int64.add n 1L)) 2L

let find_step d =
    let n0 = Int64.of_float (sqrt (2.0 *. Int64.to_float d)) in
    let rec inc n =
        if tri n < d then
          inc (Int64.add n 1L)
        else
          n
    in
    let rec dec n =
        if n > 1L && tri (Int64.sub n 1L) >= d then
          dec (Int64.sub n 1L)
        else
          n
    in
    dec (inc n0)
;;

let char_at seed idx =
    let l0 = Int64.of_int (String.length seed) in
    let rec loop i =
        if i <= l0 then
          seed.[Int64.to_int i - 1]
        else (
          let d = Int64.sub i l0 in
          let n = find_step d in
          let k = Int64.sub d (tri (Int64.sub n 1L)) in
          let next_i = Int64.sub (Int64.mul 2L n) k in
          loop next_i
        )
    in
    loop idx
;;

let password seed start len =
    String.init len (fun offset ->
      char_at seed (Int64.add start (Int64.of_int offset)) )
;;

let res = password "abcde" 100000000000060L 8;;

print_endline res
