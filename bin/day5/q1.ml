open Lib

module IntSet = CCSet.Make (CCInt)

(* 1. 用代數資料型別（ADT）表示六種按鈕 *)
type button =
  | Append of string
  | Mul of int
  | Div of int
  | Replace of string * string
  | Oct
  | Bksp

(* 3. 解析輸入字串中的所有 [...] 按鈕 *)
let find_arrow s =
    let len = String.length s in
    let rec loop i =
        if i >= len - 1 then
          None
        else if s.[i] = '-' && s.[i + 1] = '>' then
          Some i
        else
          loop (i + 1)
    in
    loop 0
;;

let parse_button s =
    if s = "oct" then
      Oct
    else if s = "bksp" then
      Bksp
    else if CCString.length s > 0 && s.[0] = '*' then
      Mul (int_of_string (CCString.sub s 1 (CCString.length s - 1)))
    else if CCString.length s > 0 && s.[0] = '/' then
      Div (int_of_string (CCString.sub s 1 (CCString.length s - 1)))
    else (
      match find_arrow s with
      | Some idx ->
        let a = CCString.sub s 0 idx in
        let b = CCString.sub s (idx + 2) (CCString.length s - idx - 2) in
        Replace (a, b)
      | None -> Append s
    )
;;

let parse_input input =
    let len = CCString.length input in
    let rec loop i acc =
        if i >= len then
          CCList.rev acc
        else if input.[i] = '[' then (
          match CCString.index_from_opt input (i + 1) ']' with
          | Some j ->
            let token = CCString.sub input (i + 1) (j - i - 1) in
            loop (j + 1) (parse_button token :: acc)
          | None -> CCList.rev acc
        ) else
          loop (i + 1) acc
    in
    loop 0 []
;;

(* 字串全部替換（不依賴 Str 套件） *)
let replace_all ~src ~dst s =
    let slen = CCString.length s in
    let srclen = CCString.length src in
    if srclen = 0 then
      s
    else (
      let buf = Buffer.create slen in
      let rec loop i =
          if i > slen - srclen then
            Buffer.add_substring buf s i (slen - i)
          else if CCString.sub s i srclen = src then begin
            Buffer.add_string buf dst;
            loop (i + srclen)
          end else begin
            Buffer.add_char buf s.[i];
            loop (i + 1)
          end
      in
      loop 0;
      Buffer.contents buf
    )
;;

(* 2. 套用單一按鈕 *)
let apply_button x = function
  | Oct -> int_of_string (Printf.sprintf "%o" x)
  | Bksp -> x / 10
  | Mul a -> x * a
  | Div a -> x / a
  | Replace (a, b) ->
    int_of_string (replace_all ~src:a ~dst:b (string_of_int x))
  | Append a -> int_of_string (string_of_int x ^ a)
;;

let solve ?(max_presses = 3) input =
    let buttons = parse_input input in
    let rec bfs step seen frontier =
        if step = 0 || IntSet.is_empty frontier then
          seen
        else (
          let next_frontier =
              IntSet.fold
                (fun x acc ->
                   CCList.fold_left
                     (fun acc btn ->
                        let y = apply_button x btn in
                        if IntSet.mem y seen then
                          acc
                        else
                          IntSet.add y acc )
                     acc
                     buttons )
                frontier
                IntSet.empty
          in
          bfs (step - 1) (IntSet.union seen next_frontier) next_frontier
        )
    in
    let init = IntSet.singleton 0 in
    let reachable = bfs max_presses init init in
    IntSet.fold ( + ) reachable 0
;;

let input = Sys.argv.(1) |> File.read_file

let res = solve input;;

print_endline (CCInt.to_string res)
