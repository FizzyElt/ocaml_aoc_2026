open Lib

module IntSet = CCSet.Make (CCInt)

type button =
  | Append of string
  | Mul of int
  | Div of int
  | Replace of string * string
  | Oct
  | Bksp

let replace_all ~src ~dst s =
    let s_len = CCString.length s in
    let src_len = CCString.length src in
    if src_len = 0 then
      s
    else (
      let buf = Buffer.create s_len in
      let rec loop i =
          if i > s_len - src_len then
            Buffer.add_substring buf s i (s_len - i)
          else if CCString.sub s i src_len = src then begin
            Buffer.add_string buf dst;
            loop (i + src_len)
          end else begin
            Buffer.add_char buf s.[i];
            loop (i + 1)
          end
      in
      loop 0;
      Buffer.contents buf
    )
;;

(* 套用按鈕：若有設定 limit，超過上限（或溢位）時按鈕無效，回傳原本的 x *)
let apply_button ~limit x btn =
    let candidate =
        match btn with
        | Oct -> int_of_string_opt (Printf.sprintf "%o" x)
        | Bksp -> Some (x / 10)
        | Mul a -> Some (x * a)
        | Div a -> Some (x / a)
        | Replace (a, b) ->
          int_of_string_opt (replace_all ~src:a ~dst:b (string_of_int x))
        | Append a -> int_of_string_opt (string_of_int x ^ a)
    in
    match (candidate, limit) with
    | (None, _) -> x
    | (Some y, Some max_v) when y > max_v -> x
    | (Some y, _) -> y
;;

let find_arrow s =
    let len = CCString.length s in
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

(* max_presses = None 表示不限步數；limit = Some 9999 表示最多四位數 *)
let solve ?limit input =
    let buttons = parse_input input in
    let rec bfs seen frontier =
        if IntSet.is_empty frontier then
          seen
        else (
          let next_frontier =
              IntSet.fold
                (fun x acc ->
                   CCList.fold_left
                     (fun acc btn ->
                        let y = apply_button ~limit x btn in
                        if IntSet.mem y seen then
                          acc
                        else
                          IntSet.add y acc )
                     acc
                     buttons )
                frontier
                IntSet.empty
          in
          bfs (IntSet.union seen next_frontier) next_frontier
        )
    in
    let init = IntSet.singleton 0 in
    let reachable = bfs init init in
    IntSet.fold ( + ) reachable 0
;;

let input = Sys.argv.(1) |> File.read_file

let res = solve ~limit:9999 input;;

print_endline (CCInt.to_string res)
