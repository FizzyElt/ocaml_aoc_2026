open Lib

(* 兩種算術指令：
   - Add x      : acc = acc + x
   - Sub_from x : acc = x - acc *)
type op =
  | Add of int
  | Sub_from of int

(* 指令尾端的可選條件：
   - Lt y : if acc < y
   - Gt y : if acc > y *)
type cond =
  | Lt of int
  | Gt of int

(* 一條完整指令，cond = None 代表無條件執行 *)
type instr =
  { op : op
  ; cond : cond option
  }

(* 解析條件子句（剩下的 token 串列） *)
let parse_cond = function
  | [] -> None
  | [ "if"; "acc"; "<"; y ] -> Some (Lt (int_of_string y))
  | [ "if"; "acc"; ">"; y ] -> Some (Gt (int_of_string y))
  | tokens ->
    invalid_arg ("Invalid condition: " ^ String.concat " " tokens)
;;

(* 解析單行指令，依空白拆成 token 後做 pattern matching *)
let parse_line line =
    let tokens =
        String.split_on_char ' ' line |> List.filter (fun s -> s <> "")
    in
    match tokens with
    | "acc" :: "=" :: "acc" :: "+" :: x :: rest ->
      { op = Add (int_of_string x); cond = parse_cond rest }
    | "acc" :: "=" :: x :: "-" :: "acc" :: rest ->
      { op = Sub_from (int_of_string x); cond = parse_cond rest }
    | _ -> invalid_arg ("Invalid instruction: " ^ line)
;;

(* 解析整份輸入檔（忽略空白行） *)
let parse_program content =
    String.split_on_char '\n' content
    |> List.map String.trim
    |> List.filter (fun s -> s <> "")
    |> List.map parse_line
;;

(* 檢查目前 acc 是否符合條件；無條件時恆為 true *)
let eval_cond acc = function
  | None -> true
  | Some (Lt y) -> acc < y
  | Some (Gt y) -> acc > y
;;

(* 套用算術運算，回傳更新後的 acc *)
let apply_op acc = function
  | Add x -> acc + x
  | Sub_from x -> x - acc
;;

(* 執行單條指令：條件成立才套用運算，否則保持 acc 不變 *)
let exec_instr acc instr =
    if eval_cond acc instr.cond then
      apply_op acc instr.op
    else
      acc
;;

(* 從初始值 init_acc 開始，由上往下依序執行所有指令 *)
let run init_acc instrs = List.fold_left exec_instr init_acc instrs

(* Part 1：初始 acc = 2026，求執行完畢後的 acc *)
let solve content = parse_program content |> run 2026

let () =
    let content = Sys.argv.(1) |> File.read_file in
    let res = solve content in
    print_endline (Int.to_string res)
;;
