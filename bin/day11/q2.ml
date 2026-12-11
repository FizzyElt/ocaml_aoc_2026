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
  { op : op;
    cond : cond option
  }

(* 閉區間 (l, r) 代表所有滿足 l <= x <= r 的整數（保證 l <= r） *)
type interval = int * int

(* 解析條件子句 *)
let parse_cond = function
  | [] -> None
  | [ "if"; "acc"; "<"; y ] -> Some (Lt (int_of_string y))
  | [ "if"; "acc"; ">"; y ] -> Some (Gt (int_of_string y))
  | tokens -> invalid_arg ("Invalid condition: " ^ String.concat " " tokens)
;;

(* 解析單行指令 *)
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

(* 將區間 [l, r] 裁切到 <= limit 的部分；若成為空區間則回傳 None *)
let clamp_le limit (l, r) =
    let r' = min r limit in
    if l <= r' then
      Some (l, r')
    else
      None
;;

(* 將區間 [l, r] 裁切到 >= limit 的部分；若成為空區間則回傳 None *)
let clamp_ge limit (l, r) =
    let l' = max l limit in
    if l' <= r then
      Some (l', r)
    else
      None
;;

(* 反推單純的算術運算（不考慮條件）：
   若執行「後」的結果落在 [l, r]，那執行「前」的值必定落在：
   - acc = acc + x  => 原值 = acc' - x，區間為 [l - x, r - x]
   - acc = x - acc  => 原值 = x - acc'，負號會讓上下界互換，區間為 [x - r, x - l] *)
let invert_op (l, r) = function
  | Add x -> (l - x, r - x)
  | Sub_from x -> (x - r, x - l)
;;

(* 對單一輸出區間 iv，反推執行這條指令「前」所有可能的合法區間：
   有條件的指令在倒推時會分岔成兩條路徑：
   1. 當初「有執行」運算：把 iv 反算回去後，必須滿足原本的條件 (acc < y 或 acc > y)
   2. 當初「沒執行」運算：數值沒被改變 (仍為 iv)，且必須違反原本的條件 (acc >= y 或 acc <= y) *)
let invert_instr_interval instr iv =
    match instr.cond with
    | None -> [ invert_op iv instr.op ]
    | Some (Lt y) ->
      List.filter_map
        Fun.id
        [ clamp_le (y - 1) (invert_op iv instr.op) (* 有執行：原值 <= y - 1 *);
          clamp_ge y iv (* 沒執行：原值 >= y *)
        ]
    | Some (Gt y) ->
      List.filter_map
        Fun.id
        [ clamp_ge (y + 1) (invert_op iv instr.op) (* 有執行：原值 >= y + 1 *);
          clamp_le y iv (* 沒執行：原值 <= y *)
        ]
;;

(* 將區間列表依左端點排序，並把重疊或相鄰（例如 [1,3] 與 [4,6]）的區間合併，
   避免每次分支都讓區間數量倍增，同時確保最後計算長度時不會重複計數 *)
let merge_intervals ivs =
    let sorted =
        List.sort
          (fun (l1, r1) (l2, r2) ->
             let c = Int.compare l1 l2 in
             if c <> 0 then
               c
             else
               Int.compare r1 r2 )
          ivs
    in
    match sorted with
    | [] -> []
    | first :: rest ->
      let rec loop ((cur_l, cur_r) as cur) acc = function
        | [] -> List.rev (cur :: acc)
        | (l, r) :: tl ->
          (* 因為是整數閉區間，若 l <= cur_r + 1 代表有重疊或緊鄰，可合併 *)
          if l <= cur_r + 1 then
            loop (cur_l, max cur_r r) acc tl
          else
            loop (l, r) (cur :: acc) tl
      in
      loop first [] rest
;;

(* 往回退一步：將當前所有合法區間各自套用反推，再合併整理 *)
let step_back intervals instr =
    intervals
    |> List.concat_map (invert_instr_interval instr)
    |> merge_intervals
;;

(* Part 2：從最後一行的目標結果 [2026, 2026] 出發，
   把指令反轉（由下往上）一路倒推回第一行之前，最後把所有互斥區間的整數個數加總 *)
let solve content =
    let instrs = parse_program content |> List.rev in
    let valid_intervals = List.fold_left step_back [ (2026, 2026) ] instrs in
    List.fold_left (fun acc (l, r) -> acc + (r - l + 1)) 0 valid_intervals
;;

let () =
    let content = Sys.argv.(1) |> File.read_file in
    let res = solve content in
    print_endline (Int.to_string res)
;;
