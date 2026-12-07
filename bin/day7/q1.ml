open Lib

type expr =
  | At of int * int
  | Offset of int * int * string
  | Between of string * string

(* 解析 "123,456" 或 "+17,-161" *)
let parse_pair s =
    match String.split_on_char ',' s with
    | [ x; y ] -> (int_of_string x, int_of_string y)
    | _ -> failwith ("Invalid coordinate pair: " ^ s)
;;

let parse_line line =
    let tokens =
        line
        |> String.trim
        |> String.split_on_char ' '
        |> List.filter (fun s -> s <> "")
    in
    match tokens with
    | [ name; "is"; "at"; coords ] ->
      let (x, y) = parse_pair coords in
      (name, At (x, y))
    | [ name; "is"; delta; "from"; src ] ->
      let (dx, dy) = parse_pair delta in
      (name, Offset (dx, dy, src))
    | [ name; "is"; "between"; a; "and"; b ] -> (name, Between (a, b))
    | _ -> failwith ("Invalid line: " ^ line)
;;

let build_rules lines =
    let tbl = Hashtbl.create 256 in
    List.iter
      (fun line ->
         let trimmed = String.trim line in
         if trimmed <> "" then (
           let (name, expr) = parse_line trimmed in
           Hashtbl.replace tbl name expr
         ) )
      lines;

    tbl
;;

let solve rules target =
    let memo = Hashtbl.create 256 in
    let rec eval name =
        match Hashtbl.find_opt memo name with
        | Some coord -> coord
        | None -> begin
          let coord =
              match Hashtbl.find_opt rules name with
              | None -> failwith ("Undefined location: " ^ name)
              | Some (At (x, y)) -> (x, y)
              | Some (Offset (dx, dy, src)) ->
                let (x, y) = eval src in
                (x + dx, y + dy)
              | Some (Between (a, b)) ->
                let (x1, y1) = eval a in
                let (x2, y2) = eval b in
                ((x1 + x2) / 2, (y1 + y2) / 2)
          in
          Hashtbl.add memo name coord;
          coord
          end
    in
    eval target
;;

let lines = Sys.argv.(1) |> File.read_list_of_line Fun.id

let rules = build_rules lines

let (x, y) = solve rules "SHOVEL";;

Printf.printf "%d,%d\n" x y
