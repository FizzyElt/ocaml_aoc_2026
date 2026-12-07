open Lib

type expr =
  | At of int * int
  | Offset of int * int * string
  | Between of string * string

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

let parse_all lines =
    lines
    |> List.map String.trim
    |> List.filter (fun s -> s <> "")
    |> List.map parse_line
;;

(* 1. 找 col 欄從 start_row 往下絕對值最大的列 *)
let find_pivot_row mat m start_row col =
    let best = ref start_row in
    for r = start_row + 1 to m - 1 do
      if abs_float mat.(r).(col) > abs_float mat.(!best).(col) then best := r
    done;
    !best
;;

(* 2. 交換兩列 *)
let swap_rows mat r1 r2 =
    let tmp = mat.(r1) in
    mat.(r1) <- mat.(r2);
    mat.(r2) <- tmp
;;

(* 3. 把第 r 列從 col 開始全部除以 div，讓主元變成 1 *)
let normalize_row mat r col width =
    let div = mat.(r).(col) in
    for c = col to width - 1 do
      mat.(r).(c) <- mat.(r).(c) /. div
    done
;;

(* 4. 用 pivot_row 把其他所有列的 col 欄消成 0 *)
let eliminate_other_rows mat m pivot_row col width =
    for r = 0 to m - 1 do
      if r <> pivot_row then begin
        let factor = mat.(r).(col) in
        if abs_float factor > 1e-12 then
          for c = col to width - 1 do
            mat.(r).(c) <- mat.(r).(c) -. (factor *. mat.(pivot_row).(c))
          done
      end
    done
;;

let solve_gaussian instructions target =
    (* 1. 用 BFS 找出與 target 連通的所有變數 *)
    let adj = Hashtbl.create 256 in
    let add_edge u v =
        let cur = Option.value (Hashtbl.find_opt adj u) ~default:[] in
        Hashtbl.replace adj u (v :: cur)
    in
    let vars_of (lhs, expr) =
        match expr with
        | At _ -> [ lhs ]
        | Offset (_, _, src) -> [ lhs; src ]
        | Between (a, b) -> [ lhs; a; b ]
    in

    instructions
    |> List.iter (fun instr ->
      let vs = vars_of instr in
      vs
      |> List.iter (fun u ->
        vs |> List.iter (fun v -> if u <> v then add_edge u v) ) );

    let visited = Hashtbl.create 256 in
    let q = Queue.create () in
    Hashtbl.add visited target ();
    Queue.add target q;
    while not (Queue.is_empty q) do
      let u = Queue.pop q in
      Option.value (Hashtbl.find_opt adj u) ~default:[]
      |> List.iter (fun v ->
        if not (Hashtbl.mem visited v) then begin
          Hashtbl.add visited v ();
          Queue.add v q
        end )
    done;

    (* 2. 給連通分量內的變數編號 0 .. n-1，並建立增廣矩陣 [A | bx | by] *)
    let var_id = Hashtbl.create 256 in
    let next_id = ref 0 in
    visited
    |> Hashtbl.iter (fun v () ->
      Hashtbl.add var_id v !next_id;
      incr next_id );
    let n = !next_id in

    let comp_instrs =
        List.filter (fun (lhs, _) -> Hashtbl.mem visited lhs) instructions
    in
    let m = List.length comp_instrs in
    let mat = Array.make_matrix m (n + 2) 0.0 in
    List.iteri
      (fun row (lhs, expr) ->
         let i = Hashtbl.find var_id lhs in
         match expr with
         | At (x, y) ->
           mat.(row).(i) <- mat.(row).(i) +. 1.0;
           mat.(row).(n) <- float_of_int x;
           mat.(row).(n + 1) <- float_of_int y
         | Offset (dx, dy, src) ->
           let j = Hashtbl.find var_id src in
           mat.(row).(i) <- mat.(row).(i) +. 1.0;
           mat.(row).(j) <- mat.(row).(j) -. 1.0;
           mat.(row).(n) <- float_of_int dx;
           mat.(row).(n + 1) <- float_of_int dy
         | Between (a, b) ->
           let ja = Hashtbl.find var_id a in
           let jb = Hashtbl.find var_id b in
           mat.(row).(i) <- mat.(row).(i) +. 2.0;
           mat.(row).(ja) <- mat.(row).(ja) -. 1.0;
           mat.(row).(jb) <- mat.(row).(jb) -. 1.0 )
      comp_instrs;

    (* 3. Gauss-Jordan 消去法 *)
    let width = n + 2 in
    let pivot_row = ref 0 in
    let pivot_of_col = Array.make n (-1) in
    for col = 0 to n - 1 do
      if !pivot_row < m then begin
        let best = find_pivot_row mat m !pivot_row col in
        if abs_float mat.(best).(col) > 1e-9 then begin
          swap_rows mat !pivot_row best;
          normalize_row mat !pivot_row col width;
          eliminate_other_rows mat m !pivot_row col width;

          pivot_of_col.(col) <- !pivot_row;
          incr pivot_row
        end
      end
    done;

    let tid = Hashtbl.find var_id target in
    let r = pivot_of_col.(tid) in
    if r = -1 then
      None
    else
      Some
        ( int_of_float (Float.round mat.(r).(n)),
          int_of_float (Float.round mat.(r).(n + 1)) )
;;

let read_all_lines ic =
    let rec loop acc =
        match In_channel.input_line ic with
        | Some line -> loop (line :: acc)
        | None -> List.rev acc
    in
    loop []
;;

let lines = Sys.argv.(1) |> File.read_list_of_line Fun.id

let instructions = parse_all lines

let () =
    match solve_gaussian instructions "X" with
    | Some (x, y) -> Printf.printf "%d,%d\n" x y
    | None -> failwith "Could not determine coordinates of X"
;;
