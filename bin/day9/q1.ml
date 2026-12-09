open Lib

type dir =
  | Up
  | Down
  | Left
  | Right

type shape =
  | V (* | : 上下 *)
  | H (* - : 左右 *)
  | F (* F : 下右 *)
  | Seven (* 7 : 下左 *)
  | L (* L : 上右 *)
  | J (* J : 上左 *)

type cell =
  | Obstruction (* # *)
  | Damaged (* . *)
  | Trace of shape

type edge_state =
  | Must
  | Cannot
  | Unknown

let all_dirs = [ Up; Down; Left; Right ]

let opposite = function
  | Up -> Down
  | Down -> Up
  | Left -> Right
  | Right -> Left
;;

let step r c = function
  | Up -> (r - 1, c)
  | Down -> (r + 1, c)
  | Left -> (r, c - 1)
  | Right -> (r, c + 1)
;;

(* 某種形狀有沒有朝 dir 方向開口 *)
let connects shape dir =
    match (shape, dir) with
    | (V, (Up | Down))
    | (H, (Left | Right))
    | (F, (Down | Right))
    | (Seven, (Down | Left))
    | (L, (Up | Right))
    | (J, (Up | Left)) -> true
    | _ -> false
;;

(* 因為 all_dirs 順序固定為 Up -> Down -> Left -> Right，
   取出的兩個方向也一定照這個順序排列 *)
let shape_of_dirs = function
  | [ Up; Down ] -> V
  | [ Left; Right ] -> H
  | [ Down; Right ] -> F
  | [ Down; Left ] -> Seven
  | [ Up; Right ] -> L
  | [ Up; Left ] -> J
  | _ -> invalid_arg "shape_of_dirs: expected 2 ordered directions"
;;

let base_time = function
  | V -> 2
  | H -> 3
  | F -> 5
  | Seven -> 7
  | L -> 11
  | J -> 13
;;

let parse_cell = function
  | '#' -> Obstruction
  | '.' -> Damaged
  | '|' -> Trace V
  | '-' -> Trace H
  | 'F' -> Trace F
  | '7' -> Trace Seven
  | 'L' -> Trace L
  | 'J' -> Trace J
  | ch -> invalid_arg (Printf.sprintf "unknown tile: %c" ch)
;;

let parse_grid lines =
    lines
    |> Array.of_list
    |> Array.map (fun line ->
      Array.init (String.length line) (fun c -> parse_cell line.[c]) )
;;

let check_dir grid r c dir =
    let h = Array.length grid in
    let w = Array.length grid.(0) in
    let (nr, nc) = step r c dir in
    if nr < 0 || nr >= h || nc < 0 || nc >= w then
      Cannot
    else (
      match grid.(nr).(nc) with
      | Obstruction -> Cannot
      | Damaged -> Unknown
      | Trace s ->
        if connects s (opposite dir) then
          Must
        else
          Cannot
    )
;;

let try_deduce grid r c =
    let states = List.map (fun d -> (d, check_dir grid r c d)) all_dirs in
    let must_dirs =
        List.filter_map
          (fun (d, s) ->
             if s = Must then
               Some d
             else
               None )
          states
    in
    if List.length must_dirs = 2 then
      Some (shape_of_dirs must_dirs)
    else (
      let possible_dirs =
          List.filter_map
            (fun (d, s) ->
               if s <> Cannot then
                 Some d
               else
                 None )
            states
      in
      if List.length possible_dirs = 2 then
        Some (shape_of_dirs possible_dirs)
      else
        None
    )
;;

let propagate_fast grid =
    let h = Array.length grid in
    let w = Array.length grid.(0) in
    let q = Queue.create () in
    for r = 0 to h - 1 do
      for c = 0 to w - 1 do
        if grid.(r).(c) = Damaged then Queue.push (r, c) q
      done
    done;
    while not (Queue.is_empty q) do
      let (r, c) = Queue.pop q in
      if grid.(r).(c) = Damaged then (
        match try_deduce grid r c with
        | Some s ->
          grid.(r).(c) <- Trace s;
          List.iter
            (fun d ->
               let (nr, nc) = step r c d in
               if
                 nr >= 0
                 && nr < h
                 && nc >= 0
                 && nc < w
                 && grid.(nr).(nc) = Damaged
               then
                 Queue.push (nr, nc) q )
            all_dirs
        | None -> ()
      )
    done
;;

let total_print_time grid =
    let h = Array.length grid in
    let w = Array.length grid.(0) in
    let total = ref 0 in
    for r = 0 to h - 1 do
      for c = 0 to w - 1 do
        match grid.(r).(c) with
        | Trace s ->
          let factor = 1 + r + (1000 * c) in
          total := !total + (base_time s * factor)
        | Obstruction | Damaged -> ()
      done
    done;
    !total
;;

let solve lines =
    let grid = parse_grid lines in
    propagate_fast grid;
    total_print_time grid
;;

let lines = Sys.argv.(1) |> File.read_list_of_line Fun.id

let res = solve lines;;

print_endline (Int.to_string res)
