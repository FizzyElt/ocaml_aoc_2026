open Lib

type dir =
  | Up
  | Down
  | Left
  | Right

type shape =
  | V (* | *)
  | H (* - *)
  | F (* F *)
  | Seven (* 7 *)
  | L (* L *)
  | J (* J *)

type edge_state =
  | Unknown
  | Must
  | Cannot

let all_dirs = [ Up; Down; Left; Right ]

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

let char_of_shape = function
  | V -> '|'
  | H -> '-'
  | F -> 'F'
  | Seven -> '7'
  | L -> 'L'
  | J -> 'J'
;;

module Dsu = struct
  type t =
    { parent : int array;
      size : int array
    }

  let create n = { parent = Array.init n Fun.id; size = Array.make n 1 }

  let rec find t x =
      if t.parent.(x) = x then
        x
      else begin
        let r = find t t.parent.(x) in
        t.parent.(x) <- r;
        r
      end
  ;;

  (* 回傳 true 代表合併了兩個不同分量；false 代表原本就在同一分量 *)
  let union t a b =
      let ra = find t a in
      let rb = find t b in
      if ra = rb then
        false
      else begin
        if t.size.(ra) < t.size.(rb) then begin
          t.parent.(ra) <- rb;
          t.size.(rb) <- t.size.(rb) + t.size.(ra)
        end else begin
          t.parent.(rb) <- ra;
          t.size.(ra) <- t.size.(ra) + t.size.(rb)
        end;
        true
      end
  ;;

  let comp_size t x = t.size.(find t x)
end

type board =
  { h : int;
    w : int;
    is_wall : bool array array; (* 不可變，clone 時直接共享 *)
    total_traces : int; (* 盤面上非 '#' 的總格數 *)
    h_edge : edge_state array array;
    v_edge : edge_state array array
  }

let clone b =
    { b with
      h_edge = Array.map Array.copy b.h_edge;
      v_edge = Array.map Array.copy b.v_edge
    }
;;

let get_edge b r c = function
  | Up ->
    if r = 0 then
      Cannot
    else
      b.v_edge.(r - 1).(c)
  | Down ->
    if r = b.h - 1 then
      Cannot
    else
      b.v_edge.(r).(c)
  | Left ->
    if c = 0 then
      Cannot
    else
      b.h_edge.(r).(c - 1)
  | Right ->
    if c = b.w - 1 then
      Cannot
    else
      b.h_edge.(r).(c)
;;

let set_edge board r c dir st =
    let apply arr i j =
        match (arr.(i).(j), st) with
        | (cur, target) when cur = target -> Ok false
        | (Unknown, target) ->
          arr.(i).(j) <- target;
          Ok true
        | _ -> Error ()
    in
    match dir with
    | Up ->
      if r = 0 then
        if st = Must then
          Error ()
        else
          Ok false
      else
        apply board.v_edge (r - 1) c
    | Down ->
      if r = board.h - 1 then
        if st = Must then
          Error ()
        else
          Ok false
      else
        apply board.v_edge r c
    | Left ->
      if c = 0 then
        if st = Must then
          Error ()
        else
          Ok false
      else
        apply board.h_edge r (c - 1)
    | Right ->
      if c = board.w - 1 then
        if st = Must then
          Error ()
        else
          Ok false
      else
        apply board.h_edge r c
;;

let parse_shape_opt = function
  | '|' -> Some V
  | '-' -> Some H
  | 'F' -> Some F
  | '7' -> Some Seven
  | 'L' -> Some L
  | 'J' -> Some J
  | _ -> None
;;

let init_board lines =
    let rows = Array.of_list lines in
    let h = Array.length rows in
    let w = String.length rows.(0) in
    let is_wall =
        Array.init h (fun r -> Array.init w (fun c -> rows.(r).[c] = '#'))
    in
    let total_traces = ref 0 in
    for r = 0 to h - 1 do
      for c = 0 to w - 1 do
        if not is_wall.(r).(c) then incr total_traces
      done
    done;
    let board =
        { h;
          w;
          is_wall;
          total_traces = !total_traces;
          h_edge = Array.make_matrix h (max 0 (w - 1)) Unknown;
          v_edge = Array.make_matrix (max 0 (h - 1)) w Unknown
        }
    in
    let must_ok = function
      | Ok _ -> ()
      | Error () -> invalid_arg "init_board: inconsistent puzzle input"
    in
    for r = 0 to h - 1 do
      for c = 0 to w - 1 do
        let ch = rows.(r).[c] in
        if ch = '#' then
          List.iter
            (fun dir -> must_ok (set_edge board r c dir Cannot))
            all_dirs
        else (
          match parse_shape_opt ch with
          | Some s ->
            List.iter
              (fun dir ->
                 let st =
                     if connects s dir then
                       Must
                     else
                       Cannot
                 in
                 must_ok (set_edge board r c dir st) )
              all_dirs
          | None -> () (* '.' 保持 Unknown *)
        )
      done
    done;
    board
;;

exception Contradiction

let propagate board =
    let id r c = (r * board.w) + c in
    let assign changed r c dir st =
        match set_edge board r c dir st with
        | Ok true -> changed := true
        | Ok false -> ()
        | Error () -> raise Contradiction
    in
    let rec loop () =
        let changed = ref false in

        for r = 0 to board.h - 1 do
          for c = 0 to board.w - 1 do
            if not board.is_wall.(r).(c) then begin
              let must = ref 0 in
              let unk = ref [] in
              List.iter
                (fun dir ->
                   match get_edge board r c dir with
                   | Must -> incr must
                   | Unknown -> unk := dir :: !unk
                   | Cannot -> () )
                all_dirs;
              let n_unk = List.length !unk in
              if !must > 2 || !must + n_unk < 2 then
                raise Contradiction
              else if !must = 2 && n_unk > 0 then
                List.iter (fun dir -> assign changed r c dir Cannot) !unk
              else if !must + n_unk = 2 && n_unk > 0 then
                List.iter (fun dir -> assign changed r c dir Must) !unk
            end
          done
        done;

        let dsu = Dsu.create (board.h * board.w) in
        let add_must u v =
            if not (Dsu.union dsu u v) then
              if Dsu.comp_size dsu u < board.total_traces then
                raise Contradiction
        in
        for r = 0 to board.h - 1 do
          for c = 0 to board.w - 2 do
            if board.h_edge.(r).(c) = Must then add_must (id r c) (id r (c + 1))
          done
        done;
        for r = 0 to board.h - 2 do
          for c = 0 to board.w - 1 do
            if board.v_edge.(r).(c) = Must then add_must (id r c) (id (r + 1) c)
          done
        done;

        for r = 0 to board.h - 1 do
          for c = 0 to board.w - 2 do
            if board.h_edge.(r).(c) = Unknown then begin
              let u = id r c
              and v = id r (c + 1) in
              if
                Dsu.find dsu u = Dsu.find dsu v
                && Dsu.comp_size dsu u < board.total_traces
              then
                assign changed r c Right Cannot
            end
          done
        done;

        for r = 0 to board.h - 2 do
          for c = 0 to board.w - 1 do
            if board.v_edge.(r).(c) = Unknown then begin
              let u = id r c
              and v = id (r + 1) c in
              if
                Dsu.find dsu u = Dsu.find dsu v
                && Dsu.comp_size dsu u < board.total_traces
              then
                assign changed r c Down Cannot
            end
          done
        done;

        if !changed then loop ()
    in
    try
      loop ();
      true
    with
    | Contradiction -> false
;;

let find_unknown_edge b =
    let res = ref None in
    let r = ref 0 in
    while !res = None && !r < b.h do
      let c = ref 0 in
      while !res = None && !c < b.w - 1 do
        if b.h_edge.(!r).(!c) = Unknown then res := Some (!r, !c, Right);
        incr c
      done;
      incr r
    done;
    let r = ref 0 in
    while !res = None && !r < b.h - 1 do
      let c = ref 0 in
      while !res = None && !c < b.w do
        if b.v_edge.(!r).(!c) = Unknown then res := Some (!r, !c, Down);
        incr c
      done;
      incr r
    done;
    !res
;;

let rec search b =
    if not (propagate b) then
      None
    else (
      match find_unknown_edge b with
      | None -> Some b
      | Some (r, c, dir) ->
        let try_branch st =
            let b' = clone b in
            match set_edge b' r c dir st with
            | Ok _ -> search b'
            | Error () -> None
        in
        ( match try_branch Must with
          | Some sol -> Some sol
          | None -> try_branch Cannot )
    )
;;

let total_print_time b =
    let total = ref 0 in
    for r = 0 to b.h - 1 do
      for c = 0 to b.w - 1 do
        if not b.is_wall.(r).(c) then begin
          let must_dirs =
              List.filter (fun d -> get_edge b r c d = Must) all_dirs
          in
          let s = shape_of_dirs must_dirs in
          let factor = 1 + r + (1000 * c) in
          total := !total + (base_time s * factor)
        end
      done
    done;
    !total
;;

let solve_part2 lines =
    let b = init_board lines in
    match search b with
    | Some sol -> total_print_time sol
    | None -> failwith "No valid single loop found"
;;

let lines = Sys.argv.(1) |> File.read_list_of_line Fun.id

let res = solve_part2 lines;;

print_endline (Int.to_string res)
