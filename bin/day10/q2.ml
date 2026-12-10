open Lib

let dirs = [| (-1, 0); (1, 0); (0, -1); (0, 1) |]

let parse_regions content =
    let lines = String.split_on_char '\n' content |> List.map String.trim in
    let rec split cur acc = function
      | [] ->
        let acc =
            if cur = [] then
              acc
            else
              Array.of_list (List.rev cur) :: acc
        in
        List.rev acc
      | "" :: rest ->
        let acc =
            if cur = [] then
              acc
            else
              Array.of_list (List.rev cur) :: acc
        in
        split [] acc rest
      | line :: rest -> split (line :: cur) acc rest
    in
    split [] [] lines
;;

(* 1. 找出這個區域所有機器人的初始座標 *)
let find_robots grid =
    let h = Array.length grid in
    let w = String.length grid.(0) in
    let acc = ref [] in
    for r = 0 to h - 1 do
      for c = 0 to w - 1 do
        if grid.(r).[c] = '@' then acc := (r, c) :: !acc
      done
    done;
    Array.of_list (List.rev !acc)
;;

(* 2. 單台機器人往 (dr, dc) 走一步；撞牆 '#' 或出界就留在原地 *)
let step_one grid (r, c) (dr, dc) =
    let h = Array.length grid in
    let w = String.length grid.(0) in
    let nr = r + dr in
    let nc = c + dc in
    if nr >= 0 && nr < h && nc >= 0 && nc < w && grid.(nr).[nc] <> '#' then
      (nr, nc)
    else
      (r, c)
;;

(* 3. 廣播同一個方向給所有機器人，回傳新的狀態陣列 *)
let step_all grid state dir = Array.map (fun pos -> step_one grid pos dir) state

(* 4. 檢查是否所有機器人都同時站在 'S' 上 *)
let is_goal grid state = Array.for_all (fun (r, c) -> grid.(r).[c] = 'S') state

let dist_from_shelters grid =
    let h = Array.length grid in
    let w = String.length grid.(0) in

    let dist = Array.make_matrix h w (-1) in
    let q = Queue.create () in
    for r = 0 to h - 1 do
      for c = 0 to w - 1 do
        if grid.(r).[c] = 'S' then (
          dist.(r).(c) <- 0;
          Queue.push (r, c) q
        )
      done
    done;

    while not (Queue.is_empty q) do
      let (r, c) = Queue.pop q in
      let d = dist.(r).(c) in
      Array.iter
        (fun (dr, dc) ->
           let nr = r + dr in
           let nc = c + dc in
           if
             nr >= 0
             && nr < h
             && nc >= 0
             && nc < w
             && grid.(nr).[nc] <> '#'
             && dist.(nr).(nc) = -1
           then (
             dist.(nr).(nc) <- d + 1;
             Queue.push (nr, nc) q
           ) )
        dirs
    done;
    dist
;;

(* 6. 啟發函數 h：所有機器人當中，離 'S' 最遠的那一台還差幾步 *)
let heuristic dist state =
    Array.fold_left (fun acc (r, c) -> max acc dist.(r).(c)) 0 state
;;

(* 7. 最小堆：存 (f, g, state)，f = g + h 越小越先彈出來 *)
module MinHeap = CCHeap.Make (struct
    type t = int * int * (int * int) array

    let leq (f1, g1, _) (f2, g2, _) =
        if f1 <> f2 then
          f1 <= f2
        else
          g1 <= g2
    ;;
  end)

let solve_region_astar grid =
    let init = find_robots grid in
    let dist = dist_from_shelters grid in
    let visited = Hashtbl.create 65536 in
    let h0 = heuristic dist init in
    let rec loop heap =
        match MinHeap.take heap with
        | None -> failwith "No solution found"
        | Some (heap, (_f, g, state)) ->
          if is_goal grid state then
            g
          else if Hashtbl.mem visited state then
            loop heap
          else (
            Hashtbl.add visited state ();
            let heap =
                Array.fold_left
                  (fun hp dir ->
                     let next = step_all grid state dir in
                     if Hashtbl.mem visited next then
                       hp
                     else (
                       let ng = g + 1 in
                       let nf = ng + heuristic dist next in
                       MinHeap.add hp (nf, ng, next)
                     ) )
                  heap
                  dirs
            in
            loop heap
          )
    in
    loop (MinHeap.add MinHeap.empty (h0, 0, init))
;;

let solve content =
    let regions = parse_regions content in
    List.fold_left (fun acc grid -> acc * solve_region_astar grid) 1 regions
;;

let () =
    let content = Sys.argv.(1) |> File.read_file in
    let res = solve content in
    print_endline (Int.to_string res)
;;
