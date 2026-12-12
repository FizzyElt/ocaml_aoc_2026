open Lib

(* ========================================================================= *)
(* 資料型別定義                                                               *)
(* ========================================================================= *)

(* 房間外邊界的四個方向：
   - N / S 以欄位 (col) 為偏移索引
   - W / E 以列位 (row) 為偏移索引 *)
type side =
  | N
  | S
  | W
  | E

type portal = side * int

module CharMap = Map.Make (Char)

module PortalMap = Map.Make (struct
  type t = portal

  let compare = Stdlib.compare
end)

(* 單一房間種類的原始定義 *)
type room_def =
  { name : char
  ; rec_grid : string array (* 遞迴模式模板 (Nr x Nr) *)
  ; mun_grid : string array (* 一般模式實體地圖 (Nm x Nm) *)
  }

(* 第 k 層房間的「外邊界入口最短路壓縮圖」：
   只保留至少能連到另一個外邊界入口的存活入口 (live portals)，死路直接剪枝。 *)
type room_summary =
  { size : int (* 此層展開後的實體邊長 *)
  ; portals : portal array (* 存活入口編號 -> (方向, 座標偏移) *)
  ; portal_id : int PortalMap.t (* (方向, 座標偏移) -> 存活入口編號 *)
  ; adj : (int * int) list array (* 房間內部各存活入口之間的最短步數 *)
  }

(* ========================================================================= *)
(* 步驟 1：輸入解析                                                           *)
(* ========================================================================= *)

let normalize_whitespace = function
  | '\t' | '\n' | '\r' -> ' '
  | c -> c
;;

let tokenize content =
    content
    |> String.map normalize_whitespace
    |> String.split_on_char ' '
    |> List.filter (fun s -> s <> "")
;;

let take_square_grid = function
  | [] -> invalid_arg "Unexpected EOF while reading room grid"
  | first :: _ as tokens ->
    let n = String.length first in
    let rec take k acc rest =
        if k = 0 then
          (Array.of_list (List.rev acc), rest)
        else
          match rest with
          | [] -> invalid_arg "Unexpected EOF while reading room grid"
          | x :: xs -> take (k - 1) (x :: acc) xs
    in
    take n [] tokens
;;

let parse_room_name tok =
    if String.length tok >= 3 && tok.[0] = '"' && tok.[2] = '"' then
      tok.[1]
    else
      invalid_arg ("Invalid room header token: " ^ tok)
;;

let parse_rooms content =
    let rec loop acc = function
      | [] -> List.rev acc
      | "Room" :: name_tok :: rest ->
        let name = parse_room_name name_tok in
        let (rec_grid, after_rec) = take_square_grid rest in
        let (mun_grid, after_mun) = take_square_grid after_rec in
        loop ({ name; rec_grid; mun_grid } :: acc) after_mun
      | tok :: _ -> invalid_arg ("Unexpected token: " ^ tok)
    in
    content |> tokenize |> loop []
;;

(* ========================================================================= *)
(* 步驟 2：圖論與壓縮工具（BFS、Dijkstra、成對最短路、死路剪枝）                  *)
(* ========================================================================= *)

let dirs = [| (-1, 0); (1, 0); (0, -1); (0, 1) |]

(* 在一般模式方格地圖上從起點做 BFS，回傳各格的最短步數（無法到達為 -1） *)
let bfs_grid grid (sr, sc) =
    let m = Array.length grid in
    let dist = Array.make_matrix m m (-1) in
    let q = Queue.create () in
    let in_bounds r c = r >= 0 && r < m && c >= 0 && c < m in
    dist.(sr).(sc) <- 0;
    Queue.push (sr, sc) q;
    while not (Queue.is_empty q) do
      let (r, c) = Queue.pop q in
      let next_d = dist.(r).(c) + 1 in
      Array.iter
        (fun (dr, dc) ->
           let (nr, nc) = (r + dr, c + dc) in
           if in_bounds nr nc && grid.(nr).[nc] = '.' && dist.(nr).(nc) = -1
           then (
             dist.(nr).(nc) <- next_d;
             Queue.push (nr, nc) q
           ) )
        dirs
    done;
    dist
;;

module PQ = Set.Make (struct
  type t = int * int (* (距離, 節點編號) *)

  let compare = Stdlib.compare
end)

(* 多源 / 單源 Dijkstra：回傳各節點到起始集合的最短距離（無法到達為 max_int） *)
let dijkstra graph sources =
    let dist = Array.make (Array.length graph) max_int in
    let pq = ref PQ.empty in
    let push u d =
        if d < dist.(u) then (
          dist.(u) <- d;
          pq := PQ.add (d, u) !pq
        )
    in
    List.iter (fun s -> push s 0) sources;
    let rec loop () =
        match PQ.min_elt_opt !pq with
        | None -> ()
        | Some ((d, u) as elt) ->
          pq := PQ.remove elt !pq;
          if d = dist.(u) then
            List.iter (fun (v, w) -> push v (d + w)) graph.(u);
          loop ()
    in
    loop ();
    dist
;;

(* 給定候選入口清單與「從起點查詢任意目標距離」的函式，算出兩兩入口之間的最短路邊 *)
let compute_pairwise_edges (items : (portal * 'a) array)
    (query_from : 'a -> 'a -> int option) : (int * int) list array =
    let k = Array.length items in
    Array.mapi
      (fun i (_, src) ->
         let dist_to = query_from src in
         List.init k Fun.id
         |> List.filter_map (fun j ->
           if j = i then
             None
           else
             Option.map (fun d -> (j, d)) (dist_to (snd items.(j))) ) )
      items
;;

(* 剪除沒有連到任何其他出口的死路入口，重新編號後封裝成 room_summary *)
let build_summary ~size raw_portals raw_edges =
    let m = Array.length raw_portals in
    let live_indices =
        List.init m Fun.id |> List.filter (fun i -> raw_edges.(i) <> [])
    in
    let old_to_new = Array.make m (-1) in
    List.iteri (fun new_id old_id -> old_to_new.(old_id) <- new_id) live_indices;
    let portals =
        live_indices |> List.map (fun i -> raw_portals.(i)) |> Array.of_list
    in
    let portal_id =
        Array.to_seqi portals
        |> Seq.fold_left
             (fun acc (id, p) -> PortalMap.add p id acc)
             PortalMap.empty
    in
    let remap_edge (j, d) =
        let v = old_to_new.(j) in
        if v <> -1 then Some (v, d) else None
    in
    let adj =
        live_indices
        |> List.map (fun i -> List.filter_map remap_edge raw_edges.(i))
        |> Array.of_list
    in
    { size; portals; portal_id; adj }
;;

(* ========================================================================= *)
(* 步驟 3：Level 0（一般模式 mundane mode）壓縮                                *)
(* ========================================================================= *)

let collect_mundane_portals grid =
    let m = Array.length grid in
    let scan_edge side coord_of =
        List.init m Fun.id
        |> List.filter_map (fun idx ->
          let (r, c) = coord_of idx in
          if grid.(r).[c] = '.' then Some ((side, idx), (r, c)) else None )
    in
    List.concat
      [ scan_edge N (fun c -> (0, c))
      ; scan_edge S (fun c -> (m - 1, c))
      ; scan_edge W (fun r -> (r, 0))
      ; scan_edge E (fun r -> (r, m - 1))
      ]
    |> Array.of_list
;;

let summarize_mundane room =
    let grid = room.mun_grid in
    let raw = collect_mundane_portals grid in
    let query_from src =
        let dist = bfs_grid grid src in
        fun (r, c) ->
          let d = dist.(r).(c) in
          if d >= 0 then Some d else None
    in
    let raw_edges = compute_pairwise_edges raw query_from in
    build_summary ~size:(Array.length grid) (Array.map fst raw) raw_edges
;;

(* ========================================================================= *)
(* 步驟 4：由第 k-1 層拼裝出第 k 層的網格圖並壓縮                               *)
(* ========================================================================= *)

let add_directed_edge graph u v w = graph.(u) <- (v, w) :: graph.(u)

let add_undirected_edge graph u v w =
    add_directed_edge graph u v w;
    add_directed_edge graph v u w
;;

(* 為 Nr x Nr 個子房間的存活入口分配連續的全域節點編號 *)
let assign_vertex_offsets grid prev =
    let n = Array.length grid in
    let base_id = Array.make_matrix n n 0 in
    let next_v = ref 0 in
    for r = 0 to n - 1 do
      for c = 0 to n - 1 do
        base_id.(r).(c) <- !next_v;
        let sub = CharMap.find grid.(r).[c] prev in
        next_v := !next_v + Array.length sub.portals
      done
    done;
    (base_id, !next_v)
;;

(* 放入每個子房間內部的壓縮最短路邊 *)
let add_internal_edges graph grid prev base_id =
    let n = Array.length grid in
    for r = 0 to n - 1 do
      for c = 0 to n - 1 do
        let sub = CharMap.find grid.(r).[c] prev in
        let base = base_id.(r).(c) in
        Array.iteri
          (fun u edges ->
             List.iter
               (fun (v, d) -> add_directed_edge graph (base + u) (base + v) d)
               edges )
          sub.adj
      done
    done
;;

(* 連接一對相鄰子房間之間對齊的邊界入口（跨牆 1 步） *)
let connect_adjacent_subrooms graph ~side_a ~side_b sub_a base_a sub_b base_b =
    Array.iteri
      (fun u (side, idx) ->
         if side = side_a then
           match PortalMap.find_opt (side_b, idx) sub_b.portal_id with
           | Some v -> add_undirected_edge graph (base_a + u) (base_b + v) 1
           | None -> () )
      sub_a.portals
;;

(* 放入所有水平 (E <-> W) 與垂直 (S <-> N) 相鄰子房間之間的跨牆邊 *)
let add_cross_edges graph grid prev base_id =
    let n = Array.length grid in
    let sub_at r c = CharMap.find grid.(r).[c] prev in
    for r = 0 to n - 1 do
      for c = 0 to n - 2 do
        connect_adjacent_subrooms graph ~side_a:E ~side_b:W (sub_at r c)
          base_id.(r).(c) (sub_at r (c + 1)) base_id.(r).(c + 1)
      done
    done;
    for r = 0 to n - 2 do
      for c = 0 to n - 1 do
        connect_adjacent_subrooms graph ~side_a:S ~side_b:N (sub_at r c)
          base_id.(r).(c) (sub_at (r + 1) c) base_id.(r + 1).(c)
      done
    done
;;

(* 收集大房間四條外邊界上的候選入口 *)
let collect_outer_portals grid prev base_id ~sub_size =
    let n = Array.length grid in
    let collect_side target_side coord_of =
        List.init n Fun.id
        |> List.concat_map (fun block_idx ->
          let (r, c) = coord_of block_idx in
          let sub = CharMap.find grid.(r).[c] prev in
          let base = base_id.(r).(c) in
          sub.portals
          |> Array.to_list
          |> List.mapi (fun u (side, idx) ->
            if side = target_side then
              Some ((target_side, (block_idx * sub_size) + idx), base + u)
            else
              None )
          |> List.filter_map Fun.id )
    in
    List.concat
      [ collect_side N (fun c -> (0, c))
      ; collect_side S (fun c -> (n - 1, c))
      ; collect_side W (fun r -> (r, 0))
      ; collect_side E (fun r -> (r, n - 1))
      ]
    |> Array.of_list
;;

(* 將一個房間的遞迴模板用上一層的壓縮圖拼成一張大圖 *)
let stitch_room_graph prev room =
    let grid = room.rec_grid in
    let n = Array.length grid in
    let sub_size = (CharMap.find grid.(0).[0] prev).size in
    let (base_id, num_v) = assign_vertex_offsets grid prev in
    let graph = Array.make num_v [] in
    add_internal_edges graph grid prev base_id;
    add_cross_edges graph grid prev base_id;
    let outer = collect_outer_portals grid prev base_id ~sub_size in
    (n * sub_size, graph, outer)
;;

let summarize_next_level prev room =
    let (new_size, graph, outer) = stitch_room_graph prev room in
    let query_from src =
        let dist = dijkstra graph [ src ] in
        fun target ->
          let d = dist.(target) in
          if d < max_int then Some d else None
    in
    let raw_edges = compute_pairwise_edges outer query_from in
    build_summary ~size:new_size (Array.map fst outer) raw_edges
;;

(* ========================================================================= *)
(* 步驟 5：由底向上迭代展開，最後對根房間 'T' 求最左列到最右列的最短步數           *)
(* ========================================================================= *)

let rec iterate n f x =
    if n <= 0 then
      x
    else
      iterate (n - 1) f (f x)
;;

let build_level_map rooms summarize =
    List.fold_left
      (fun acc r -> CharMap.add r.name (summarize r) acc)
      CharMap.empty rooms
;;

let shortest_west_to_east prev root =
    let (_, graph, outer) = stitch_room_graph prev root in
    let nodes_on target_side =
        outer
        |> Array.to_list
        |> List.filter_map (fun ((side, _), v) ->
          if side = target_side then Some v else None )
    in
    let dist = dijkstra graph (nodes_on W) in
    let best =
        List.fold_left (fun acc v -> min acc dist.(v)) max_int (nodes_on E)
    in
    if best = max_int then
      failwith "No path from leftmost column to rightmost column"
    else
      best
;;

let solve_with_expansions ~expansions content =
    let rooms = parse_rooms content in
    let level0 = build_level_map rooms summarize_mundane in
    let expand_once prev = build_level_map rooms (summarize_next_level prev) in
    let sub_level = iterate expansions expand_once level0 in
    let root = List.find (fun r -> r.name = 'T') rooms in
    shortest_west_to_east sub_level root
;;

let solve content = solve_with_expansions ~expansions:8 content

let () =
    let content = Sys.argv.(1) |> File.read_file in
    let res = solve content in
    print_endline (Int.to_string res)
;;
