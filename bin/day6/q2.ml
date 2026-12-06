open Lib

module StringSet = CCSet.Make (CCString)

let add_neighbor graph u v =
    let current_neighbors =
        match Hashtbl.find_opt graph u with
        | Some set -> set
        | None -> StringSet.empty
    in
    Hashtbl.replace graph u (StringSet.add v current_neighbors)
;;

let add_edge graph u v =
    add_neighbor graph u v;
    add_neighbor graph v u
;;

let build_graph lines =
    let graph = Hashtbl.create 1024 in
    List.iter
      (fun raw_line ->
         let line = String.trim raw_line in
         if line <> "" then (
           match String.split_on_char '-' line with
           | [ u; neighbors_str ] ->
             let u = String.trim u in
             let neighbors = String.split_on_char ',' neighbors_str in
             List.iter
               (fun v ->
                  let v = String.trim v in
                  if v <> "" then add_edge graph u v )
               neighbors
           | _ -> failwith ("格式錯誤: " ^ line)
         ) )
      lines;
    graph
;;

let build_coords graph =
    let total = Hashtbl.length graph in
    let n = int_of_float (sqrt (float_of_int total) +. 0.5) in
    let grid = Array.make_matrix n n "" in
    let visited = Hashtbl.create total in

    let mark r c node =
        grid.(r).(c) <- node;
        Hashtbl.replace visited node ()
    in

    let corner = ref "" in
    Hashtbl.iter
      (fun node nbs -> if StringSet.cardinal nbs = 2 then corner := node)
      graph;
    let c00 = !corner in
    mark 0 0 c00;

    let first_right = StringSet.choose (Hashtbl.find graph c00) in
    mark 0 1 first_right;

    for c = 1 to n - 2 do
      let curr = grid.(0).(c) in
      let nbs = StringSet.elements (Hashtbl.find graph curr) in
      let next_right =
          List.find
            (fun nb ->
               (not (Hashtbl.mem visited nb))
               && StringSet.cardinal (Hashtbl.find graph nb) < 4 )
            nbs
      in
      mark 0 (c + 1) next_right
    done;

    for r = 1 to n - 1 do
      for c = 0 to n - 1 do
        let above = grid.(r - 1).(c) in
        let nbs = StringSet.elements (Hashtbl.find graph above) in
        let below = List.find (fun nb -> not (Hashtbl.mem visited nb)) nbs in
        mark r c below
      done
    done;

    let coords = Hashtbl.create total in
    for r = 0 to n - 1 do
      for c = 0 to n - 1 do
        Hashtbl.replace coords grid.(r).(c) (r, c)
      done
    done;

    coords
;;

let orientations =
    [ (fun (r, c) -> (r, c));
      (fun (r, c) -> (r, -c));
      (fun (r, c) -> (-r, c));
      (fun (r, c) -> (-r, -c));
      (fun (r, c) -> (c, r));
      (fun (r, c) -> (c, -r));
      (fun (r, c) -> (-c, r));
      (fun (r, c) -> (-c, -r))
    ]
;;

let find_real_coord
      coords
      (id1, (tx1, ty1))
      (id2, (tx2, ty2))
      (id3, (tx3, ty3))
      target_id
  =
    let p1 = Hashtbl.find coords id1 in
    let p2 = Hashtbl.find coords id2 in
    let p3 = Hashtbl.find coords id3 in
    let transform =
        List.find
          (fun f ->
             let (x1, y1) = f p1 in
             let dx = tx1 - x1 in
             let dy = ty1 - y1 in
             let (x2, y2) = f p2 in
             let (x3, y3) = f p3 in
             x2 + dx = tx2 && y2 + dy = ty2 && x3 + dx = tx3 && y3 + dy = ty3 )
          orientations
    in
    let (x1, y1) = transform p1 in
    let dx = tx1 - x1 in
    let dy = ty1 - y1 in
    let (xt, yt) = transform (Hashtbl.find coords target_id) in
    (xt + dx, yt + dy)
;;

let lines = Sys.argv.(1) |> File.read_list_of_line CCFun.id

let graph = build_graph lines

let coords = build_coords graph

let (x, y) =
    find_real_coord
      coords
      ("1", (47, 30))
      ("2", (29, 59))
      ("3", (56, 35))
      "2026"
;;

Printf.printf "%d,%d\n" x y
