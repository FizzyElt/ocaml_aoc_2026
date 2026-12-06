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
         let line = CCString.trim raw_line in
         if line <> "" then (
           match CCString.split_on_char '-' line with
           | [ u; neighbor_str ] -> begin
             let u = CCString.trim u in
             let neighbors = CCString.split_on_char ',' neighbor_str in
             List.iter
               (fun v ->
                  let v = CCString.trim v in
                  if v <> "" then add_edge graph u v )
               neighbors
             end
           | _ -> failwith ("無法解析的格式: " ^ line)
         ) )
      lines;
    graph
;;

let find_center graph =
    let queue = Queue.create () in
    let visited = Hashtbl.create (Hashtbl.length graph) in

    Hashtbl.iter
      (fun node neighbors ->
         if StringSet.cardinal neighbors < 4 then begin
           Queue.push node queue;
           Hashtbl.replace visited node ()
         end )
      graph;

    let last_node = ref "" in
    while not (Queue.is_empty queue) do
      let curr = Queue.pop queue in
      last_node := curr;
      match Hashtbl.find_opt graph curr with
      | None -> ()
      | Some neighbors ->
        StringSet.iter
          (fun nb ->
             if not (Hashtbl.mem visited nb) then begin
               Hashtbl.replace visited nb ();
               Queue.push nb queue
             end )
          neighbors
    done;

    !last_node
;;

let lines = Sys.argv.(1) |> File.read_list_of_line CCFun.id

let graph = build_graph lines

let center = find_center graph;;

print_endline center
