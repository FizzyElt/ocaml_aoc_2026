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

let bfs_to_shelter grid (sr, sc) =
    let h = Array.length grid in
    let w = String.length grid.(0) in
    let dist = Array.make_matrix h w (-1) in
    let q = Queue.create () in
    dist.(sr).(sc) <- 0;
    Queue.push (sr, sc) q;
    let rec loop () =
        if Queue.is_empty q then
          failwith "No reachable shelter"
        else (
          let (r, c) = Queue.pop q in
          let d = dist.(r).(c) in
          if grid.(r).[c] = 'S' then
            d
          else (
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
              dirs;
            loop ()
          )
        )
    in
    loop ()
;;

let solve_region grid =
    let h = Array.length grid in
    let w = String.length grid.(0) in
    let total = ref 0 in
    for r = 0 to h - 1 do
      for c = 0 to w - 1 do
        if grid.(r).[c] = '@' then
          total := !total + bfs_to_shelter grid (r, c)
      done
    done;
    !total
;;

let solve content =
    let regions = parse_regions content in
    List.fold_left (fun acc grid -> acc * solve_region grid) 1 regions
;;

let () =
    let content = Sys.argv.(1) |> File.read_file in
    let res = solve content in
    print_endline (Int.to_string res)
;;
