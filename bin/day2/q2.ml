open Lib

let color_count = 6

let color_index = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> invalid_arg "unknown color"
;;

let steps_to_color ~current ~next =
    if next = current then
      color_count
    else
      (next - current + color_count) mod color_count
;;

let count_colors colors =
    let counts = Array.make color_count 0 in
    CCList.iter (fun color -> counts.(color) <- counts.(color) + 1) colors;
    CCArray.mapi (fun color count -> (color, count)) counts
;;

let find_farthest_color ~current counts =
    CCArray.fold
      (fun farthest (color, count) ->
         if count = 0 then
           farthest
         else (
           match farthest with
           | Some (farthest_color, _) ->
             if
               steps_to_color ~current ~next:color
               > steps_to_color ~current ~next:farthest_color
             then
               Some (color, count)
             else
               farthest
           | None -> Some (color, count)
         ) )
      None
      counts
;;

let order_color_groups counts =
    let reversed_groups = ref [] in
    let current_color = ref (color_index 'r') in
    for _ = 1 to CCArray.length counts do
      match find_farthest_color ~current:!current_color counts with
      | Some (color, count) ->
        reversed_groups := (color, count) :: !reversed_groups;
        current_color := color;
        counts.(color) <- (color, 0)
      | None -> ()
    done;
    !reversed_groups
;;

let total_steps reversed_groups =
    let (_, total) =
        CCList.fold_right
          (fun (next_color, count) (current_color, total) ->
             if count = 0 then
               (current_color, total)
             else (
               let steps =
                   steps_to_color ~current:current_color ~next:next_color
               in
               (next_color, total + steps + ((count - 1) * color_count))
             ) )
          reversed_groups
          (color_index 'r', 0)
    in
    total
;;

let () =
    let reversed_groups =
        Sys.argv.(1)
        |> File.read_file
        |> CCString.to_list
        |> CCList.map color_index
        |> count_colors
        |> order_color_groups
    in
    reversed_groups
    |> CCList.map (fun (color, count) -> Printf.sprintf "(%d, %d)" color count)
    |> CCString.concat ", "
    |> print_endline;
    print_int (total_steps reversed_groups)
;;
