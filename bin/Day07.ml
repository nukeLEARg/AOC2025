open Core
open Advent

let parse_splitters (splitters : (int * int) list) : int list list =
  let rec aux row rest (sublist : int list) acc : int list list =
    match rest with
    | (y, x) :: rest when row = y -> aux row rest (x :: sublist) acc
    | (y, x) :: rest -> aux y rest (x :: []) (List.rev sublist :: acc)
    | _ -> List.rev (List.rev sublist :: acc)
  in
  aux 2 splitters [] []
;;

let sim_splits_eff (splitters : int list) (beams : (int, int) Hashtbl.t) =
  let newbeams : (int, int) Hashtbl.t = Hashtbl.create (module Int) in
  let acc = ref 0 in
  let acc2 = ref 0 in
  Hashtbl.iteri beams ~f:(fun ~key:beam ~data:count ->
    if List.mem splitters beam ~equal:Int.equal
    then (
      acc := !acc + 1;
      acc2 := !acc2 + count;
      Hashtbl.update newbeams (beam + 1) ~f:(function
        | None -> count
        | Some c -> c + count);
      Hashtbl.update newbeams (beam - 1) ~f:(function
        | None -> count
        | Some c -> c + count))
    else
      Hashtbl.update newbeams beam ~f:(function
        | None -> count
        | Some c -> c + count));
  newbeams, !acc, !acc2
;;

let full_sim (splitters : int list list) (start : int) : int * int =
  let startbeams : (int, int) Hashtbl.t = Hashtbl.create (module Int) in
  Hashtbl.add_exn startbeams ~key:start ~data:1;
  let rec aux (rest : int list list) (beams : (int, int) Hashtbl.t) acc acc2 =
    match rest with
    | splitters :: rest ->
      let newbeams, count, count2 = sim_splits_eff splitters beams in
      aux rest newbeams (acc + count) (acc2 + count2)
    | _ -> acc, acc2
  in
  aux splitters startbeams 0 1
;;

let () =
  let lines = read_lines "./inputs/d07/bot.txt" in
  let _, start = find_char_coordinates 'S' lines |> List.hd_exn in
  let splitters = find_char_coordinates '^' lines |> parse_splitters in
  let res, res2 = full_sim splitters start in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
