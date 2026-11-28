open Core
open Advent

type rectangle = (int * int) * (int * int) * int

let find_areas (points : (int * int) list) : rectangle list =
  let rec aux (rest : (int * int) list) acc : rectangle list =
    match rest with
    | (x1, y1) :: rest ->
      let areas =
        List.fold rest ~init:acc ~f:(fun acc (x2, y2) ->
          let area = (abs (x1 - x2) + 1) * (abs (y1 - y2) + 1) in
          let new_rec = (x1, y1), (x2, y2), area in
          new_rec :: acc)
      in
      aux rest areas
    | _ -> acc
  in
  aux points []
;;

let () =
  let lines =
    read_lines "./inputs/d09/test.txt"
    |> List.map ~f:(fun str ->
      match String.split str ~on:',' with
      | x :: y :: _ -> int_of_string x, int_of_string y
      | _ -> raise (Invalid_argument "bad input"))
  in
  let all_rectangles =
    find_areas lines |> List.sort ~compare:(fun (_, _, a) (_, _, b) -> Int.descending a b)
  in
  let _, _, res = List.hd_exn all_rectangles in
  let res2 = 1 in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
