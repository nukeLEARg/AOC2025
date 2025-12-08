open Core
open Core.Poly
open Advent

let net_size = ref 0

type jbox = Vec3.t * int
type jboxex = Vec3.t * int * int list

let empty_box_ex = { Vec3.x = 0.0; y = 0.0; z = 0.0 }, -1, []
let convert_pair_id x y : int = if x > y then x + (y * !net_size) else y + (x * !net_size)

let convert_id_pair id : int * int =
  let x = id / !net_size in
  let y = id mod !net_size in
  x, y
;;

let find_closest_pair (points : jbox list) (links : bool array) : jbox * jbox =
  let rec aux best_match (rest : jbox list) : (float * jbox * jbox) option =
    match rest with
    | [] | [ _ ] -> best_match
    | b1 :: rest ->
      let new_best =
        List.fold rest ~init:best_match ~f:(fun current_best b2 ->
          let p1, id1 = b1 in
          let p2, id2 = b2 in
          let d_sq = Vec3.dist_sq p1 p2 in
          match current_best with
          | (None | Some _) when links.(convert_pair_id id1 id2) -> current_best
          | None -> Some (d_sq, b1, b2)
          | Some (min_d_sq, _, _) ->
            if d_sq < min_d_sq then Some (d_sq, b1, b2) else current_best)
      in
      aux new_best rest
  in
  match aux None points with
  | Some (_, p1, p2) ->
    let _, id1 = p1 in
    let _, id2 = p2 in
    links.(convert_pair_id id1 id2) <- true;
    p1, p2
  | None -> raise (Invalid_argument "bad position data")
;;

let print_jbox (box : jbox) : unit =
  let pos, id = box in
  printf "\n";
  Vec3.print pos;
  printf ":%d" id
;;

let print_jboxex (box : jboxex) : unit =
  let pos, _, links = box in
  printf "\n";
  Vec3.print pos;
  print_int_list links
;;

let cycle_links (boxes : jbox list) (links : bool array) (stop : int) : unit =
  let rec aux (c : int) : unit =
    if c < stop
    then (
      let _ = find_closest_pair boxes links in
      aux (c + 1))
    else ()
  in
  aux 0
;;

let box_ex (boxes : jbox list) (links : bool array) : jboxex option array =
  let boxesex : jboxex option array = Array.create ~len:!net_size None in
  List.iter boxes ~f:(fun box ->
    let p, i = box in
    boxesex.(i) <- Some (p, i, []));
  Array.iteri links ~f:(fun i b ->
    if b
    then (
      let id1, id2 = convert_id_pair i in
      let p1, _, l1 =
        match boxesex.(id1) with
        | Some b -> b
        | None -> raise (Invalid_argument "kill me")
      in
      let p2, _, l2 =
        match boxesex.(id2) with
        | Some b -> b
        | None -> raise (Invalid_argument "kill me")
      in
      boxesex.(id1) <- Some (p1, id1, id2 :: l1);
      boxesex.(id2) <- Some (p2, id2, id1 :: l2)));
  boxesex
;;

let fill_networks (boxes : jboxex array) : int list list =
  let visited : bool array = Array.create ~len:!net_size false in
  let rec flood (box : jboxex) : int list =
    let _, id, links = box in
    visited.(id) <- true;
    let neighbors_list =
      List.fold links ~init:[] ~f:(fun acc nid ->
        if visited.(nid) then acc else acc @ flood boxes.(nid))
    in
    id :: neighbors_list
  in
  let rec aux (rest : jboxex list) (acc : int list list) : int list list =
    match rest with
    | b :: rest ->
      let _, id, _ = b in
      if visited.(id) then aux rest acc else aux rest (flood b :: acc)
    | _ -> acc
  in
  aux
    (Array.to_list boxes
     |> List.filter ~f:(fun b ->
       let _, id, _ = b in
       id >= 0))
    []
;;

let make_edges (boxes : jbox list) : (int * int * float) list =
  let rec aux (rest : jbox list) acc : (int * int * float) list =
    match rest with
    | b1 :: rest ->
      let p1, id1 = b1 in
      let newedges =
        List.fold rest ~init:acc ~f:(fun acc b2 ->
          let p2, id2 = b2 in
          let dist = Vec3.dist_sq p1 p2 in
          let edge = id1, id2, dist in
          edge :: acc)
      in
      aux rest newedges
    | _ -> acc
  in
  aux boxes []
;;

let process_edges (edges : (int * int * float) list) : int * int =
  let parents = Array.init !net_size ~f:(fun i -> i) in
  let rec find_leader id = if parents.(id) = id then id else find_leader parents.(id) in
  let clusters = ref !net_size in
  let rec aux (rest : (int * int * float) list) : int * int =
    let id1, id2, _ = List.hd_exn rest in
    let l1 = find_leader id1 in
    let l2 = find_leader id2 in
    let rest = List.tl_exn rest in
    if l1 = l2
    then aux rest
    else (
      parents.(l1) <- l2;
      clusters := !clusters - 1;
      if !clusters = 1 then id1, id2 else aux rest)
  in
  aux edges
;;

let find_last_con (boxes : jbox list) : jbox * jbox =
  let edges =
    make_edges boxes
    |> List.sort ~compare:(fun (_, _, a) (_, _, b) -> Float.ascending a b)
  in
  let id1, id2 = process_edges edges in
  let box1 = List.find_exn boxes ~f:(fun (_, id) -> id = id1) in
  let box2 = List.find_exn boxes ~f:(fun (_, id) -> id = id2) in
  printf "found last con between: %d, %d" id1 id2;
  print_jbox box1;
  print_jbox box2;
  box1, box2
;;

let () =
  let boxes : jbox list =
    read_lines "./inputs/d08/input.txt"
    |> List.map ~f:Vec3.parse_string
    |> List.mapi ~f:(fun i p -> p, i)
  in
  net_size := List.length boxes;
  let links = Array.create ~len:(!net_size * !net_size) false in
  cycle_links boxes links 1000;
  let pt1_networks =
    box_ex boxes links
    |> Array.map ~f:(function
      | Some box -> box
      | None -> empty_box_ex)
    |> fill_networks
    |> List.sort ~compare:(fun a b -> Int.descending (List.length a) (List.length b))
  in
  let res =
    match pt1_networks with
    | a :: b :: c :: _ -> List.length a * List.length b * List.length c
    | _ -> 1
  in
  let b1pt2, b2pt2 = find_last_con boxes in
  let pos1, _ = b1pt2 in
  let pos2, _ = b2pt2 in
  let res2 = pos1.x *. pos2.x |> int_of_float in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
