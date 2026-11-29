open Core
open Advent

type machine =
  { lights : bool list
  ; buttons : int list list
  ; joltage : int list
  }

let unorderedcombogen (buttons : int list list) : int list list list =
  List.fold buttons ~init:[ [] ] ~f:(fun acc b ->
    acc @ List.map acc ~f:(fun sub -> b :: sub))
;;

let checkcombo (m : machine) (combo : int list list) : bool =
  let comboflat = List.concat combo in
  List.for_alli m.lights ~f:(fun i l ->
    let b = List.count comboflat ~f:(fun x -> x = i) mod 2 = 1 in
    Bool.equal b l)
;;

let solvemachine (m : machine) : int list list =
  match
    unorderedcombogen m.buttons
    |> List.fold ~init:None ~f:(fun (sol : int list list option) buttons ->
      match sol with
      | Some sol when List.length sol <= List.length buttons -> Some sol
      | _ when checkcombo m buttons -> Some buttons
      | Some sol -> Some sol
      | _ -> None)
  with
  | Some x -> x
  | None -> failwith "kms"
;;

let parsemachine (line : string) : machine =
  let p1 = String.index_exn line ']' in
  let p2 = String.index_exn line '{' in
  let lights =
    String.to_list (String.slice line 1 p1) |> List.map ~f:(fun c -> Char.equal c '#')
  in
  let buttons =
    String.slice line (p1 + 2) p2
    |> String.strip
    |> String.split ~on:' '
    |> List.map ~f:(fun s ->
      String.slice s 1 (-1) |> String.split ~on:',' |> List.map ~f:Int.of_string)
  in
  let joltage =
    String.slice line (p2 + 1) (String.length line - 1)
    |> String.split ~on:','
    |> List.map ~f:Int.of_string
  in
  let x : machine = { lights; buttons; joltage } in
  x
;;

let printmachine (m : machine) : unit =
  printf "\nLights: [";
  List.iter m.lights ~f:(fun b -> if b then printf "#" else printf ".");
  printf "] Buttons: ";
  printf
    "%s"
    (List.map m.buttons ~f:(fun l ->
       sprintf "(%s)" (List.map l ~f:Int.to_string |> String.concat ~sep:","))
     |> String.concat ~sep:", ");
  printf " Joltage: {";
  printf "%s" (List.map m.joltage ~f:Int.to_string |> String.concat ~sep:",");
  printf "} \n%!"
;;

let () =
  let machines = read_lines "./inputs/d10/bot.txt" |> List.map ~f:parsemachine in
  let solutions = List.map machines ~f:solvemachine in
  let res = List.fold solutions ~init:0 ~f:(fun acc s -> acc + List.length s) in
  let res2 = 1 in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
