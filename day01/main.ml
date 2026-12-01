open Core
open Aoc

let input = Utils.raw_lines ~path:"day01/input.txt" |> List.map ~f:Int.of_string

let solve ~compare input =
  let counts = Int.Table.create () in
  List.iter input ~f:(Hashtbl.incr counts);
  match
    Hashtbl.to_alist counts
    |> List.map ~f:Tuple2.swap
    |> List.sort ~compare:(Tuple2.compare ~cmp1:compare ~cmp2:compare)
  with
  | (_, first) :: (_, second) :: (_, third) :: _ -> first * second * third
  | _ -> failwith "Expected at least three distinct numbers"
;;

let part1 = solve ~compare:(Fn.flip Int.compare)
let part2 = solve ~compare:Int.compare

let () =
  printf "%d\n" (part1 input);
  printf "%d\n" (part2 input)
;;
