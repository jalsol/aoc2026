open Core
open Aoc

let solve ~program ~pattern =
  let size = String.length pattern in
  List.fold_left program ~init:(0, 0) ~f:(fun (pos, sum) c ->
    let next = String.index_exn pattern c in
    let steps = (next - pos + size) mod size in
    let steps = if steps = 0 then size else steps in
    next, sum + steps)
  |> Tuple2.get2
;;

let program =
  Utils.raw_input ~path:"day02/input.txt"
  |> String.rstrip ~drop:(Char.equal '\n')
  |> String.to_list
;;

let pattern = "roygbv"
let part1 = solve ~program ~pattern

let maximize ~program ~pattern =
  let start = pattern.[0] in
  let at_start, rest = List.partition_tf program ~f:(Char.equal start) in
  let rest =
    List.sort rest ~compare:(fun a b ->
      Int.compare (String.index_exn pattern b) (String.index_exn pattern a))
  in
  solve ~program:(at_start @ rest) ~pattern
;;

let part2 = maximize ~program ~pattern

let () =
  printf "%d\n" part1;
  printf "%d\n" part2
;;
