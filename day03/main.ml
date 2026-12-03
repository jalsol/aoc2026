open Core
open Aoc

let solve ~row_offsets grid =
  let n = Array.length grid in
  let m = String.length grid.(0) in
  let has_tree row col = Char.equal grid.(row).[col] '#' in
  let count_from i j =
    let down = n - i - 1 in
    let right = m - j - 1 in
    row_offsets (Int.min j (down - 1))
    |> List.fold ~init:0 ~f:(fun acc dr ->
      let max_dc = Int.min right (down - dr) in
      let cnt =
        List.init max_dc ~f:(fun i -> i + 1)
        |> List.count ~f:(fun dc ->
          has_tree (i + dr) (j + dc)
          && has_tree (i + dc) (j - dr)
          && has_tree (i + dr + dc) (j + dc - dr))
      in
      acc + cnt)
  in
  List.cartesian_product (List.init n ~f:Fn.id) (List.init m ~f:Fn.id)
  |> List.fold ~init:0 ~f:(fun acc (i, j) ->
    if has_tree i j then acc + count_from i j else acc)
;;

let input = Utils.raw_lines ~path:"day03/input.txt" |> Array.of_list
let part1 = solve ~row_offsets:(fun _ -> [ 0 ]) input
let part2 = solve ~row_offsets:(fun max_dr -> List.init (max_dr + 1) ~f:Fn.id) input

let () =
  printf "%d\n" part1;
  printf "%d\n" part2
;;
