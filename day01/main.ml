open Aoc

let part1 _input = "TODO"
let part2 _input = "TODO"

let () =
  let path =
    match Array.to_list Sys.argv with
    | [ _ ] -> "day01/input.txt"
    | [ _; path ] -> path
    | _ ->
      prerr_endline "Usage: dune exec day01/main.exe -- [input-file]";
      exit 2
  in
  let input =
    try Utils.raw_lines path with
    | Sys_error message ->
      prerr_endline message;
      exit 1
  in
  Printf.printf "Part 1: %s\nPart 2: %s\n" (part1 input) (part2 input)
;;
