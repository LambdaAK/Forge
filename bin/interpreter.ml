(* The interpreter alone; see also [forge run]. *)

let () =
  match Array.to_list Sys.argv with
  | _ :: file :: args -> Language.Interpret.run ~args file
  | _ ->
      prerr_endline "usage: interpreter <file.forge> [argument ...]";
      exit 2
