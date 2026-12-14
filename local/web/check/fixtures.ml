module Sha256 = I8080_core.Sha256

(* lengths on both sides of the padding's block boundary, and a feed in pieces *)
let sha256 () =
  List.iter
    (fun s -> Printf.printf "sha256 %d %s\n" (String.length s) (Sha256.hex s))
    [
      "";
      "abc";
      String.make 55 'a';
      String.make 56 'a';
      String.make 64 'a';
      String.init 1000 (fun i -> Char.chr (i land 0xff));
    ];
  let t = Sha256.init () in
  let bytes = Bytes.init 300 (fun i -> Char.chr (255 - (i land 0xff))) in
  List.iter (fun (off, len) -> Sha256.feed t bytes off len) [ (0, 1); (1, 62); (63, 2); (65, 235) ];
  Printf.printf "sha256 pieces %s\n" (Sha256.finish t)

let run () = sha256 ()
