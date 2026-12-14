let block = 512
let padded n = (n + block - 1) / block * block

(* the sum of a header's bytes, its checksum field read as spaces *)
let checksum h =
  let sum = ref 0 in
  String.iteri (fun i c -> sum := !sum + if i >= 148 && i < 156 then 32 else Char.code c) h;
  !sum

let header name size =
  let h = Bytes.make block '\000' in
  let put at s = Bytes.blit_string s 0 h at (String.length s) in
  put 0 name;
  put 100 "0000644";
  put 108 "0000000";
  put 116 "0000000";
  put 124 (Printf.sprintf "%011o" size);
  put 136 "00000000000";
  put 156 "0";
  put 257 "ustar";
  put 263 "00";
  put 148 (Printf.sprintf "%06o\000 " (checksum (Bytes.to_string h)));
  Bytes.to_string h

let write files =
  let b = Buffer.create 4096 in
  List.iter
    (fun (name, contents) ->
      if name = "" || String.length name > 100 then invalid_arg ("Tar.write: name " ^ name);
      let n = String.length contents in
      Buffer.add_string b (header name n);
      Buffer.add_string b contents;
      Buffer.add_string b (String.make (padded n - n) '\000'))
    files;
  Buffer.add_string b (String.make (2 * block) '\000');
  Buffer.contents b

(* a string field, up to its first NUL *)
let text h at len =
  let s = String.sub h at len in
  match String.index_opt s '\000' with Some i -> String.sub s 0 i | None -> s

(* an octal field, at most [max]: an int may have 32 bits *)
let octal h at len ~max =
  let digits = String.trim (text h at len) in
  let rec go i v =
    if i = String.length digits then Some v
    else
      match digits.[i] with
      | '0' .. '7' as c ->
          let d = Char.code c - Char.code '0' in
          if v > (max - d) / 8 then None else go (i + 1) ((v * 8) + d)
      | _ -> None
  in
  if digits = "" then None else go 0 0

let read archive =
  let length = String.length archive in
  let rec go at files =
    if at + block > length then Error "truncated archive"
    else
      let h = String.sub archive at block in
      if String.for_all (( = ) '\000') h then Ok (List.rev files)
      else if String.sub h 257 5 <> "ustar" || octal h 148 8 ~max:(256 * block) <> Some (checksum h)
      then Error (Printf.sprintf "no ustar header at byte %d" at)
      else
        let name =
          match text h 345 155 with "" -> text h 0 100 | prefix -> prefix ^ "/" ^ text h 0 100
        in
        let data = at + block in
        match (h.[156], octal h 124 12 ~max:max_int) with
        | _, None -> Error (Printf.sprintf "%s: bad size" name)
        | _, Some n when n > length - data -> Error "truncated archive"
        | ('0' | '\000'), Some n -> go (data + padded n) ((name, String.sub archive data n) :: files)
        | '5', Some n -> go (data + padded n) files
        | kind, _ -> Error (Printf.sprintf "%s: not a regular file (%C)" name kind)
  in
  go 0 []
