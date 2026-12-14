type trailer = Verified of int | Absent
type t = { start : int; end_ : int; payload : string; trailer : trailer; warnings : string list }

let checksum s =
  let n = String.length s in
  if n = 0 then 0
  else begin
    let sum = ref 0 in
    for i = 0 to n - 2 do
      let c = Char.code s.[i] in
      sum := (!sum + c + (c lsl 8)) land 0xffff
    done;
    !sum land 0xff00 lor (((!sum land 0xff) + Char.code s.[n - 1]) land 0xff)
  end

let ram_end = 0x7fff
let work_area = 0x7600

let parse ?(lenient = false) tape =
  let ( let* ) = Result.bind in
  let length = String.length tape in
  let byte i = Char.code tape.[i] in
  let first = if length > 0 && byte 0 = 0xe6 then 1 else 0 in
  let* () = if length - first >= 4 then Ok () else Error "truncated header" in
  let start = (byte first lsl 8) lor byte (first + 1)
  and end_ = (byte (first + 2) lsl 8) lor byte (first + 3) in
  let* () =
    if start > end_ then Error (Printf.sprintf "start %04X is after end %04X" start end_) else Ok ()
  in
  let* () =
    if end_ > ram_end then
      Error (Printf.sprintf "range %04X-%04X is not in RAM (0000-%04X)" start end_ ram_end)
    else Ok ()
  in
  let body = first + 4 and size = end_ - start + 1 in
  let* () =
    if length - body >= size then Ok ()
    else Error (Printf.sprintf "truncated payload: %d of %d bytes" (max 0 (length - body)) size)
  in
  let payload = String.sub tape body size and rest = body + size in
  let left = length - rest in
  let zeros =
    let rec count i = if i < length && byte i = 0x00 then count (i + 1) else i - rest in
    count rest
  in
  let* trailer, rest =
    if left = 0 then Ok (Absent, rest)
    else if zeros >= 1 && left >= zeros + 3 && byte (rest + zeros) = 0xe6 then begin
      let at = rest + zeros + 1 in
      let declared = (byte at lsl 8) lor byte (at + 1) and actual = checksum payload in
      if declared = actual then Ok (Verified actual, at + 2)
      else Error (Printf.sprintf "checksum %04X, the trailer says %04X" actual declared)
    end
    else Ok (Absent, rest)
  in
  let extra = length - rest in
  let* () =
    if extra = 0 || lenient then Ok () else Error (Printf.sprintf "%d trailing bytes" extra)
  in
  let warnings =
    (if trailer = Absent then
       [
         (if extra = 0 then "no trailer: the checksum is not checked"
          else Printf.sprintf "no trailer, and %d trailing bytes ignored" extra);
       ]
     else if extra > 0 then [ Printf.sprintf "%d trailing bytes ignored" extra ]
     else [])
    @
    if end_ >= work_area then
      [
        Printf.sprintf "%04X-%04X reaches the monitor's work area and video RAM"
          (max start work_area) end_;
      ]
    else []
  in
  Ok { start; end_; payload; trailer; warnings }

let image t =
  let ram = Bytes.make Ram.words '\000' in
  Bytes.blit_string t.payload 0 ram t.start (String.length t.payload);
  Bytes.to_string ram
