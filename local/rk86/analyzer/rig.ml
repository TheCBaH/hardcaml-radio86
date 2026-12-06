(* The analyzer over a run of the machine as it goes. *)
include Rk86_live.Rig
module Analysis = Rk86_observe.Analysis

(* every record has a line that is JSON *)
let renders (r : Analysis.record) =
  match Jsont_bytesrw.decode_string Jsont.json (Rk86_observe.Render.to_json r) with
  | Ok _ -> true
  | Error _ -> false
