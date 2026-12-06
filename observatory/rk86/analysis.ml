type record =
  | Field of Raster.frame
  | Dma_row of Dma_feed.row
  | Field_check of Dma_feed.report
  | Vram_write of Vram.write
  | Monitor of Monitor.out

type t = { raster : Raster.t; feed : Dma_feed.t; vram : Vram.t; monitor : Monitor.t }

let init ?ram () =
  {
    raster = Raster.init;
    feed = Dma_feed.init;
    vram = Vram.init ?ram ();
    monitor = Monitor.init ?ram ();
  }

let rows = List.map (fun r -> Dma_row r)
let monitored = List.map (fun o -> Monitor o)

let step t e =
  let feed, fed = Dma_feed.step t.feed e in
  let vram, written = Vram.step t.vram e in
  let monitor, did = Monitor.step t.monitor e in
  let raster, frames = Raster.step t.raster e in
  let feed, fields =
    List.fold_left
      (fun (feed, out) (f : Raster.frame) ->
        if f.complete then
          let feed, report = Dma_feed.compare feed f in
          (feed, out @ [ Field f; Field_check report ])
        else (feed, out @ [ Field f ]))
      (feed, []) frames
  in
  ( { raster; feed; vram; monitor },
    List.map (fun w -> Vram_write w) written @ monitored did @ rows fed @ fields )

let finish t =
  let feed, fed = Dma_feed.finish t.feed in
  let monitor, did = Monitor.finish t.monitor in
  ({ t with feed; monitor }, monitored did @ rows fed)

let vram t = t.vram
let monitor t = t.monitor
let dma_feed t = t.feed

let records ?ram events =
  (* a [None] after the last event finishes the models *)
  let ending = Seq.append (Seq.map Option.some events) (Seq.return None) in
  Seq.scan
    (fun (t, _) -> function Some e -> step t e | None -> finish t)
    (init ?ram (), [])
    ending
  |> Seq.concat_map (fun (_, l) -> List.to_seq l)
