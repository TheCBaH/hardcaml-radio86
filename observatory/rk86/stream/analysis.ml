type record =
  | Field of Raster.frame
  | Dma_row of Dma_feed.row
  | Field_check of Dma_feed.report
  | Vram_write of Vram.write
  | Monitor of Monitor.out
  | Keyboard of Keyboard_model.out
  | Bus_owner of Bus_owner.out

type t = {
  raster : Raster.t;
  feed : Dma_feed.t;
  vram : Vram.t;
  monitor : Monitor.t;
  keyboard : Keyboard_model.t;
  bus : Bus_owner.t;
}

let init ?ram () =
  {
    raster = Raster.init;
    feed = Dma_feed.init;
    vram = Vram.init ?ram ();
    monitor = Monitor.init ?ram ();
    keyboard = Keyboard_model.init;
    bus = Bus_owner.init;
  }

let rows = List.map (fun r -> Dma_row r)
let monitored = List.map (fun o -> Monitor o)
let typed = List.map (fun o -> Keyboard o)
let owned = List.map (fun o -> Bus_owner o)

let step t e =
  let feed, fed = Dma_feed.step t.feed e in
  let vram, written = Vram.step t.vram e in
  let monitor, did = Monitor.step t.monitor e in
  let keyboard, keys = Keyboard_model.step t.keyboard e in
  let bus, held = Bus_owner.step t.bus e in
  let raster, frames = Raster.step t.raster e in
  let feed, fields =
    List.fold_left
      (fun (feed, out) (f : Raster.frame) ->
        if f.complete then
          let covered = Dma_feed.covers feed f in
          let feed, report = Dma_feed.compare feed f in
          (feed, out @ (Field f :: (if covered then [ Field_check report ] else [])))
        else (feed, out @ [ Field f ]))
      (feed, []) frames
  in
  ( { raster; feed; vram; monitor; keyboard; bus },
    List.map (fun w -> Vram_write w) written
    @ monitored did @ typed keys @ owned held @ rows fed @ fields )

let scan t s = { t with raster = fst (Raster.step t.raster (Crtc (Scan s))) }
let settled t = Dma_feed.settled t.feed && Bus_owner.settled t.bus

let finish t =
  let feed, fed = Dma_feed.finish t.feed in
  let monitor, did = Monitor.finish t.monitor in
  let keyboard, keys = Keyboard_model.finish t.keyboard in
  let bus, held = Bus_owner.finish t.bus in
  ({ t with feed; monitor; keyboard; bus }, monitored did @ typed keys @ owned held @ rows fed)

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

let rebase t ~ram = { t with vram = Vram.init ~ram (); monitor = Monitor.init ~ram () }
let retier t ~ram = { (rebase t ~ram) with feed = Dma_feed.resume t.feed; bus = Bus_owner.resume }
