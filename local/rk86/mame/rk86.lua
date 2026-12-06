-- MAME radio86 driver for the RK86 reference cases (rk86-mame.sh). Runs under
-- `-debug -debugger none`; reads $RK86_PLAN (written by `rk86_run mame-plan`) and writes
-- $RK86_OUT/<case>.{lines,ram,pix.*}. Times are CPU clocks (16 MHz / 9) of maincpu.
local m = manager.machine
local cpu = m.devices[":maincpu"]
local d = m.debugger
local scr = m.screens[":screen"]
local sp = cpu.spaces["program"]

local CLOCK = 16e6 / 9
local plan_file, out_dir = os.getenv("RK86_PLAN"), os.getenv("RK86_OUT")
assert(plan_file and out_dir, "RK86_PLAN and RK86_OUT")

-- limits, in clocks
local PHASE_FIELDS = 16
local LIMIT = { f836 = 2000, getc0 = 2.5e6, prompt = 4e6, checkpoint = 2e6, run = 60e6 }

local plan = { presses = {} }
for line in io.lines(plan_file) do
  local w = {}
  for x in line:gmatch("%S+") do w[#w + 1] = x end
  if w[1] == "case" then plan.name = w[2]
  elseif w[1] == "ram" then plan.ram = w[2]
  elseif w[1] == "checkpoint" then plan.checkpoint = w[2]
  elseif w[1] == "gap" then plan.gap = tonumber(w[2])
  elseif w[1] == "cutoff" then plan.cutoff_write = tonumber(w[3], 16)
  elseif w[1] == "stamp" then plan.stamp = tonumber(w[2])
  elseif w[1] == "press" then
    local p = { name = w[2], line = tonumber(w[3]), mask = tonumber(w[4]), down = tonumber(w[5]) }
    if w[6] == "stamp" then p.stamp, p.delay = tonumber(w[7]), tonumber(w[8]) else p.hold = tonumber(w[6]) end
    plan.presses[#plan.presses + 1] = p
  end
end

local base = out_dir .. "/" .. plan.name
local log = assert(io.open(base .. ".lines", "w"))
local finished = false
local function emit(...)
  if finished then return end
  local t = { ... }
  for i = 1, #t do t[i] = tostring(t[i]) end
  log:write(table.concat(t, " "), "\n")
  log:flush()
end

local function clocks() return m.time:as_double() * CLOCK end

local function finish(status)
  emit("done", status)
  finished = true
  log:close()
  m:exit()
end

local function fail(what)
  emit("timeout", what, math.floor(clocks()))
  finish("fail")
end

-- RAM image, before the first instruction
do
  local f = assert(io.open(plan.ram, "rb"))
  local image = f:read("a")
  f:close()
  assert(#image == 0x8000, "RAM image size")
  for a = 0, #image - 1 do sp:write_u8(a, image:byte(a + 1)) end
end

-- keys, as ioport field values
local function field_of(line, mask)
  for _, f in pairs(m.ioport.ports[":LINE" .. line].fields) do
    if f.mask == mask and f.name ~= "Keyboard" then return f end
  end
  error(string.format("no key at LINE%d mask %x", line, mask))
end
for _, p in ipairs(plan.presses) do p.field = field_of(p.line, p.mask) end
local final = plan.presses[#plan.presses]

-- Markers. The breakpoints' actions capture while the CPU is stopped; the debugger console log
-- carries the marks to Lua. Ids follow creation order (checked against the console).
local ram_path = base .. ".ram"
local save = string.format("save %s,0,8000", ram_path)
local BP_F836, BP_GETC0, BP_CHECK, BP_FE63 = 1, 2, 3, 4
d:command('bpset f836,1,{printf "mark f836 %d\\n",totalcycles}')
d:command(string.format('bpset fe63,1,{bpdisable %d; printf "mark getc0 %%d\\n",totalcycles}', BP_GETC0))
local stock = plan.checkpoint == "prompt"
if stock then
  d:command(string.format('bpset f86c,1,{bpdisable %d; bpenable %d; printf "mark prompt %%d\\n",totalcycles}', BP_CHECK, BP_FE63))
  d:command(string.format('bpset fe63,1,{%s; printf "mark fe63 %%d\\n",totalcycles; bpdisable %d}', save, BP_FE63))
  d:command(string.format("bpdisable %d", BP_FE63))
else
  d:command(string.format('bpset %s,1,{%s; printf "mark entry %%d\\n",totalcycles; bpdisable %d}', plan.checkpoint, save, BP_CHECK))
end
local armed_at
local function arm()
  d:command(string.format("bpenable %d", BP_CHECK))
  armed_at = clocks()
end
if #plan.presses > 0 then d:command(string.format("bpdisable %d", BP_CHECK)) else armed_at = 0 end

local marks, seen, bps, stamp_at, released_at, cutoff_write = {}, 0, 0, nil, nil, nil
local function poll()
  local c = d.consolelog
  local n = #c
  while seen < n do
    seen = seen + 1
    local text = c[seen]
    local name, at = text:match("^mark (%S+) (%d+)")
    if name then
      marks[name] = marks[name] or {}
      table.insert(marks[name], tonumber(at))
      emit("mark", name, at)
    end
    local value, at = text:match("^counter (%d+) (%d+)")
    if value then
      emit("counter", value, at)
      if final and tonumber(value) == final.stamp and not stamp_at then stamp_at = tonumber(at) end
    end
    local cell = text:match("^cell (.*)")
    if cell then emit("cell", cell) end
    local late = text:match("^late (.*)")
    if late and marks[stock and "fe63" or "entry"] then
      emit("late", late)
      cutoff_write = cutoff_write or tonumber(late:match("(%d+)$"))
    end
    local id = text:match("^Breakpoint (%d+) set")
    if id then
      bps = bps + 1
      if tonumber(id) ~= bps then fail("breakpoint ids") end
    end
  end
end

-- The stamp program's writes, by watchpoint (a write tap does not see the CPU's RAM writes): the
-- counter at 6100 and the two digits of row 0 at 7716-7717, with the CPU clock of each.
if plan.stamp then
  d:command('wpset 6100,1,w,1,{printf "counter %d %d\\n",wpdata,totalcycles}')
  d:command('wpset 7716,2,w,1,{printf "cell %d %d %d\\n",wpaddr,wpdata,totalcycles}')
end
-- the write the screen's cutoff is
if plan.cutoff_write then
  d:command(string.format('wpset %x,1,w,1,{printf "late %%d %%d %%d\\n",wpaddr,wpdata,totalcycles}', plan.cutoff_write))
end

-- keys: the scheduled times are those of the plan, applied at the first scan or frame after
-- them, so each key is held at least as long as the plan says and never closer to the last
local idx, last_up = 1, nil
local function keys()
  local first = marks.getc0 and marks.getc0[1]
  local p = plan.presses[idx]
  if not first or not p then return end
  local now = clocks()
  if not p.down_at then
    if now >= first + p.down and now >= (last_up or 0) + plan.gap then
      if p == final then arm() end
      p.field:set_value(1)
      p.down_at = now
      emit("key", "down", p.name, math.floor(now))
    end
  else
    local up
    if p.hold then up = p.down_at + p.hold elseif stamp_at then up = stamp_at + p.delay end
    if up and now >= up then
      p.field:set_value(0)
      emit("key", "up", p.name, math.floor(now))
      if p == final then released_at = up end
      last_up = now
      idx = idx + 1
    end
  end
end

local function deadline(what, since, limit)
  if since and clocks() > since + limit then fail(what) end
end
local function tick()
  if finished then return end
  poll()
  keys()
  local now = clocks()
  if not marks.f836 and now > LIMIT.f836 then fail("f836") end
  if #plan.presses > 0 and not marks.getc0 and now > LIMIT.getc0 then fail("getc0") end
  local reached = marks[stock and "prompt" or "entry"]
  if not reached then deadline("prompt", armed_at, LIMIT.prompt) end
  if stock and reached then deadline("fe63", reached[1], LIMIT.checkpoint) end
  if now > LIMIT.run then fail("run") end
end

-- The monitor's keyboard scans move the keys between frames. (A read tap on the CRTC status that
-- reads the machine time crashes MAME 0.276 once a write watchpoint exists.)
local scans = sp:install_read_tap(0x8000, 0x8003, "kbd", function() tick() end)

-- Screen. A frame notifier runs at the start of a vertical retrace.
local ring, nframe, cutoff, selected = {}, 0, nil, nil
local function checkpoint_mark()
  local l = marks[stock and "fe63" or "entry"]
  return l and l[1]
end
emit("geometry", scr.width, scr.height, string.format("%.3f", scr.refresh), scr.scan_period, scr.frame_period)
emit("plan", plan.name, plan.checkpoint, #plan.presses)

emu.register_frame_done(function()
  if finished then return end
  tick()
  -- a stop in the debugger runs the notifier too: only the start of a retrace is a frame
  if scr:time_until_vblank_start():as_double() < scr.frame_period - 1e-7 then return end
  nframe = nframe + 1
  local now = clocks()
  local px = scr:pixels()
  table.insert(ring, { n = nframe, t = now, px = px })
  if #ring > 3 then table.remove(ring, 1) end
  emit("frame", nframe, math.floor(now), sp:read_u8(0x6100))
  if not cutoff then
    local mark = checkpoint_mark()
    if plan.cutoff_write then
      if mark and cutoff_write then
        cutoff = cutoff_write
        emit("cutoff", math.floor(cutoff))
      end
    elseif mark and (#plan.presses == 0 or released_at) then
      cutoff = math.max(mark, released_at or 0)
      emit("cutoff", math.floor(cutoff))
    end
  end
  if cutoff and not selected and now > cutoff then
    selected = nframe
    emit("selected", nframe, math.floor(now))
  end
  -- pixels() shows the field that has just ended: the selected one, which starts at its
  -- retrace, is that of the next notifier. A stock case's screen is still, and the bitmap read
  -- right after the debugger stops of the checkpoint can still be the one before (the same bytes),
  -- so it is read a field later.
  local settle = stock and 1 or 0
  if selected and nframe == selected + 1 + settle then
    for name, e in pairs({ prev = ring[#ring - 1], sel = ring[#ring] }) do
      local f = assert(io.open(base .. ".pix." .. name, "wb"))
      f:write(e.px)
      f:close()
      emit("bitmap", name, e.n, math.floor(e.t))
    end
    if not stock then finish("ok") end
  end
  -- the same screen at another phase of the cursor's blink
  if stock and selected and nframe == selected + 1 + settle + PHASE_FIELDS then
    local f = assert(io.open(base .. ".pix.alt", "wb"))
    f:write(px)
    f:close()
    emit("bitmap", "alt", nframe, math.floor(now))
    finish("ok")
  end
end)
