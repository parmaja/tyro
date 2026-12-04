--======================================================================
--  make_assets.lua - Road Fighter: bake the original maps into Lua tables
--======================================================================
--  Part of the Tyro port of Road Fighter (GPLv2 - see LICENSE in this
--  folder).
--
--  Run from the tyro folder:
--      bin\tyro.exe games/roadfighter/make_assets.lua --exit:3
--
--  This reads the original game's `maps/levelN.mg2` (a whitespace token
--  stream written by the Mappy map editor) and writes one compact Lua
--  module per level, `maps/levelN.lua`, which rf_map.tyro then requires.
--  Baking is what keeps the shipped game from paying for a 60 kB text
--  parse at startup, and it lets the layout be checked once, here, where
--  a wrong assumption fails loudly instead of drawing garbage.
--
--  No Python is involved: the conversion runs inside Tyro, in Lua.
--
--  WHAT AN .mg2 ACTUALLY IS  (roadmap.md 5, measured on all six levels)
--  ---------------------------------------------------------------
--  Not a tile grid. It is a flat list of freely positioned quads with
--  pixel coordinates over a 352 x ~64000 px strip, in three layers
--  (background / middleground / foreground). Each quad names a tile in
--  one of 256 "banks", and a tile is a source rectangle cut from one of
--  1-3 PNGs. A level has ~3200-4000 quads but only 6-25 *distinct* rects,
--  and at most 44 of them are on screen at once - so the whole strip
--  bakes down to a few thousand small integers plus a short rect list.
--
--  The token stream, in order:
--      TILE_SOURCES n {file}*
--      TILES {bankname count {file x y w h mask collision}*} x256
--      OBJECTS n {...}
--      MAPS n NAME .. SIZE w h layers {quads}{objects} x3
--======================================================================

local QUICK_PARTS   = 256   -- buckets, as the original's QUICK_PARTS
local BIGGEST_OBJECT = 384  -- the original's BIGGEST_OBJECT

-- Where the art lives, relative to this script's folder. The .mg2 names
-- its PNGs as "graphics/road.png"; the port keeps them in img/.
local IMG_DIR = "img/"

-- ---- A token scanner ------------------------------------------------
-- The .mg2 is plain whitespace-separated text. Reading it whole and
-- splitting is far faster than a byte-at-a-time read, and 60 kB is
-- nothing. int() is strict on purpose: a format change must stop the
-- bake, not silently produce a level that is subtly wrong.
local function Scanner(text)
  local t, i = {}, 1
  for word in string.gmatch(text, "%S+") do
    t[i] = word
    i = i + 1
  end
  local pos = 0
  local S = { tokens = t, count = #t }

  function S.next()
    pos = pos + 1
    return t[pos]
  end

  function S.int()
    local v = S.next()
    local n = tonumber(v)
    if not n then
      error("expected a number, found '" .. tostring(v) .. "' at token " .. pos)
    end
    return math.floor(n)
  end

  -- Assert the next token, so the bake fails at the exact place the
  -- format moved instead of drifting out of alignment.
  function S.expect(word)
    local v = S.next()
    if v ~= word then
      error("expected '" .. word .. "', found '" .. tostring(v) ..
        "' at token " .. pos)
    end
    return v
  end

  function S.skip(n)
    for _ = 1, n do
      S.next()
    end
  end

  function S.position()
    return pos
  end

  return S
end

-- ---- File helpers ---------------------------------------------------
-- openfile() is the sandbox's only way to disk and answers nil plus a
-- message instead of raising, so every call is checked.
local function io_read(path)
  local f, err = openfile(path, "rb")
  if not f then
    return nil, err
  end
  local text = f:read("a")
  f:close()
  if not text then
    return nil, "cannot read " .. path
  end
  return text
end

local function io_write(path, text)
  local f, err = openfile(path, "wb")
  if not f then
    return nil, err
  end
  f:write(text)
  f:close()
  return true
end

-- ---- Reading the map ------------------------------------------------
-- Mirrors source/game.py load_map() token for token. Every count here is
-- a fixed number the Mappy format defines; the expect() calls are what
-- make the transcription verifiable.
local function parse_mg2(text)
  local S = Scanner(text)

  -- The three PNGs the level may cut from. Kept in order: a tile record
  -- names its file by repeating the name, and that name maps back to an
  -- index into this list.
  S.expect("TILE_SOURCES")
  local n_sources = S.int()
  local source_index = {}
  for i = 1, n_sources do
    local name = S.next()
    source_index[name] = i
  end

  -- 256 banks of tile records. Only the banks a level actually uses hold
  -- anything, but the stream always carries all 256. A record is
  -- {file, sx, sy, w, h, solid} where `solid` is true when the .mg2's
  -- collision mask type is 2 (source/game.py:load_map).
  local banks = {}
  for bank = 0, 255 do
    S.next()                    -- the bank's own name
    local n_tiles = S.int()
    local list = {}
    for i = 1, n_tiles do
      local file = S.next()
      local sx, sy, w, h = S.int(), S.int(), S.int(), S.int()
      S.skip(1)                 -- mask type
      local collision_mask_type = S.int()
      local idx = source_index[file]
      if not idx then
        error("tile names a source that TILE_SOURCES never listed: " .. file)
      end
      list[i] = { file = idx, sx = sx, sy = sy, w = w, h = h,
                  solid = collision_mask_type == 2 }
    end
    banks[bank] = list
  end

  -- OBJECTS: the semaphore and friends. Only the semaphore matters to this
  -- port: it is the 5-frame strip that runs the start countdown, and its
  -- frames are named here (as bank + tile number) while its position comes
  -- from the layer object lists further down - which is where the original
  -- takes it from too (game.py:554-565).
  S.expect("OBJECTS")
  local n_objects = S.int()
  local semaphore_tiles = nil
  for _ = 1, n_objects do
    S.next()                    -- "OBJECT"
    local object_name = S.next() -- e.g. '"semaphore"'
    local n_bitmaps = S.int()
    local frames = {}
    for j = 1, n_bitmaps do
      local bank = S.int()
      local num = S.int()
      frames[j] = { bank = bank, num = num }
      local n_links = S.int()
      S.skip(n_links * 2)
    end
    if object_name == '"semaphore"' then
      semaphore_tiles = frames
    end
    local n_parts = S.int()
    S.skip(n_parts * 5)
    S.skip(4)
    -- 23 animation frames, each n_parts of them, spelled out as strings
    for _ = 1, 23 do
      S.skip(n_parts)
    end
    S.skip(5)
    S.skip(4)
    S.skip(2)
    S.skip(4)
    if S.next() == "DAMAGE" then
      S.next()
    end
    S.next()
    S.int()
    S.skip(10)
  end

  -- MAPS: one map per file. The header is a fixed run of keywords whose
  -- values this port does not need - except SIZE, which gives the strip's
  -- width and height in 16 px units.
  S.expect("VARIABLES")
  S.int()
  S.expect("MAPS")
  S.int()
  S.expect("NAME")
  S.next()                      -- the map's name, e.g. "level1"
  S.expect("VARIABLES")
  S.int()
  S.expect("ROOMS")
  S.int()
  S.expect("VARIABLES")
  S.int()
  S.expect("POS")
  S.int()
  S.int()
  S.expect("SIZE")
  local dx = S.int() * 16
  local dy = S.int() * 16
  local n_layers = S.int()
  if n_layers ~= 3 then
    error("expected 3 layers, found " .. n_layers)
  end

  -- The buckets the original slices the strip into, so the port can keep
  -- its get_quick_min_max() culling exactly (game.py:420).
  local part = math.floor(dy / QUICK_PARTS)
  if part < 1 then
    part = 1
  end

  -- Each layer is a quad list followed by an object list. The object list
  -- is where the semaphore's position comes from (game.py:554-565); it also
  -- holds the checkpoint and the goal, which this port does not place yet.
  local layers = {}
  local layer_objects = {}
  local layer_names = { "background", "middleground", "foreground" }
  for i = 1, 3 do
    local n_quads = S.int()
    local quads = {}
    for j = 1, n_quads do
      local x = S.int()
      local y = S.int()
      local bank = S.int()
      local num = S.int()
      local tile = banks[bank] and banks[bank][num + 1]
      if not tile then
        error("quad names a missing tile: bank " .. bank .. " num " .. num)
      end
      quads[j] = { x = x, y = y, tile = tile }
    end
    layers[layer_names[i]] = quads

    local n_layer_objects = S.int()
    local objs = {}
    for _ = 1, n_layer_objects do
      local x = S.int()
      local y = S.int()
      local object_type = S.int()
      S.int()                   -- the "0" the original checks and rejects on
      objs[#objs + 1] = { x = x, y = y, type = object_type }
    end
    layer_objects[layer_names[i]] = objs
  end

  -- Resolve the semaphore: its five frames, plus every place it is put.
  -- object_type 0 is the semaphore (game.py:470-476 sets semaphore_object
  -- to the type of the object named "semaphore", and the layer lists are
  -- compared against it).
  local semaphore = nil
  if semaphore_tiles then
    local frames = {}
    for j = 1, #semaphore_tiles do
      local t = semaphore_tiles[j]
      local tile = banks[t.bank] and banks[t.bank][t.num + 1]
      if not tile then
        error("semaphore names a missing tile: bank " .. t.bank ..
          " num " .. t.num)
      end
      frames[j] = tile
    end
    local places = {}
    for _, layer in ipairs(layer_names) do
      for _, o in ipairs(layer_objects[layer]) do
        if o.type == 0 then
          places[#places + 1] = { x = o.x, y = o.y }
        end
      end
    end
    if #places > 0 then
      semaphore = { frames = frames, places = places }
    end
  end

  return {
    dx = dx,
    dy = dy,
    part = part,
    n_sources = n_sources,
    source_names = source_index,
    layers = layers,
    semaphore = semaphore,
  }
end

-- ---- Baking one level -----------------------------------------------
-- Turns a parsed level into the compact shape rf_map.tyro wants:
--
--   rects  a short list of the DISTINCT source rectangles, {sx, sy, w, h,
--          file}. A quad then only stores an index into this list, which
--          is what collapses 4000 quads into 3 numbers each. Each rect
--          also carries its mask corner (mx, my), explained below.
--   layers three layers, each as {start, data}: `data` holds the quads as
--          flat x, y, rect triples, grouped by y-bucket and, inside a
--          bucket, in the .mg2's own order - the same order the original
--          adds them to its quick tables, so ties draw identically.
--          `start[b] .. start[b+1]-1` is bucket b, which makes the
--          original's min/max scan a plain numeric for loop.
local function bake_level(level, path)
  local text = io_read(path)
  if not text then
    return nil, "cannot read " .. path
  end
  local m = parse_mg2(text)

  -- Collect the distinct rects, keeping the order they first appear so
  -- the output is stable across runs (a diff between two bakes is empty).
  local rects, rect_index = {}, {}
  local function rect_id(tile)
    -- `solid` is part of the key: the same rectangle can be named by a solid
    -- tile in one bank and a plain one in another, and only the solid copy
    -- carries a collision mask.
    local key = tile.file .. ":" .. tile.sx .. ":" .. tile.sy .. ":" ..
      tile.w .. ":" .. tile.h .. (tile.solid and ":s" or "")
    local id = rect_index[key]
    if id then
      return id
    end
    id = #rects + 1
    -- The mask sits immediately to the right of the tile, the layout the
    -- original relies on (source/tile.py:42-44): the same rectangle
    -- repeated at (x + w, y) holds the tile's silhouette. Baking the
    -- corner here saves the draw loop a subtraction per quad.
    --
    -- The eighth field marks a solid tile. The mask PIXELS are not baked:
    -- they live in the sheet's third column, and rf_collide reads them from
    -- the PNG at load time with images.pixels. That keeps a level file to
    -- the rects it names instead of thousands of mask numbers.
    rects[id] = { tile.sx, tile.sy, tile.w, tile.h, tile.file,
                  tile.sx + tile.w, tile.sy, tile.solid or nil }
    rect_index[key] = id
    return id
  end

  local out_layers = {}
  local stats = { quads = 0 }
  for _, name in ipairs({ "background", "middleground", "foreground" }) do
    local quads = m.layers[name]

    -- Bucket by the original's rule (game.py:410): index = y // part,
    -- clamped into range. A stable grouping keeps each bucket's inner
    -- order equal to the file's.
    local buckets = {}
    for b = 0, QUICK_PARTS - 1 do
      buckets[b] = {}
    end
    for _, q in ipairs(quads) do
      local id = rect_id(q.tile)
      local b = math.floor(q.y / m.part)
      if b < 0 then
        b = 0
      elseif b > QUICK_PARTS - 1 then
        b = QUICK_PARTS - 1
      end
      local bucket = buckets[b]
      bucket[#bucket + 1] = q.x
      bucket[#bucket + 1] = q.y
      bucket[#bucket + 1] = id
    end

    -- Flatten the buckets into one array plus the start offsets.
    local start, data = {}, {}
    local n = 0
    for b = 0, QUICK_PARTS - 1 do
      start[b + 1] = n + 1
      local bucket = buckets[b]
      for k = 1, #bucket do
        n = n + 1
        data[n] = bucket[k]
      end
    end
    start[QUICK_PARTS + 1] = n + 1
    stats.quads = stats.quads + math.floor(n / 3)
    out_layers[name] = { start = start, data = data }
  end

  -- Source PNG names, rewritten from "graphics/x.png" to "img/x.png".
  local files = {}
  for name, idx in pairs(m.source_names) do
    files[idx] = IMG_DIR .. string.gsub(name, "^graphics/", "")
  end

  -- The semaphore, as rect ids plus the places it goes. A level without one
  -- (or whose start is not gated) simply has no `semaphore` field.
  local semaphore = nil
  if m.semaphore then
    local frames = {}
    for j = 1, #m.semaphore.frames do
      frames[j] = rect_id(m.semaphore.frames[j])
    end
    local places = {}
    for j = 1, #m.semaphore.places do
      local p = m.semaphore.places[j]
      places[j] = { p.x, p.y }
    end
    semaphore = { frames = frames, places = places }
  end

  return {
    dx = m.dx,
    dy = m.dy,
    part = m.part,
    files = files,
    rects = rects,
    layers = out_layers,
    semaphore = semaphore,
  }
end

-- ---- Writing the Lua module -----------------------------------------
-- A flat number list is emitted as one comma-separated run, wrapped every
-- so often so the file stays diffable. The values are plain integers, so
-- a level module is a single `return { ... }` with no code to run.
-- The comma goes before the line break, so a wrapped list is still valid
-- Lua: "...283,\n      301,...".
local function emit_numbers(out, list, indent)
  local parts = {}
  local per_line = 16
  for i = 1, #list do
    parts[#parts + 1] = tostring(list[i])
    parts[#parts + 1] = ","
    if i % per_line == 0 and i < #list then
      parts[#parts + 1] = "\n" .. indent
    end
  end
  out[#out + 1] = table.concat(parts)
end

local function emit_level(level, baked)
  local out = {}
  local function add(s)
    out[#out + 1] = s
  end

  add("--======================================================================\n")
  add("--  level" .. level .. ".lua - baked from maps/level" .. level .. ".mg2\n")
  add("--======================================================================\n")
  add("--  GENERATED by make_assets.lua - do not edit.\n")
  add("--  Part of the Tyro port of Road Fighter (GPLv2 - see LICENSE).\n")
  add("--\n")
  add("--  The level is a flat list of quads over a " .. baked.dx .. " x " ..
    baked.dy .. " px strip in three\n")
  add("--  layers. `rects` holds the distinct source rectangles a quad can\n")
  add("--  name, so a quad is just x, y, rect. Each layer is bucketed by\n")
  add("--  y // part (the original's quick tables) and flattened:\n")
  add("--  start[b] .. start[b+1]-1 indexes `data`, three numbers per quad.\n")
  add("--======================================================================\n\n")
  add("return {\n")
  add("  dx = " .. baked.dx .. ", dy = " .. baked.dy .. ", part = " .. baked.part .. ",\n\n")

  add("  -- the PNGs, in the order the .mg2 listed them\n")
  add("  files = {\n")
  for i, f in ipairs(baked.files) do
    add("    [" .. i .. "] = \"" .. f .. "\",\n")
  end
  add("  },\n\n")

  add("  -- {sx, sy, w, h, file, mx, my [, solid]} - the distinct rectangles,\n")
  add("  -- shared by every quad. (mx, my) is the tile's mask: the same rectangle\n")
  add("  -- sits beside the picture and its greyscale is the tile's alpha. The\n")
  add("  -- optional `solid` marks a tile that blocks: its collision mask lives in\n")
  add("  -- the sheet's third column, and rf_collide reads it from the PNG.\n")
  add("  rects = {\n")
  for i, r in ipairs(baked.rects) do
    add("    {" .. r[1] .. "," .. r[2] .. "," .. r[3] .. "," .. r[4] .. "," ..
      r[5] .. "," .. r[6] .. "," .. r[7] ..
      (r[8] and ",true" or "") .. "},\n")
  end
  add("  },\n\n")

  if baked.semaphore then
    add("  -- The start semaphore: five frames (red, red, amber, amber, green\n")
    add("  -- in the original's art) and the places it stands. The first place\n")
    add("  -- gates the race: while it is on the road the player cannot move\n")
    add("  -- (game.py:588 sets start_delay = SEMAPHORE_TIME * 7).\n")
    add("  semaphore = {\n    frames = { ")
    for i, id in ipairs(baked.semaphore.frames) do
      add((i > 1 and ", " or "") .. id)
    end
    add(" },\n    places = {\n")
    for _, p in ipairs(baked.semaphore.places) do
      add("      { " .. p[1] .. ", " .. p[2] .. " },\n")
    end
    add("    },\n  },\n\n")
  end

  for _, name in ipairs({ "background", "middleground", "foreground" }) do
    local layer = baked.layers[name]
    add("  " .. name .. " = {\n")
    add("    start = {\n      ")
    emit_numbers(out, layer.start, "      ")
    add("\n    },\n")
    add("    data = {\n      ")
    emit_numbers(out, layer.data, "      ")
    add("\n    },\n")
    add("  },\n\n")
  end

  add("}\n")
  return table.concat(out)
end

-- ---- Main -----------------------------------------------------------
-- `probe` after the script name writes probe_levelN.lua instead of the
-- shipped maps, so a check can run without touching the real files.
local probe = false
for _, a in ipairs(args or {}) do
  if a == "probe" then
    probe = true
  end
end

local NLEVELS = 6
local failed = 0

for level = 1, NLEVELS do
  local src = "maps/level" .. level .. ".mg2"
  local baked, err = bake_level(level, src)
  if not baked then
    println("make_assets: " .. tostring(err))
    failed = failed + 1
  else
    local text = emit_level(level, baked)
    local dst = (probe and "probe_level" or "maps/level") .. level .. ".lua"
    local ok, werr = io_write(dst, text)
    if not ok then
      println("make_assets: " .. tostring(werr))
      failed = failed + 1
    else
      println(string.format("level%d: %d rects, %d quads -> %s (%d kB)",
        level, #baked.rects,
        #baked.layers.background.data / 3 +
        #baked.layers.middleground.data / 3 +
        #baked.layers.foreground.data / 3,
        dst, math.floor(#text / 1024)))
    end
  end
end

if failed > 0 then
  println("make_assets: " .. failed .. " level(s) failed")
  exit(1)
end
println("make_assets: done")
