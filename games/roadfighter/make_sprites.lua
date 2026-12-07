--======================================================================
--  make_sprites.lua - split the packed sprite sheets into transparent PNGs
--======================================================================
--  Part of the Tyro port of Road Fighter (GPLv2 - see LICENSE in this
--  folder).
--
--  Run from the tyro folder:
--      bin\tyro.exe games/roadfighter/make_sprites.lua --exit:3
--
--  The original art packs three columns into every sprite sheet:
--
--      | picture | alpha mask | collision mask |
--
--  The picture column has a black background, so it is not a sprite on its
--  own. The middle column is the silhouette whose greyscale is the alpha,
--  and the right column is what rf_collide walks (rf_collide.mask_from_sheet
--  reads it at sx + w * 2).
--
--  This tool rebuilds the picture column as a real RGBA PNG with the middle
--  column as its alpha, which is exactly what the SDL original does in
--  CTile.__init__ (tile.py:88-92, surface_mask_from_bitmap). The frame grid
--  is preserved: a frame stays at the same (sx, sy), so every tile/rect in
--  the game keeps working unchanged. The collision column stays in the
--  original file, which the game still reads for masks.
--
--  No Python is involved: the masked blit is the engine's own
--  x.image(x, y, file, sx, sy, sw, sh, mx, my), whose alpha is the mean of
--  the mask pixel's red, green and blue - the same arithmetic as
--  auxiliar.py:297.
--======================================================================

local OUT_DIR = "img/sprites/"

-- One entry per packed sheet. Frames are {sy, w, h}; the picture is always
-- at x = 0 and its alpha mask at x = w (the next column).
local function strip(w, h, count)
  local frames = {}
  for i = 0, count - 1 do
    frames[#frames + 1] = { i * h, w, h }
  end
  return frames
end

local SHEETS = {
  -- Two player cars and the four enemy kinds. The truck is the only 32x64
  -- frame; the rest are 32x32 (game.py:278-292).
  { name = "car1",      file = "img/car1.png",      frames = strip(32, 32, 9) },
  { name = "car2",      file = "img/car2.png",      frames = strip(32, 32, 9) },
  { name = "enemycars", file = "img/enemycars.png", frames = {
      { 0,  32, 32 }, { 32, 32, 32 }, { 64, 32, 32 }, { 96, 32, 64 },
    } },
  -- The fuel can and the three obstacles (oil, water, rock).
  { name = "fuel",      file = "img/fuel.png",      frames = strip(32, 32, 1) },
  { name = "obstacles", file = "img/obstacles.png", frames = strip(32, 32, 3) },
  -- Explosions and the start semaphore have no collision column: their
  -- sheet is two columns wide (picture + alpha).
  { name = "explosion", file = "img/explosion.png", frames = strip(64, 64, 12) },
  { name = "semaphore", file = "img/semaphore.png", frames = strip(36, 72, 5) },
  -- The minimap markers are the same two-column layout, just 9 px wide
  -- (roadfighter.py:119-120 takes half of the 18 px file).
  { name = "minicar1",  file = "img/minicar1.png",  frames = strip(9, 16, 1) },
  { name = "minicar2",  file = "img/minicar2.png",  frames = strip(9, 16, 1) },
}

local failed = 0

local function convert(s)
  local art_w = 0
  local art_h = 0
  for _, f in ipairs(s.frames) do
    if f[2] > art_w then art_w = f[2] end
    if f[1] + f[3] > art_h then art_h = f[1] + f[3] end
  end

  local sheet, err = images.new(art_w, art_h)
  if not sheet then
    println("make_sprites: " .. s.name .. ": " .. tostring(err))
    failed = failed + 1
    return
  end
  -- Start from fully transparent so the untouched corners stay clear, and
  -- paint with a white pen: x.image multiplies the pen into the texture.
  sheet.backcolor = colors.transparent
  sheet.clear()
  sheet.color = colors.white
  for _, f in ipairs(s.frames) do
    local sy, w, h = f[1], f[2], f[3]
    -- picture at x 0, alpha mask one column to the right
    sheet.image(0, sy, s.file, 0, sy, w, h, w, sy)
  end
  local path = OUT_DIR .. s.name .. ".png"
  images.save(sheet, path)
  println(string.format("make_sprites: %s -> %s (%dx%d, %d frames)",
    s.file, path, art_w, art_h, #s.frames))
end

for _, s in ipairs(SHEETS) do
  convert(s)
end

if failed > 0 then
  println("make_sprites: " .. failed .. " sheet(s) failed")
  exit(1)
end
println("make_sprites: done")
