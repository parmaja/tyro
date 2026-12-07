--======================================================================
--  make_sprites.lua - split the packed sprite sheets into transparent PNGs
--======================================================================
--  Part of the Tyro port of Road Fighter (GPLv2 - see LICENSE in this
--  folder).
--
--  Run from the tyro folder:
--      bin\tyro.exe games/roadfighter/make_sprites.lua --exit:5
--
--  The original art packs its masks into extra columns beside every sprite:
--
--      | picture | alpha mask | collision mask |      (3-column sheets)
--      | picture | alpha mask |                    (2-column sheets)
--
--  The picture column has a black background, so it is not a sprite on its
--  own. The middle column is the silhouette the original uses for alpha,
--  but it is soft and carries a painted drop shadow - the car, the rock and
--  the fuel can all have one. The right column is the hard collision
--  silhouette, with no shadow.
--
--  This tool rebuilds the picture column as a real RGBA PNG. Where a
--  collision column exists it is used as the alpha, which is what gives a
--  clean sprite with no baked shadow; the game then draws its own 2 px drop
--  shadow under the sprite (roadfighter.tyro). The frame grid is preserved:
--  a frame stays at the same (sx, sy), so every tile/rect in the game keeps
--  working unchanged. The packed sheets stay in img/ because the game still
--  reads their collision column for masks (rf_collide.mask_from_sheet).
--
--  The semaphore has no collision column, but its alpha column has a 3 px
--  shadow band down the right side. It is thresholded at 128 instead - the
--  same cut rf_collide uses to decide a mask pixel is solid (rf_collide:64)
--  - so the shadow disappears and the body stays. The explosion and the
--  minimap markers are left alone: their soft alpha is the art, not a
--  shadow.
--
--  No Python is involved: the masked blit is the engine's own
--  x.image(x, y, file, sx, sy, sw, sh, mx, my), whose alpha is the mean of
--  the mask pixel's red, green and blue - the same arithmetic as
--  auxiliar.py:297.
--======================================================================

local OUT_DIR = "img/sprites/"

-- One entry per packed sheet. Frames are {sy, w, h}; the picture is always
-- at x = 0, its alpha mask one column right and the collision mask two.
--   mask = "collision"  take the hard third column (no shadow)
--   mask = "alpha"      take the middle column (soft, no baked shadow)
--   threshold = n       with mask = "alpha", cut the alpha at n instead of
--                       using it as-is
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
  { name = "car1",      file = "img/car1.png",      frames = strip(32, 32, 9), mask = "collision" },
  { name = "car2",      file = "img/car2.png",      frames = strip(32, 32, 9), mask = "collision" },
  { name = "enemycars", file = "img/enemycars.png", mask = "collision", frames = {
      { 0,  32, 32 }, { 32, 32, 32 }, { 64, 32, 32 }, { 96, 32, 64 },
    } },
  -- The fuel can and the three obstacles (oil, water, rock).
  { name = "fuel",      file = "img/fuel.png",      frames = strip(32, 32, 1), mask = "collision" },
  { name = "obstacles", file = "img/obstacles.png", frames = strip(32, 32, 3), mask = "collision" },
  -- Explosions and the start semaphore have no collision column. The
  -- explosion's soft alpha is its smoke; the semaphore's is a shadow.
  { name = "explosion", file = "img/explosion.png", frames = strip(64, 64, 12), mask = "alpha" },
  { name = "semaphore", file = "img/semaphore.png", frames = strip(36, 72, 5), mask = "alpha", threshold = 128 },
  -- The minimap markers are the same two-column layout, just 9 px wide
  -- (roadfighter.py:119-120 takes half of the 18 px file).
  { name = "minicar1",  file = "img/minicar1.png",  frames = strip(9, 16, 1), mask = "alpha" },
  { name = "minicar2",  file = "img/minicar2.png",  frames = strip(9, 16, 1), mask = "alpha" },
}

local failed = 0

-- A packed color the engine's canvas.color understands: r + g*256 + b*65536
-- + a*16777216, wrapped back into the signed range for an alpha of 128+.
local function rgba(r, g, b, a)
  local v = r + g * 256 + b * 65536 + a * 16777216
  if v >= 2147483648 then
    v = v - 4294967296
  end
  return v
end

-- The threshold path: rebuild the picture pixel by pixel, keeping only the
-- pixels whose alpha column is at or above `cut`. Used for a sheet that has
-- a soft alpha (with a shadow) but no hard collision column.
local function convert_threshold(s, sheet)
  local sw, sh, data, err = images.pixels(s.file)
  if not sw then
    println("make_sprites: " .. s.name .. ": " .. tostring(err))
    failed = failed + 1
    return
  end
  for _, f in ipairs(s.frames) do
    local sy, w, h = f[1], f[2], f[3]
    for y = 0, h - 1 do
      local row = sy + y
      for x = 0, w - 1 do
        -- The mask column is a greyscale picture, not an alpha channel: the
        -- packed PNG is RGB, so every pixel's alpha byte is 255 and the
        -- mask value is the mean of its red, green and blue (the same
        -- arithmetic x.image uses).
        local mi = (row * sw + w + x) * 4 + 1      -- alpha column, 1-based
        local a = (data:byte(mi) + data:byte(mi + 1) + data:byte(mi + 2)) // 3
        if a >= s.threshold then
          local pi = (row * sw + x) * 4 + 1        -- picture column
          sheet.color = rgba(data:byte(pi), data:byte(pi + 1),
            data:byte(pi + 2), 255)
          sheet.point(x, sy + y)
        end
      end
    end
  end
end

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

  if s.threshold then
    convert_threshold(s, sheet)
  else
    sheet.color = colors.white
    for _, f in ipairs(s.frames) do
      local sy, w, h = f[1], f[2], f[3]
      -- picture at x 0, mask one column right (alpha) or two (collision)
      local mx = s.mask == "collision" and w * 2 or w
      sheet.image(0, sy, s.file, 0, sy, w, h, mx, sy)
    end
  end

  local path = OUT_DIR .. s.name .. ".png"
  images.save(sheet, path)
  println(string.format("make_sprites: %s -> %s (%dx%d, %d frames, %s%s)",
    s.file, path, art_w, art_h, #s.frames, s.mask,
    s.threshold and ("@" .. s.threshold) or ""))
end

for _, s in ipairs(SHEETS) do
  convert(s)
end

if failed > 0 then
  println("make_sprites: " .. failed .. " sheet(s) failed")
  exit(1)
end
println("make_sprites: done")
