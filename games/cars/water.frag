// River water for Cars (Tyro) -- custom post shader, loaded with
// shader.load("water.frag") and gated on shader.ok by the game; when
// this file is missing/uncompiled the game hand-draws flow strokes
// instead (roadmap §3.5).
//
// Only river-blue pixels change (the flat WATER_COL band the canvas
// paints): mask = smoothstep on (blue - max(red, green)), the sea.frag
// "seaness" trick, so road/grass/HUD-pixels are untouched.
//
// The pattern RIDES WITH THE ROTATING WORLD. The game packs the car
// pose into shader.area every frame:
//   area.x, area.y = car world x, y (track space)
//   area.z, area.w = cos(heading), sin(heading)  (track fwd unit)
// and the screen anchor is fixed, so world coords are reconstructed
// per pixel below and all flow/noise runs in world space -- the river
// can rotate under the car without the water ever swimming.
#version 330

uniform vec2 resolution;
uniform float time;
uniform float value;
uniform vec4 area;
uniform sampler2D texture0;
uniform vec4 colDiffuse;

in vec2 fragTexCoord;
in vec4 fragColor;
out vec4 finalColor;

float hash21(vec2 p)
{
    p = fract(p * vec2(123.34, 456.21));
    p += dot(p, p + 45.32);
    return fract(p.x * p.y);
}

float vnoise_h(vec2 p) { return hash21(p); }

float vnoise(vec2 p)
{
    vec2 i = floor(p);
    vec2 f = fract(p);
    vec2 u = f * f * (3.0 - 2.0 * f);
    return mix(mix(vnoise_h(i), vnoise_h(i + vec2(1, 0)), u.x),
               mix(vnoise_h(i + vec2(0, 1)), vnoise_h(i + vec2(1, 1)), u.x),
               u.y);
}

float fbm(vec2 p)
{
    float v = 0.0;
    v += 0.55 * vnoise(p);
    v += 0.30 * vnoise(p * 2.03 + 7.1);
    v += 0.15 * vnoise(p * 4.11 - 3.7);
    return v;
}

void main()
{
    float strength = clamp(value, 0.0, 1.0);
    vec4 color = texture(texture0, fragTexCoord);

    float river = smoothstep(0.04, 0.30,
                             color.b - max(color.r, color.g)) * strength;
    if (river < 0.001) {
        finalColor = color;
        return;
    }

    // --- world coords from the packed car pose (see header) ---
    // canvas pixel: x right, y down from the top. Anchor is fixed at
    // the car (game passes world car pos in area.xy, fwd in area.zw).
    vec2 px = vec2(fragTexCoord.x * resolution.x,
                   (1.0 - fragTexCoord.y) * resolution.y);
    vec2 anchor = vec2(resolution.x * 0.5, resolution.y * 0.76);
    vec2 rel = px - anchor;
    vec2 fwd = vec2(area.z, area.w);
    vec2 rightv = vec2(-area.w, area.z);
    // keep ZOOM in sync with cars_const.tyro (world px per screen px)
    vec2 q = area.xy + (rightv * rel.x - fwd * rel.y) / 0.5;

    float t = time;

    // drifting depth mottling (world-locked patches)
    float mott = fbm(q * 0.006 + vec2(t * 0.012, -t * 0.006)) - 0.5;
    color.rgb *= 1.0 + river * mott * 0.20;

    // long crests bent by noise, flowing downstream (world -y drift)
    float crest_wave = sin(q.y * 0.045
                         + fbm(q * 0.004 + vec2(0.0, t * 0.02)) * 4.0
                         + t * 0.35);
    float crest2 = sin(q.x * 0.021 - q.y * 0.013 - t * 0.5);
    float ridge = pow(clamp(0.5 + (crest_wave * 0.7 + crest2 * 0.3) * 0.5,
                            0.0, 1.0), 3.0);
    color.rgb += river * vec3(0.10, 0.20, 0.26) * ridge;

    // trough shading for contrast
    float trough = 0.5 + 0.5 * sin(q.y * 0.045 - t * 0.35
                                   + fbm(q * 0.004) * 4.0);
    color.rgb *= 1.0 - river * trough * 0.10;

    // sun glitter, gated to crest ridges (kept subtle, like sea.frag)
    float g = sin(q.x * 0.11 + t * 1.7) * sin(q.y * 0.13 - t * 1.3);
    float glint = pow(clamp(0.5 + g * 0.5, 0.0, 1.0), 6.0);
    glint *= ridge * ridge;
    color.rgb += river * vec3(0.30, 0.50, 0.70) * glint * 0.35;

    // fast flow streaks running across the band (world x direction)
    float streak = sin(q.y * 0.30 + fbm(q * 0.02) * 5.0 - t * 2.2);
    color.rgb += river * vec3(0.06, 0.10, 0.12)
               * smoothstep(0.55, 1.0, streak);

    finalColor = vec4(clamp(color.rgb, 0.0, 1.0), color.a) * colDiffuse;
}
