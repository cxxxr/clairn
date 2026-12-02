#version 450
// Clairn's GPU drawing (src/platform/gpu.lisp): every item is a quad in
// canvas pixels; the fragment shader draws it by its mode.
layout(location = 0) in vec2 in_pos;      // canvas px
layout(location = 1) in vec2 in_uv;       // texture coordinates (0..1), or the mode's
layout(location = 2) in vec4 in_color;    // straight (not premultiplied) RGBA
layout(location = 3) in vec2 in_local;    // px from the center of a rounded rect
layout(location = 4) in vec2 in_half;     // half the size of the rounded rect
layout(location = 5) in vec4 in_radii;    // its radii: top left, top right, bottom right, bottom left
layout(location = 6) in float in_mode;    // 0 color, 1 rounded rect, 2 glyph, 3 image,
                                          // 4 group, 5 gradient
layout(location = 7) in vec4 in_p0;       // what the mode needs more (quad.frag)
layout(location = 8) in vec4 in_p1;
layout(location = 9) in vec4 in_p2;

layout(location = 0) out vec2 v_uv;
layout(location = 1) out vec4 v_color;
layout(location = 2) out vec2 v_local;
layout(location = 3) out vec2 v_half;
layout(location = 4) out vec4 v_radii;
layout(location = 5) out float v_mode;
layout(location = 6) out vec4 v_p0;
layout(location = 7) out vec4 v_p1;
layout(location = 8) out vec4 v_p2;
layout(location = 9) flat out vec2 v_origin;

// the size of the texture drawn on, and where it is on the canvas (a
// group's texture is a part of it)
layout(set = 1, binding = 0) uniform Target { vec2 size; vec2 origin; } target;

void main() {
  vec2 p = in_pos - target.origin;
  gl_Position = vec4(p.x / target.size.x * 2.0 - 1.0,
                     1.0 - p.y / target.size.y * 2.0, 0.0, 1.0);
  v_uv = in_uv;
  v_color = in_color;
  v_local = in_local;
  v_half = in_half;
  v_radii = in_radii;
  v_mode = in_mode;
  v_p0 = in_p0;
  v_p1 = in_p1;
  v_p2 = in_p2;
  v_origin = target.origin;
}
