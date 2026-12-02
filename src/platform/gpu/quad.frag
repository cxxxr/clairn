#version 450
layout(location = 0) in vec2 v_uv;
layout(location = 1) in vec4 v_color;
layout(location = 2) in vec2 v_local;
layout(location = 3) in vec2 v_half;
layout(location = 4) in vec4 v_radii;
layout(location = 5) in float v_mode;
layout(location = 6) in vec4 v_p0;
layout(location = 7) in vec4 v_p1;
layout(location = 8) in vec4 v_p2;
layout(location = 9) flat in vec2 v_origin;

layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D atlas;   // coverage of glyphs (R8)
layout(set = 2, binding = 1) uniform sampler2D image;   // an image (RGBA, straight), a group
layout(set = 2, binding = 2) uniform sampler2D stops;   // gradient stops (RGBA32F)

// The signed distance (negative inside) from P (px from the center) to the
// rounded rectangle of half size HALF and RADII, as RRECT-DISTANCE.
float rrect(vec2 p, vec2 half_size, vec4 radii) {
  float r = p.x < 0.0 ? (p.y < 0.0 ? radii.x : radii.w)
                      : (p.y < 0.0 ? radii.y : radii.z);
  vec2 q = abs(p) - half_size + vec2(r);
  return length(max(q, vec2(0.0))) + min(max(q.x, q.y), 0.0) - r;
}

// A color whose channels and alpha are rounded to 1/255, as the software
// rasterizer gives them to BLEND-PIXEL.
vec4 rounded(vec3 rgb255, float alpha) {
  return vec4(roundEven(clamp(rgb255, 0.0, 255.0)) / 255.0,
              roundEven(clamp(alpha, 0.0, 1.0) * 255.0) / 255.0);
}

// stop I (two texels: position, then r g b a with r g b 0..255)
vec4 stop_texel(int i) {
  return texelFetch(stops, ivec2(i % 512, i / 512), 0);
}

// The color of the gradient stops START..START+COUNT at T, as
// GRADIENT-STOPS-COLOR.
vec4 stops_color(int start, int count, float t, bool repeating) {
  float first = stop_texel(start).x;
  float last = stop_texel(start + 2 * (count - 1)).x;
  if (repeating && last - first > 1e-9) {
    t = first + mod(t - first, last - first);
  }
  int lower = 0, upper = 0;
  for (int k = 0; k < count; k++) {
    if (stop_texel(start + 2 * k).x <= t) {
      lower = k; upper = k;
    } else {
      upper = k;
      break;
    }
  }
  float pl = stop_texel(start + 2 * lower).x, pu = stop_texel(start + 2 * upper).x;
  float span = pu - pl;
  float f = span > 0.0 ? (t - pl) / span : 0.0;
  vec4 a = stop_texel(start + 2 * lower + 1), b = stop_texel(start + 2 * upper + 1);
  vec4 c = a + f * (b - a);
  return vec4(c.rgb, clamp(c.a, 0.0, 1.0));
}

void main() {
  if (v_mode < 0.5) {
    out_color = v_color;
  } else if (v_mode < 1.5) {
    // a rounded rectangle: its signed distance, an edge a pixel wide (or
    // P2.x when blurred); P2.y: less the rounded rectangle P0 (its center
    // from this one's, its half size), P1 (its radii)
    float d = rrect(v_local, v_half, v_radii);
    float coverage = clamp(0.5 - d / v_p2.x, 0.0, 1.0);
    if (v_p2.y > 0.5 && coverage > 0.0) {
      coverage *= clamp(0.5 + rrect(v_local - v_p0.xy, v_p0.zw, v_p1), 0.0, 1.0);
    }
    out_color = vec4(v_color.rgb, roundEven(v_color.a * coverage * 255.0) / 255.0);
  } else if (v_mode < 2.5) {
    out_color = vec4(v_color.rgb, v_color.a * texture(atlas, v_uv).r);
  } else if (v_mode < 3.5) {
    vec4 t = texture(image, v_uv);
    out_color = vec4(t.rgb, t.a * v_color.a);
  } else if (v_mode < 4.5) {
    // a group, drawn on its own texture (premultiplied: it was clear), at
    // UV on the canvas: its opacity, in the rounded rectangle
    vec2 p = gl_FragCoord.xy + v_origin;
    vec4 t = texelFetch(image, ivec2(floor(p - v_uv)), 0);
    float coverage = v_color.a;
    if (v_p2.y > 0.5) {
      coverage *= clamp(0.5 - rrect(v_local, v_half, v_radii), 0.0, 1.0);
    }
    float alpha = roundEven(coverage * 255.0) / 255.0;
    out_color = t.a > 0.0 ? vec4(t.rgb / t.a, t.a * alpha) : vec4(0.0);
  } else {
    // a gradient (TILES-COLOR-FUNCTION): the tile P0 (x y w h), repeated
    // every P1.xy (0: not); UV the first stop and how many; P2.x the kind
    // (0 linear, 1 radial, 2 conic), P2.y repeating, P2.z t clamped to
    // 0..1; RADII: linear dx dy length, radial cx cy rx ry, conic cx cy angle
    vec2 p = gl_FragCoord.xy + v_origin;
    vec2 u = p - v_p0.xy;
    if (v_p1.x > 0.0) u.x = mod(u.x, v_p1.x);
    if (v_p1.y > 0.0) u.y = mod(u.y, v_p1.y);
    if (u.x < 0.0 || u.x >= v_p0.z || u.y < 0.0 || u.y >= v_p0.w) {
      out_color = vec4(0.0);
    } else {
      float t;
      bool repeating = v_p2.y > 0.5;
      if (v_p2.x < 0.5) {
        t = v_radii.z > 0.0
          ? 0.5 + ((u.x - v_p0.z / 2.0) * v_radii.x + (u.y - v_p0.w / 2.0) * v_radii.y) / v_radii.z
          : 0.0;
      } else if (v_p2.x < 1.5) {
        if (v_radii.z > 0.0 && v_radii.w > 0.0) {
          t = length(vec2((u.x - v_radii.x) / v_radii.z, (u.y - v_radii.y) / v_radii.w));
        } else {
          t = 1e30;
          repeating = false;
        }
      } else {
        float a = degrees(atan(u.x - v_radii.x, -(u.y - v_radii.y)));
        t = mod((a - v_radii.z) / 360.0, 1.0);
      }
      if (v_p2.z > 0.5) t = clamp(t, 0.0, 1.0);
      vec4 c = stops_color(int(v_uv.x), int(v_uv.y), t, repeating);
      out_color = rounded(c.rgb, c.a);
    }
  }
}
