#version 450
layout(location = 0) in vec2 v_uv;
layout(location = 1) in vec4 v_color;
layout(location = 2) in vec2 v_local;
layout(location = 3) in vec2 v_half;
layout(location = 4) in vec4 v_radii;
layout(location = 5) in float v_mode;

layout(location = 0) out vec4 out_color;

layout(set = 2, binding = 0) uniform sampler2D atlas;   // coverage of glyphs (R8)
layout(set = 2, binding = 1) uniform sampler2D image;   // an image (RGBA, straight)

void main() {
  if (v_mode < 0.5) {
    out_color = v_color;
  } else if (v_mode < 1.5) {
    // a rounded rectangle: its signed distance, a pixel of antialiasing
    float r = v_local.x < 0.0 ? (v_local.y < 0.0 ? v_radii.x : v_radii.w)
                              : (v_local.y < 0.0 ? v_radii.y : v_radii.z);
    vec2 q = abs(v_local) - v_half + vec2(r);
    float d = length(max(q, vec2(0.0))) + min(max(q.x, q.y), 0.0) - r;
    out_color = vec4(v_color.rgb, v_color.a * clamp(0.5 - d, 0.0, 1.0));
  } else if (v_mode < 2.5) {
    out_color = vec4(v_color.rgb, v_color.a * texture(atlas, v_uv).r);
  } else {
    vec4 t = texture(image, v_uv);
    out_color = vec4(t.rgb, t.a * v_color.a);
  }
}
