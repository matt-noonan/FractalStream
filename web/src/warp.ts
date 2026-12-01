// Moving a picture of one view of the sphere, or of the hyperbolic plane,
// to another, until that's drawn: in WebGL, each time the viewer's drawn.
// Where each point goes is the engine's to say (see "moved" in
// protocol.ts): the shader does as the core's reprojectPoint
// (Actor.Viewer.Reprojection), as the desktop does pixel by pixel.

export interface WarpView { cx: number; cy: number; px: number; py: number }
/** (the plane's: the screen plane just moved and scaled, whatever it shows) */
export type WarpKind = "sphere" | "disk" | "halfPlane" | "plane";

const vertex = `#version 300 es
in vec2 p;
void main() { gl_Position = vec4(p, 0.0, 1.0); }`;

// (premultiplied colors)
const fragment = `#version 300 es
precision highp float;
uniform vec4 to;       // the new view: center, pixel size
uniform vec2 size;     // the window's
uniform vec4 from;     // the picture's view
uniform vec2 picture;  // its size
uniform vec2 a, b, c, d;  // the map: (a z + b) / (c z + d)
uniform int kind;      // 0 the sphere, 1 the disk, 2 the half-plane, 3 the plane
uniform float shading;
uniform bool part;     // a render going on: only what it's drawn
uniform sampler2D image;
uniform sampler2D qualities;  // how good each place is, if it varies
uniform float quality;        // else (or 0, if it does)
uniform bool asQuality;       // draw how good it is, not the picture
out vec4 color;
const vec4 background = vec4(vec3(48.0 / 255.0), 1.0);
vec2 cmul(vec2 u, vec2 v) { return vec2(u.x * v.x - u.y * v.y, u.x * v.y + u.y * v.x); }
// (see globeLight, in Actor.Viewer.Sphere)
float light(vec2 p) {
  vec3 l = vec3(-1.0, 1.0, 1.5) / sqrt(4.25);
  float z = sqrt(max(0.0, 1.0 - dot(p, p)));
  return 1.0 - shading * (1.0 - (dot(l, vec3(p, z)) + 1.0) / 2.0);
}
void main() {
  vec2 s = to.xy + (gl_FragCoord.xy - size / 2.0) * to.zw;
  vec4 off = part ? vec4(0.0) : background;
  // (where nothing's known: on the globe, as off it)
  vec4 undrawn = part ? vec4(0.0) : kind == 0 ? background : vec4(vec3(128.0 / 255.0), 1.0);
  bool on = kind == 3 || (kind == 2 ? s.y > 0.0 : dot(s, s) < 1.0);
  if (!on) { color = off; return; }
  vec2 o;
  float relit = 1.0, scale;
  if (kind == 3) {
    o = s;
    scale = 1.0;
  } else if (kind == 0) {
    // (see applyGlobeReprojection, in Actor.Viewer.Sphere)
    float v = 1.0 + sqrt(max(0.0, 1.0 - dot(s, s)));
    vec2 A = cmul(a, s) + b * v, B = cmul(c, s) + d * v;
    float na = dot(A, A), nb = dot(B, B);
    o = 2.0 * vec2(dot(A, B), A.y * B.x - A.x * B.y) / (na + nb);
    const float rim = 0.985;
    float r = length(o);
    bool seen = nb >= na;
    float z = sqrt(max(0.0, 1.0 - dot(s, s))), oz = sqrt(max(0.0, 1.0 - r * r));
    // (see mostStretched and standInRadius, in Actor.Viewer.Reprojection)
    bool shown = seen && r <= rim && oz * 3.0 >= z;
    if (!shown && (part || !seen || r <= rim || dot(s, s) < 0.96 * 0.96)) { color = undrawn; return; }
    if (r > rim) o *= rim / r;
    relit = light(s) / max(1e-6, light(o));
    scale = 2.0 * v / (na + nb) * (oz >= z ? 1.0 : oz / z);
  } else {
    vec2 A = cmul(a, s) + b, B = cmul(c, s) + d;
    o = vec2(dot(A, B), A.y * B.x - A.x * B.y) / dot(B, B);
    scale = 1.0 / dot(B, B);
  }
  scale *= to.z / from.z;
  vec2 at = (o - from.xy) / from.zw;
  at = vec2(at.x / picture.x + 0.5, 0.5 - at.y / picture.y);
  if (any(lessThan(at, vec2(0.0))) || any(greaterThan(at, vec2(1.0)))) { color = undrawn; return; }
  vec4 t = texture(image, at);
  if (part) {
    // (see worthKeeping, in Actor.Viewer.Reprojection)
    float q = (quality > 0.0 ? quality : texture(qualities, at).r) * scale;
    if (q * 1.5 < 0.25 || (asQuality && t.a == 0.0)) { color = vec4(0.0); return; }
    if (asQuality) { color = vec4(vec3(min(1.0, q)), 1.0); return; }
  }
  color = vec4(min(t.rgb * relit, vec3(t.a)), t.a);
}`;

interface Context {
  canvas: HTMLCanvasElement;
  gl: WebGL2RenderingContext;
  uniform: (name: string) => WebGLUniformLocation | null;
}

// (undefined: not tried yet; null: there's no WebGL)
let context: Context | null | undefined;
/** The last few pictures used, as textures (the latest last), and which of
    their contents those are. */
const textures = new Map<HTMLCanvasElement, { texture: WebGLTexture; version: number }>();
const keep = 16;

function start(): Context | null {
  const canvas = document.createElement("canvas");
  canvas.width = canvas.height = 1;
  const gl = canvas.getContext("webgl2", { antialias: false, depth: false });
  if (!gl) return null;
  const program = gl.createProgram()!;
  for (const [type, source] of [[gl.VERTEX_SHADER, vertex], [gl.FRAGMENT_SHADER, fragment]] as const) {
    const s = gl.createShader(type)!;
    gl.shaderSource(s, source);
    gl.compileShader(s);
    if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) { console.warn(gl.getShaderInfoLog(s)); return null; }
    gl.attachShader(program, s);
  }
  gl.bindAttribLocation(program, 0, "p");
  gl.linkProgram(program);
  if (!gl.getProgramParameter(program, gl.LINK_STATUS)) { console.warn(gl.getProgramInfoLog(program)); return null; }
  gl.useProgram(program);
  gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer());
  gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1, -1, 3, -1, -1, 3]), gl.STATIC_DRAW);
  gl.enableVertexAttribArray(0);
  gl.vertexAttribPointer(0, 2, gl.FLOAT, false, 0, 0);
  gl.pixelStorei(gl.UNPACK_PREMULTIPLY_ALPHA_WEBGL, true);
  // (started again when it's next wanted)
  canvas.addEventListener("webglcontextlost", () => { context = undefined; textures.clear(); });
  return { canvas, gl, uniform: (name) => gl.getUniformLocation(program, name) };
}

function bind(gl: WebGL2RenderingContext, image: HTMLCanvasElement, version: number, unit: number) {
  gl.activeTexture(gl.TEXTURE0 + unit);
  let t = textures.get(image);
  textures.delete(image);
  if (!t) {
    for (const [old, { texture }] of textures) {
      if (textures.size < keep) break;
      gl.deleteTexture(texture);
      textures.delete(old);
    }
    t = { texture: gl.createTexture()!, version: -1 };
  }
  textures.set(image, t);
  gl.bindTexture(gl.TEXTURE_2D, t.texture);
  if (t.version !== version) {
    t.version = version;
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, image);
    for (const [k, v] of [[gl.TEXTURE_MIN_FILTER, unit ? gl.NEAREST : gl.LINEAR], [gl.TEXTURE_MAG_FILTER, unit ? gl.NEAREST : gl.LINEAR],
                          [gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE], [gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE]] as const)
      gl.texParameteri(gl.TEXTURE_2D, k, v);
  }
}

/** Draw a picture (of a view; its contents' version) over a whole canvas
    (showing a view now), moved by a map. Only what it has drawn, if it's a
    part of one, and where it's good enough, going by its quality (see
    coarseQuality, in Actor.Viewer.Reprojection), the same all over or (an
    image) not; as that, if it's asked for. False if it can't be: there's no WebGL, or the view's so
    deep that its points are too close together for it. */
export function warp(ctx: CanvasRenderingContext2D, kind: WarpKind, map: number[], shading: number,
                     image: HTMLCanvasElement, version: number, from: WarpView, to: WarpView,
                     W: number, H: number, part: boolean, quality: number | HTMLCanvasElement = 1, asQuality = false): boolean {
  if (kind === "plane") {
    // (in the new view's pixels, about its center: at any depth)
    from = { cx: (from.cx - to.cx) / to.px, cy: (from.cy - to.cy) / to.py, px: from.px / to.px, py: from.py / to.py };
    to = { cx: 0, cy: 0, px: 1, py: 1 };
  } else if (Math.min(from.px, from.py, to.px, to.py) < 2e-6) return false;
  if (context === undefined) context = start();
  if (!context || context.gl.isContextLost()) return false;
  const { canvas, gl, uniform } = context;
  if (canvas.width < W || canvas.height < H) {
    canvas.width = Math.max(canvas.width, W);
    canvas.height = Math.max(canvas.height, H);
  }
  if (typeof quality !== "number") bind(gl, quality, 0, 1);
  bind(gl, image, version, 0);
  gl.uniform1i(uniform("image"), 0);
  gl.uniform1i(uniform("qualities"), 1);
  gl.uniform1f(uniform("quality"), typeof quality === "number" ? quality : 0);
  gl.uniform1i(uniform("asQuality"), asQuality ? 1 : 0);
  gl.viewport(0, 0, W, H);
  gl.clearColor(0, 0, 0, 0);
  gl.clear(gl.COLOR_BUFFER_BIT);
  gl.uniform4f(uniform("to"), to.cx, to.cy, to.px, to.py);
  gl.uniform2f(uniform("size"), W, H);
  gl.uniform4f(uniform("from"), from.cx, from.cy, from.px, from.py);
  gl.uniform2f(uniform("picture"), image.width, image.height);
  ["a", "b", "c", "d"].forEach((n, k) => gl.uniform2f(uniform(n), map[2 * k], map[2 * k + 1]));
  gl.uniform1i(uniform("kind"), ["sphere", "disk", "halfPlane", "plane"].indexOf(kind));
  gl.uniform1f(uniform("shading"), shading);
  gl.uniform1i(uniform("part"), part ? 1 : 0);
  gl.drawArrays(gl.TRIANGLES, 0, 3);
  // (the bottom left of its canvas)
  ctx.drawImage(canvas, 0, canvas.height - H, W, H, 0, 0, W, H);
  return true;
}

/** A map then another's inverse, as maps: with both from one view (the new
    one), from the second's to the first's. */
export function between(first: number[], second: number[]): number[] {
  const [a, b, c, d] = [0, 2, 4, 6].map((k) => [first[k], first[k + 1]]);
  const [e, f, g, h] = [0, 2, 4, 6].map((k) => [second[k], second[k + 1]]);
  const mul = ([x, y]: number[], [u, v]: number[]) => [x * u - y * v, x * v + y * u];
  const sub = ([x, y]: number[], [u, v]: number[]) => [x - u, y - v];
  // (their determinants are 1: the inverse of (e f; g h) is (h -f; -g e))
  return [sub(mul(a, h), mul(b, g)), sub(mul(b, e), mul(a, f)), sub(mul(c, h), mul(d, g)), sub(mul(d, e), mul(c, f))].flat();
}

export const unmoved = [1, 0, 0, 0, 0, 0, 1, 0];

/** Whether a map moves nothing (the matrix is the identity, or minus it). */
export function moves(map: number[]): boolean {
  const s = Math.sign(map[0]) || 1;
  return [1, 0, 0, 0, 0, 0, 1, 0].some((v, k) => Math.abs(s * map[k] - v) > 1e-9);
}
