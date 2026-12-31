/* The Earth as a ball, computed pixel by pixel in a shader (one square, no mesh): its textures are those of jeu-3d-globe, read in place. It also cuts itself open.
 * globe() → null without WebGL 2, or { pret(): the textures are there, peindre(L, H, x, y, R, base, o): draws a picture of L × H pixels, the ball at x, y, of radius R ; toile: the picture }
 * base: [east, north, front] unit vectors ; o: { nuit: 0..1, soleil: unit vector, nuages: 0..1, ouvert: 0..1, choix: -1 or the layer shown, from the crust 0 to the inner core 3 } */
const SOMMET = `#version 300 es
in vec2 a; void main() { gl_Position = vec4(a, 0., 1.); }`;
const PIXEL = `#version 300 es
precision highp float; out vec4 sortie;
uniform vec3 vue; uniform float haut; uniform vec3 E, N, F, soleil; uniform float nuit, nuages, ouvert, choix; uniform sampler2D terre, relief, lumieres, ciel;
const float PI = 3.14159265;
vec2 carte(vec3 p) { return vec2(atan(p.x, p.z) / (2. * PI) + .5, .5 - asin(clamp(p.y, -1., 1.)) / PI); }
float bruit(vec3 p) { vec3 i = floor(p), f = fract(p); f = f * f * (3. - 2. * f); float r = 0.; for (int k = 0; k < 8; k++) { vec3 c = vec3(k & 1, (k >> 1) & 1, k >> 2); vec3 w = mix(1. - f, f, c); vec3 h = i + c; r += w.x * w.y * w.z * fract(sin(dot(h, vec3(12.99, 78.23, 37.72))) * 43758.5); } return r; }
vec3 dehors(vec3 q, vec3 cam) {
  vec3 p = q.x * E + q.y * N + q.z * F; vec2 t = carte(p), t2 = vec2(fract(t.x + .5) - .5, t.y); if (fwidth(t2.x) < fwidth(t.x) - 1e-6) t = t2;
  vec3 c = pow(texture(terre, t).rgb, vec3(.86)) * vec3(1.12, 1.13, 1.14);
  float d = 1. / 1024., h = texture(relief, t).r, hx = texture(relief, t + vec2(d, 0.)).r - h, hy = texture(relief, t + vec2(0., d)).r - h; c *= clamp(1. - 2.2 * (hx + hy), .72, 1.25);
  c = mix(c, vec3(1.), texture(ciel, t).r * nuages);
  float l = max(0., dot(q, normalize(vec3(-.45, .5, .75)))); vec3 jour = c * (.44 + .72 * l);
  float s = smoothstep(-.1, .16, dot(p, soleil)); vec3 n = c * vec3(.07, .1, .2) + vec3(1., .78, .42) * pow(texture(lumieres, t).r, 1.3) * 1.5;
  vec3 r = mix(jour, mix(n, c * 1.05, s), nuit); float b = pow(1. - q.z, 3.); return mix(r, vec3(.55, .78, 1.), b * .55);
}
void main() {
  vec2 v = (vec2(gl_FragCoord.x, haut - gl_FragCoord.y) - vue.xy) / vue.z; v.y = -v.y; float r2 = dot(v, v), bord = 1.5 / vue.z; if (r2 > (1. + bord) * (1. + bord)) { sortie = vec4(0.); return; }
  float a = clamp((1. + bord - sqrt(r2)) / bord, 0., 1.), z0 = sqrt(max(0., 1. - r2)); vec3 q = vec3(v, z0);
  vec3 dh = dehors(q, q), c = dh;
  if (ouvert > .001) {
    // a slice leaves, between two planes that share the axis of the ball, leaning a little towards us
    float m = ouvert * 1.02, dec = .2; vec3 ax = normalize(vec3(-.16, 1., .3)), cu = normalize(cross(ax, vec3(-1., 0., .25))); vec3 dr = normalize(cross(ax, cu)); // cu: the front of the slice
    if (cu.z < 0.) cu = -cu; vec3 n1 = sin(m) * cu + cos(m) * dr, n2 = sin(m) * cu - cos(m) * dr; float d1 = dot(n1, q), d2 = dot(n2, q);
    if (d1 > 0. && d2 > 0.) {
      float z1 = n1.z > 0. ? -dot(n1.xy, v) / n1.z : -9., z2 = n2.z > 0. ? -dot(n2.xy, v) / n2.z : -9., z = max(z1, z2); bool un = z1 > z2; float ri = 1220. / 6371.;
      if (z < -z0) { sortie = vec4(0.); return; }
      vec3 p = vec3(v, z); float r = length(p); vec3 k; float co, lu = un ? 1. : .84;
      if (r2 < ri * ri && sqrt(ri * ri - r2) >= z) { vec3 g = vec3(v, sqrt(ri * ri - r2)) / ri; k = mix(vec3(1., .8, .3), vec3(1., .98, .82), .25 + .75 * max(0., dot(g, normalize(vec3(-.4, .6, .8))))); co = 3.; }
      else if (r < ri) { k = vec3(1., .9, .55); co = 3.; }
      else if (r < 3480. / 6371.) { float w = bruit(p * 7. + 1.7 * bruit(p * 9.)); k = mix(vec3(.96, .52, .1), vec3(1., .74, .24), w * .8 + .2 * (1. - r)) * lu; co = 2.; }
      else if (r < 1. - 35. / 6371.) { float w = bruit(p * 5. + 2. * bruit(p * 4.)), f = (r - .546) / .45; k = mix(vec3(.86, .34, .16), vec3(.6, .2, .16), f) * (.86 + .28 * w) * lu; co = 1.; }
      else { k = vec3(.27, .17, .1); co = 0.; }
      if (choix > -.5 && abs(co - choix) > .5) k = mix(k, vec3(.12, .1, .2), .62);
      c = k; float ar = min(abs(z1 - z), abs(z2 - z)); if (ar > 0.) c *= 1. - .25 * exp(-abs(z1 - z2) * 60.) * (co < 2.5 ? 1. : 0.);
    } else if (choix > .5) c = mix(c, vec3(.1, .1, .2), .4);
  }
  sortie = vec4(c * a, a);
}`;
export function globe() {
  const toile = document.createElement('canvas'), g = toile.getContext('webgl2', { premultipliedAlpha: true, preserveDrawingBuffer: true, antialias: false }); if (!g) return null;
  const f = (t, s) => { const o = g.createShader(t); g.shaderSource(o, s); g.compileShader(o); if (!g.getShaderParameter(o, g.COMPILE_STATUS)) throw new Error(g.getShaderInfoLog(o)); return o; }, p = g.createProgram();
  try { g.attachShader(p, f(g.VERTEX_SHADER, SOMMET)); g.attachShader(p, f(g.FRAGMENT_SHADER, PIXEL)); g.linkProgram(p); if (!g.getProgramParameter(p, g.LINK_STATUS)) throw new Error(g.getProgramInfoLog(p)); } catch (e) { console.warn('globe:', e.message); return null; }
  g.useProgram(p); g.bindBuffer(g.ARRAY_BUFFER, g.createBuffer()); g.bufferData(g.ARRAY_BUFFER, new Float32Array([-1, -1, 3, -1, -1, 3]), g.STATIC_DRAW); g.enableVertexAttribArray(0); g.bindAttribLocation(p, 0, 'a'); g.vertexAttribPointer(g.getAttribLocation(p, 'a'), 2, g.FLOAT, false, 0, 0);
  const u = n => g.getUniformLocation(p, n), U = {}; ['vue', 'haut', 'E', 'N', 'F', 'soleil', 'nuit', 'nuages', 'ouvert', 'choix'].forEach(n => { U[n] = u(n); }); let faits = 0, dit = null, perdu = false;
  toile.addEventListener('webglcontextlost', e => { e.preventDefault(); perdu = true; if (dit) dit(); });
  [['terre', 'terre.jpg'], ['relief', 'relief.png'], ['lumieres', 'lumieres.jpg'], ['ciel', 'nuages.jpg']].forEach(([n, file], i) => {
    g.uniform1i(u(n), i); const t = g.createTexture(); g.activeTexture(g.TEXTURE0 + i); g.bindTexture(g.TEXTURE_2D, t); g.texImage2D(g.TEXTURE_2D, 0, g.RGBA, 1, 1, 0, g.RGBA, g.UNSIGNED_BYTE, new Uint8Array(i ? [0, 0, 0, 255] : [40, 90, 150, 255]));
    const im = new Image(); im.onload = () => { if (perdu) return; g.activeTexture(g.TEXTURE0 + i); g.bindTexture(g.TEXTURE_2D, t); g.texImage2D(g.TEXTURE_2D, 0, g.RGBA, g.RGBA, g.UNSIGNED_BYTE, im); g.generateMipmap(g.TEXTURE_2D); g.texParameteri(g.TEXTURE_2D, g.TEXTURE_MIN_FILTER, g.LINEAR_MIPMAP_LINEAR); g.texParameteri(g.TEXTURE_2D, g.TEXTURE_WRAP_S, g.REPEAT); g.texParameteri(g.TEXTURE_2D, g.TEXTURE_WRAP_T, g.CLAMP_TO_EDGE); faits++; if (dit) dit(); }; im.onerror = () => { faits++; }; im.src = new URL('../jeu-3d-globe/textures/' + file, import.meta.url).href;
  });
  return {
    toile, pret: () => faits > 3, quand(h) { dit = h; }, get perdu() { return perdu; },
    peindre(L, H, x, y, R, b, o) { if (toile.width !== L || toile.height !== H) { toile.width = L; toile.height = H; } g.viewport(0, 0, L, H); g.disable(g.SCISSOR_TEST); g.clear(g.COLOR_BUFFER_BIT); const q = R + 3, x0 = Math.max(0, Math.floor(x - q)), x1 = Math.min(L, Math.ceil(x + q)), y0 = Math.max(0, Math.floor(H - y - q)), y1 = Math.min(H, Math.ceil(H - y + q)); if (x1 <= x0 || y1 <= y0) return; g.enable(g.SCISSOR_TEST); g.scissor(x0, y0, x1 - x0, y1 - y0); g.uniform3f(U.vue, x, y, R); g.uniform1f(U.haut, H); g.uniform3fv(U.E, b[0]); g.uniform3fv(U.N, b[1]); g.uniform3fv(U.F, b[2]); g.uniform3fv(U.soleil, o.soleil); g.uniform1f(U.nuit, o.nuit); g.uniform1f(U.nuages, o.nuages); g.uniform1f(U.ouvert, o.ouvert); g.uniform1f(U.choix, o.choix); g.drawArrays(g.TRIANGLES, 0, 3); }
  };
}
/** Longitude and latitude in degrees → unit vector (x east of 0°… : the same axes as the shader: y the north, z the meridian 0). */
export const vers = (lat, lon) => { const r = Math.PI / 180, c = Math.cos(lat * r); return [c * Math.sin(lon * r), Math.sin(lat * r), c * Math.cos(lon * r)]; };
export const base = (lat, lon) => { const r = Math.PI / 180, a = lat * r, o = lon * r; return [[Math.cos(o), 0, -Math.sin(o)], [-Math.sin(a) * Math.sin(o), Math.cos(a), -Math.sin(a) * Math.cos(o)], [Math.cos(a) * Math.sin(o), Math.sin(a), Math.cos(a) * Math.cos(o)]]; };
