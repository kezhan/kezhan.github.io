/* La Terre des films : une boule éclairée d'un seul côté, tournée comme on veut. Côtes de Natural Earth (domaine public) ; les images sont celles de jeu-3d-globe.
 *   Globe.peindre(c, x, y, r, { lon, lat, penche, soleil: [x, y, z], nuages })
 *   lon, lat : l'endroit de la Terre qui nous fait face, en degrés ; penche : l'axe tourné dans l'image, en degrés (vers la droite) ; soleil : d'où vient la lumière, dans l'image (x à droite, y en haut, z vers nous)
 *   Globe.point(lon, lat, etat) -> [x, y, devant]   où tombe un lieu, le rayon valant 1 (y vers le bas)   Globe.jour(lon, lat, etat) : 1 en plein soleil, 0 au bord de la nuit, -1 au milieu de la nuit
 * Avec WebGL, chaque point est calculé par la carte graphique ; sans WebGL, un dessin plus petit, agrandi, gardé tant que rien ne bouge. */
(function (racine) {
  'use strict';
  var DOC = typeof document !== 'undefined', D = Math.PI / 180, OU = '../jeu-3d-globe/textures/', im = {}, gl = null, toile = null, U = {}, pret = 0, petit = null, prof = null, cle = '', essaye = false;
  function base(e) { var a = (e.lat || 0) * D, b = (e.penche || 0) * D, l = (e.lon || 0) * D; return { sa: Math.sin(a), ca: Math.cos(a), sb: Math.sin(b), cb: Math.cos(b), l: l }; }
  function vecteur(lon, lat, e) { var B = base(e), p = lat * D, l = lon * D - B.l, x = Math.cos(p) * Math.sin(l), y = Math.sin(p), z = Math.cos(p) * Math.cos(l), y2 = y * B.ca - z * B.sa, z2 = y * B.sa + z * B.ca; return [x * B.cb + y2 * B.sb, -x * B.sb + y2 * B.cb, z2]; }
  function point(lon, lat, e) { var v = vecteur(lon, lat, e); return [v[0], -v[1], v[2]]; }
  function unite(s) { var n = Math.hypot(s[0], s[1], s[2]); return [s[0] / n, s[1] / n, s[2] / n]; }
  function jour(lon, lat, e) { var v = vecteur(lon, lat, e), s = unite(e.soleil); return v[0] * s[0] + v[1] * s[1] + v[2] * s[2]; }
  function charger() { if (essaye || !DOC) return; essaye = true; ['terre', 'lumieres', 'nuages'].forEach(function (n) { var i = im[n] = new Image(); i.decoding = 'async'; i.onload = function () { pret++; if (pret === 3) monter(); }; i.src = OU + n + '.jpg'; }); }
  var S0 = 'attribute vec2 a; varying vec2 v; void main() { v = a; gl_Position = vec4(a, 0., 1.); }';
  var S1 = ['precision highp float; varying vec2 v; uniform sampler2D T, N, G; uniform vec3 s; uniform vec4 b; uniform float l, px, nu;',
    'void main() { float r = length(v); if (r > 1.) { gl_FragColor = vec4(0.); return; } float z = sqrt(1. - r * r); vec3 n = vec3(v, z); float x = v.x * b.w - v.y * b.z, y2 = v.x * b.z + v.y * b.w, y = y2 * b.y + z * b.x, z1 = -y2 * b.x + z * b.y;',
    ' float lon = atan(x, z1) + l; vec2 u = vec2(fract(lon / 6.2831853 + .5), .5 - asin(clamp(y, -1., 1.)) / 3.14159265); vec3 t = texture2D(T, u).rgb; float nb = texture2D(G, vec2(fract(u.x + nu), u.y)).r; float d = dot(n, s), j = smoothstep(-.07, .2, d);',
    ' float mer = smoothstep(.0, .16, t.b - t.r); vec3 h = normalize(s + vec3(0., 0., 1.)); vec3 c = pow(t, vec3(.86)) * 1.12; c = mix(c, vec3(1.), nb * .62); c *= .34 + .86 * max(d, 0.); c += mer * (1. - nb) * .38 * pow(max(dot(n, h), 0.), 26.);',
    ' vec3 nuit = t * vec3(.05, .07, .15) + texture2D(N, u).rgb * vec3(1.15, .85, .45) * (1. - nb * .4); c = mix(nuit, c, j); c += vec3(.95, .42, .16) * .16 * exp(-pow((d - .03) * 9., 2.)); c += vec3(.35, .62, 1.) * pow(1. - z, 2.6) * (.12 + .85 * smoothstep(-.2, .5, d));',
    ' float bord = 1. - smoothstep(1. - 2.5 * px, 1. - .3 * px, r); gl_FragColor = vec4(c * bord, bord); }'].join('\n');
  function monter() {
    toile = document.createElement('canvas'); if (!/[?&]sansgl/.test(location.search)) try {
      gl = toile.getContext('webgl', { alpha: true, premultipliedAlpha: true, depth: false, antialias: false }); var p = gl.createProgram(); [[gl.VERTEX_SHADER, S0], [gl.FRAGMENT_SHADER, S1]].forEach(function (q) { var o = gl.createShader(q[0]); gl.shaderSource(o, q[1]); gl.compileShader(o); if (!gl.getShaderParameter(o, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(o)); gl.attachShader(p, o); }); gl.linkProgram(p); if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error('lien'); gl.useProgram(p);
      gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer()); gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1, -1, 3, -1, -1, 3]), gl.STATIC_DRAW); var a = gl.getAttribLocation(p, 'a'); gl.enableVertexAttribArray(a); gl.vertexAttribPointer(a, 2, gl.FLOAT, false, 0, 0); 'T N G s b l px nu'.split(' ').forEach(function (n) { U[n] = gl.getUniformLocation(p, n); });
      ['terre', 'lumieres', 'nuages'].forEach(function (n, i) { gl.activeTexture(gl.TEXTURE0 + i); gl.bindTexture(gl.TEXTURE_2D, gl.createTexture()); gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGB, gl.RGB, gl.UNSIGNED_BYTE, im[n]); gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.LINEAR); gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.LINEAR); gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.REPEAT); gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE); gl.uniform1i(U['TNG'[i]], i); });
      toile.addEventListener('webglcontextlost', function (e) { e.preventDefault(); gl = null; toile = document.createElement('canvas'); lire(); }); return;
    } catch (e) { gl = null; toile = document.createElement('canvas'); } lire();
  }
  function lire() { petit = {}; Object.keys(im).forEach(function (n) { var k = document.createElement('canvas'), c; k.width = 512; k.height = 256; c = k.getContext('2d', { willReadFrequently: true }); c.drawImage(im[n], 0, 0, 512, 256); petit[n] = c.getImageData(0, 0, 512, 256).data; }); }
  function aLaMain(e, s) {
    var n = 200, id = [e.lon, e.lat, e.penche, s, e.nuages].map(function (v) { return Array.isArray(v) ? v.map(function (q) { return q.toFixed(2); }).join() : (v || 0).toFixed(1); }).join('/'); if (id === cle) return; cle = id; toile.width = toile.height = n; var c = toile.getContext('2d'), I = c.createImageData(n, n), q = I.data, B = base(e), T = petit.terre, N = petit.lumieres, G = petit.nuages, i, j;
    if (!prof) { prof = new Float32Array(n * n); for (j = 0; j < n; j++) for (i = 0; i < n; i++) { var a = (i + 0.5) / n * 2 - 1, b = 1 - (j + 0.5) / n * 2; prof[j * n + i] = 1 - a * a - b * b; } }
    for (j = 0; j < n; j++) for (i = 0; i < n; i++) {
      var o = j * n + i, h = prof[o]; if (h <= 0) continue; var x = (i + 0.5) / n * 2 - 1, y = 1 - (j + 0.5) / n * 2, z = Math.sqrt(h), x1 = x * B.cb - y * B.sb, y2 = x * B.sb + y * B.cb, y1 = y2 * B.ca + z * B.sa, z1 = -y2 * B.sa + z * B.ca, u = ((Math.atan2(x1, z1) + B.l) / 6.2831853 + 20.5) % 1, w = Math.min(255, Math.floor((0.5 - Math.asin(Math.max(-1, Math.min(1, y1))) / Math.PI) * 256)), k = (w * 512 + Math.floor(u * 512)) * 4, g = (w * 512 + Math.floor(((u + (e.nuages || 0)) % 1) * 512)) * 4, d = x * s[0] + y * s[1] + z * s[2], l = Math.max(0, Math.min(1, (d + 0.07) / 0.27)), nb = G[g] / 255, f = 0.36 + 0.9 * Math.max(0, d), bord = Math.pow(1 - z, 2.6) * 200 * (0.12 + 0.85 * l), m = o * 4; l = l * l * (3 - 2 * l);
      for (var r = 0; r < 3; r++) { var jr = (T[k + r] * 1.1 * (1 - nb * 0.62) + 255 * nb * 0.62) * f, nt = T[k + r] * [0.05, 0.07, 0.15][r] + N[k + r] * [1.15, 0.85, 0.45][r]; q[m + r] = nt + (jr - nt) * l + bord * [0.35, 0.62, 1][r]; } q[m + 3] = Math.min(255, h * 9000);
    } c.putImageData(I, 0, 0);
  }
  function peindre(c, x, y, r, e) {
    charger(); var s = unite(e.soleil), g = c.createRadialGradient(x, y, r * 0.96, x, y, r * 1.16); g.addColorStop(0, 'rgba(110,176,255,.55)'); g.addColorStop(0.25, 'rgba(110,176,255,.2)'); g.addColorStop(1, 'rgba(110,176,255,0)'); c.fillStyle = g; c.beginPath(); c.arc(x + s[0] * r * 0.03, y - s[1] * r * 0.03, r * 1.16, 0, 7); c.fill();
    if (!DOC || pret < 3 || !toile) { c.fillStyle = '#2f6fae'; c.beginPath(); c.arc(x, y, r, 0, 7); c.fill(); return; }
    if (gl) { var n = Math.min(900, Math.max(64, Math.round(2 * r * (racine.Pinceau ? racine.Pinceau.k : 1)))); n += n % 2; if (toile.width !== n) toile.width = toile.height = n; var B = base(e); gl.viewport(0, 0, n, n); gl.clearColor(0, 0, 0, 0); gl.clear(gl.COLOR_BUFFER_BIT); gl.uniform3f(U.s, s[0], s[1], s[2]); gl.uniform4f(U.b, B.sa, B.ca, B.sb, B.cb); gl.uniform1f(U.l, B.l); gl.uniform1f(U.px, 2 / n); gl.uniform1f(U.nu, (e.nuages || 0) % 1); gl.drawArrays(gl.TRIANGLES, 0, 3); }
    else aLaMain(e, s); c.drawImage(toile, x - r, y - r, 2 * r, 2 * r);
  }
  var G = { peindre: peindre, point: point, jour: jour, charger: charger, etat: function () { return { gl: !!gl, pret: pret }; } }; if (typeof module !== 'undefined') module.exports = G; else racine.Globe = G;
})(typeof window === 'undefined' ? this : window);
