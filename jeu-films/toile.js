/* La toile vivante : une vraie image, que l'on peut approcher, éclairer, faire onduler ou séparer en plans, sans jamais toucher au fichier.
 * Tout passe par un seul rectangle WebGL ; sans WebGL, une toile simple garde la caméra et la lumière.
 *   var T = Toile(canvas) ; T.image(img, masque) ; T.taille(l, h, bas, haut, d) ; T.peindre(etat, temps)
 * etat, en points de l'image d'origine :
 *   vue [x0, y0, x1, y1]   le rectangle que l'on doit voir en entier          cadre 0..1     le cadre doré autour de l'œuvre
 *   relief 0..1            sépare les plans dessinés dans le masque           biais -1..1    d'où l'on regarde (le relief glisse)
 *   tourb [[x, y, r, f]]   des tourbillons : l'image y coule en rond (12)     souffle [dx, dy] ce qui est dans « flux » du masque glisse sans fin
 *   pousse [[x, y, r, dx, dy, a]]  une zone douce déplacée, ou tournée de a (8)
 *   lampe [x, y, r, noir]  une lumière ; noir : ce qui reste éteint autour    braise 0..1    la flamme tremble
 *   sansBleu, gris, noir   0..1                                               flou 0..1
 * masque : { plans: [[profondeur, [x, y, x, y, …]]], flux: [[x, y, …]] }, de simples polygones ; leurs bords sont fondus. */
(function (racine) {
  'use strict';
  var NT = 12, NP = 8;
  var SOMMET = 'attribute vec2 a; void main() { gl_Position = vec4(a, 0., 1.); }';
  var FRAGMENT = [
    'precision highp float;',
    'uniform sampler2D img, msk, fnd; uniform vec2 res, dim; uniform vec3 cam; uniform float t, relief, biais, cadre, braise, sansBleu, gris, noir, flou, ech;',
    'uniform vec2 souffle; uniform vec4 lampe; uniform int nt, np; uniform vec4 tourb[' + NT + '], pousse[' + NP + ']; uniform vec2 angle[' + NP + '];',
    'vec3 lire(vec2 p) { vec2 u = clamp(p / dim, .001, .999); if (flou < .01) return texture2D(img, u).rgb; vec2 e = flou * 7. / dim; return (texture2D(img, u).rgb * 2. + texture2D(img, u + e).rgb + texture2D(img, u - e).rgb + texture2D(img, u + vec2(e.x, -e.y)).rgb + texture2D(img, u + vec2(-e.x, e.y)).rgb + texture2D(img, u + vec2(0., 1.6 * e.y)).rgb + texture2D(img, u - vec2(0., 1.6 * e.y)).rgb + texture2D(img, u + vec2(1.6 * e.x, 0.)).rgb + texture2D(img, u - vec2(1.6 * e.x, 0.)).rgb) / 10.; }',
    'void main() {',
    '  vec2 e = vec2(gl_FragCoord.x, res.y - gl_FragCoord.y), p = cam.xy + e * cam.z, q = p; vec3 c;',
    '  vec2 dehors = max(-p, p - dim); float d = max(dehors.x, dehors.y);',
    '  if (d > 0.) {',
    '    float l = 26. * ech, o = length(max(dehors, 0.)); vec3 mur = mix(texture2D(fnd, (e / res - .5) * .8 + .5).rgb * .3 + .015, vec3(.115, .098, .125), cadre) * (1.15 - .75 * length(e / res - vec2(.5, .42)));',
    '    mur *= 1. - cadre * .75 * smoothstep(5.5 * l, 0., length(max(dehors + vec2(0., -l * .6), 0.)));',
    '    float b = d / l, or = .5 + .5 * sin(b * 9.4 + .8); vec2 cote = dehors.x > dehors.y ? vec2(sign(p.x), 0.) : vec2(0., sign(p.y)); float jour = .72 - .3 * cote.y - .16 * cote.x;',
    '    vec3 bois = mix(vec3(.36, .22, .06), vec3(.96, .77, .38), or) * jour; if (b > .84) bois *= .62;',
    '    c = b < 1. ? mix(mur, bois, cadre) : mur; if (lampe.z > 0.) c *= 1. - lampe.w; c *= 1. - .8 * noir; gl_FragColor = vec4(c, 1.); return;',
    '  }',
    '  if (relief > 0.) { float z = texture2D(msk, p / dim).r; z = texture2D(msk, (p + vec2(biais * (z - .5) * 60. * relief * ech, 0.)) / dim).r; q.x += biais * (z - .5) * 60. * relief * ech; }',
    '  for (int i = 0; i < ' + NP + '; i++) { if (i >= np) break; vec4 a = pousse[i]; vec2 v = q - a.xy; float f = smoothstep(1., 0., length(v) / a.z); f *= f * (3. - 2. * f); float g = angle[i].y * f; q = a.xy + mat2(cos(g), -sin(g), sin(g), cos(g)) * v - vec2(a.w, angle[i].x) * f; }',
    '  vec2 v = vec2(0.);',
    '  for (int i = 0; i < ' + NT + '; i++) { if (i >= nt) break; vec4 a = tourb[i]; vec2 r = q - a.xy; float k = length(r) / a.z; if (k < 1.) { float f = (1. - k) * (1. - k) * (1. + 2. * k); v += vec2(-r.y, r.x) / a.z * a.w * f; } }',
    '  if (souffle.x != 0. || souffle.y != 0.) v += souffle * texture2D(msk, q / dim).g;',
    '  if (v.x != 0. || v.y != 0.) { float f1 = fract(t * .16), f2 = fract(f1 + .5), m = abs(2. * f1 - 1.); c = mix(lire(q - v * (f1 - .5)), lire(q - v * (f2 - .5)), m); } else c = lire(q);',
    '  if (sansBleu > 0.) { float b = clamp((c.b - max(c.r, c.g * .9)) * 7., 0., 1.); c = mix(c, vec3(dot(c, vec3(.3, .59, .11))) * vec3(1.02, 1., .97), b * sansBleu); }',
    '  if (gris > 0.) c = mix(c, vec3(dot(c, vec3(.3, .59, .11))), gris);',
    '  if (lampe.z > 0.) { float tr = braise * (.05 * sin(t * 11.) + .035 * sin(t * 17.3 + 1.) + .03 * sin(t * 5.1)); vec2 r = p - lampe.xy + braise * lampe.z * .035 * vec2(sin(t * 7.7), cos(t * 9.1)); float k = length(r) / (lampe.z * (1. + tr)); float l = 1. - smoothstep(.12, 1., k); vec3 f = mix(vec3(1.), vec3(1.16, .95, .7), braise); c *= mix(vec3(1. - lampe.w), f * (1.04 + tr), l); }',
    '  c *= 1. - noir; vec2 h = e / res - .5; c *= 1. - .34 * dot(h, h) * (1. - cadre); gl_FragColor = vec4(c, 1.);',
    '}'].join('\n');

  function Toile(canvas, sansGL) {
    var S = { gl: null, l: 300, h: 200, haut: 0, bas: 0, d: 1, img: null, dim: [1, 1], k: 1, ox: 0, oy: 0 }, gl = null, prog, U = {}, tex, texM, texF, c2 = null, masque0;
    function ombre(type, s) { var o = gl.createShader(type); gl.shaderSource(o, s); gl.compileShader(o); if (!gl.getShaderParameter(o, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(o) || 'contexte perdu'); return o; }
    function texture() { var x = gl.createTexture(); gl.bindTexture(gl.TEXTURE_2D, x); [[gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE], [gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE], [gl.TEXTURE_MIN_FILTER, gl.LINEAR], [gl.TEXTURE_MAG_FILTER, gl.LINEAR]].forEach(function (p) { gl.texParameteri(gl.TEXTURE_2D, p[0], p[1]); }); return x; }
    function monter() {
      gl = canvas.getContext('webgl', { alpha: false, antialias: false, depth: false, powerPreference: 'low-power' }); if (!gl) return false;
      try {
        prog = gl.createProgram(); gl.attachShader(prog, ombre(gl.VERTEX_SHADER, SOMMET)); gl.attachShader(prog, ombre(gl.FRAGMENT_SHADER, FRAGMENT)); gl.linkProgram(prog); if (!gl.getProgramParameter(prog, gl.LINK_STATUS)) throw new Error('lien');
        gl.useProgram(prog); gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer()); gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1, -1, 3, -1, -1, 3]), gl.STATIC_DRAW); var a = gl.getAttribLocation(prog, 'a'); gl.enableVertexAttribArray(a); gl.vertexAttribPointer(a, 2, gl.FLOAT, false, 0, 0);
        U = {}; 'img msk fnd res dim cam t relief biais cadre braise sansBleu gris noir flou ech souffle lampe nt np tourb pousse angle'.split(' ').forEach(function (n) { U[n] = gl.getUniformLocation(prog, n); });
        tex = texture(); texM = texture(); texF = texture(); gl.uniform1i(U.fnd, 2); gl.uniform1i(U.img, 0); gl.uniform1i(U.msk, 1); return true;
      } catch (e) { gl = null; return false; }
    }
    if (!sansGL && !monter()) { var neuf = canvas.cloneNode(false); if (canvas.parentNode) canvas.parentNode.replaceChild(neuf, canvas); canvas = neuf; gl = null; }
    if (!gl) c2 = canvas.getContext('2d'); S.gl = gl; S.canvas = canvas; S.perdue = false;
    canvas.addEventListener('webglcontextlost', function (e) { e.preventDefault(); S.perdue = true; }); canvas.addEventListener('webglcontextrestored', function () { S.perdue = false; if (monter() && S.img) S.image(S.img, masque0, S.dim); });

    function masquer(m) {      // un petit dessin des plans (rouge) et de ce qui coule (vert), étiré : ses bords sont fondus sans filtre
      var L = 160, H = Math.max(8, Math.round(L * S.dim[1] / S.dim[0])), k = document.createElement('canvas'), c = k.getContext('2d'), r = L / S.dim[0]; k.width = L; k.height = H; c.fillStyle = 'rgb(128,0,0)'; c.fillRect(0, 0, L, H);
      function poly(p) { c.beginPath(); for (var i = 0; i < p.length; i += 2) c.lineTo(p[i] * r, p[i + 1] * r); c.closePath(); c.fill(); c.stroke(); } if (!m) return k; c.lineJoin = 'round'; c.lineWidth = 2;
      (m.plans || []).forEach(function (q) { c.fillStyle = c.strokeStyle = 'rgb(' + Math.round(q[0] * 255) + ',0,0)'; poly(q[1]); }); c.globalCompositeOperation = 'lighter'; c.lineWidth = 0.1; (m.flux || []).forEach(function (q) { c.fillStyle = c.strokeStyle = 'rgb(0,255,0)'; poly(q); });
      var p = document.createElement('canvas'), d = p.getContext('2d'); p.width = L / 2; p.height = Math.round(H / 2); d.imageSmoothingQuality = 'high'; d.drawImage(k, 0, 0, p.width, p.height); c.globalCompositeOperation = 'source-over'; c.drawImage(p, 0, 0, L, H); return k;
    }
    S.image = function (img, m, dim) {
      S.img = img; masque0 = m; S.dim = dim || [img.naturalWidth, img.naturalHeight]; if (!gl) return;
      var p = document.createElement('canvas'), r = document.createElement('canvas'); p.width = p.height = 48; p.getContext('2d').drawImage(img, 0, 0, 48, 48); r.width = r.height = 12; r.getContext('2d').drawImage(p, 0, 0, 12, 12);      // l'image, très floue, éclaire la salle autour d'elle
      gl.activeTexture(gl.TEXTURE2); gl.bindTexture(gl.TEXTURE_2D, texF); gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGB, gl.RGB, gl.UNSIGNED_BYTE, r); gl.activeTexture(gl.TEXTURE1); gl.bindTexture(gl.TEXTURE_2D, texM); gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, masquer(m)); gl.activeTexture(gl.TEXTURE0); gl.bindTexture(gl.TEXTURE_2D, tex); gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGB, gl.RGB, gl.UNSIGNED_BYTE, img);
    };
    // la place de l'image : l, h la scène en points d'écran ; haut et bas, ce que couvrent les boutons ; d, la finesse
    S.taille = function (l, h, haut, bas, d) { S.l = l; S.h = h; S.haut = haut; S.bas = bas; S.d = d; var w = Math.max(1, Math.round(l * d)), v = Math.max(1, Math.round(h * d)); if (canvas.width !== w || canvas.height !== v) { canvas.width = w; canvas.height = v; } };
    // la caméra ne sort pas de l'image quand elle peut l'éviter (libre: 1 pour l'y autoriser, 0.5 à mi-chemin)
    S.cadrer = function (v, libre) { var m = 10, H = Math.max(60, S.h - S.haut - S.bas), k = Math.min((S.l - 2 * m) / (v[2] - v[0]), (H - 2 * m) / (v[3] - v[1])); S.k = k; S.ox = S.l / 2 - k * (v[0] + v[2]) / 2; S.oy = S.haut + H / 2 - k * (v[1] + v[3]) / 2; var a = 1 - (libre || 0), W = k * S.dim[0], V = k * S.dim[1]; S.ox += a * ((W < S.l ? (S.l - W) / 2 : Math.max(S.l - W, Math.min(0, S.ox))) - S.ox); S.oy += a * ((V < H ? S.haut + (H - V) / 2 : Math.max(S.haut + H - V, Math.min(S.haut, S.oy))) - S.oy); };
    S.ecran = function (x, y) { return [S.ox + x * S.k, S.oy + y * S.k]; }; S.point = function (x, y) { return [(x - S.ox) / S.k, (y - S.oy) / S.k]; };
    var pT = new Float32Array(NT * 4), pP = new Float32Array(NP * 4), pA = new Float32Array(NP * 2), VIDE = [];
    S.peindre = function (e, t) {
      S.cadrer(e.vue, e.libre); if (!S.img || S.perdue) return; if (!gl) return simple(e);
      gl.viewport(0, 0, canvas.width, canvas.height); gl.uniform2f(U.res, canvas.width, canvas.height); gl.uniform2f(U.dim, S.dim[0], S.dim[1]); gl.uniform3f(U.cam, -S.ox / S.k, -S.oy / S.k, 1 / (S.k * S.d)); gl.uniform1f(U.ech, Math.max(S.dim[0], S.dim[1]) / 960);
      gl.uniform1f(U.t, t % 1000); gl.uniform1f(U.relief, e.relief || 0); gl.uniform1f(U.biais, e.biais || 0); gl.uniform1f(U.cadre, e.cadre || 0); gl.uniform1f(U.braise, e.braise || 0); gl.uniform1f(U.sansBleu, e.sansBleu || 0); gl.uniform1f(U.gris, e.gris || 0); gl.uniform1f(U.noir, e.noir || 0); gl.uniform1f(U.flou, e.flou || 0);
      var s = e.souffle || VIDE, l = e.lampe || VIDE, T = e.tourb || VIDE, P = e.pousse || VIDE, i, n = Math.min(NT, T.length), m = Math.min(NP, P.length); gl.uniform2f(U.souffle, s[0] || 0, s[1] || 0); gl.uniform4f(U.lampe, l[0] || 0, l[1] || 0, l[2] || 0, l[3] || 0);
      for (i = 0; i < n; i++) pT.set(T[i], i * 4); for (i = 0; i < m; i++) { pP.set([P[i][0], P[i][1], P[i][2], P[i][3]], i * 4); pA.set([P[i][4] || 0, P[i][5] || 0], i * 2); }
      gl.uniform1i(U.nt, n); gl.uniform1i(U.np, m); gl.uniform4fv(U.tourb, pT); gl.uniform4fv(U.pousse, pP); gl.uniform2fv(U.angle, pA); gl.drawArrays(gl.TRIANGLES, 0, 3);
    };
    function simple(e) {
      var a = e.lampe, g, p, r, l = 26 * Math.max(S.dim[0], S.dim[1]) / 960; c2.setTransform(S.d, 0, 0, S.d, 0, 0); c2.fillStyle = '#1b1720'; c2.fillRect(0, 0, S.l, S.h); c2.translate(S.ox, S.oy); c2.scale(S.k, S.k);
      if (e.cadre > 0) { c2.globalAlpha = e.cadre; c2.fillStyle = '#8f6420'; c2.fillRect(-l, -l, S.dim[0] + 2 * l, S.dim[1] + 2 * l); c2.fillStyle = '#e2b95c'; c2.fillRect(-l * 0.7, -l * 0.7, S.dim[0] + 1.4 * l, S.dim[1] + 1.4 * l); c2.globalAlpha = 1; } c2.drawImage(S.img, 0, 0, S.dim[0], S.dim[1]);
      c2.setTransform(S.d, 0, 0, S.d, 0, 0); if (a && a[2] > 0 && a[3] > 0) { p = S.ecran(a[0], a[1]); r = a[2] * S.k; g = c2.createRadialGradient(p[0], p[1], r * 0.12, p[0], p[1], r); g.addColorStop(0, 'rgba(8,5,3,0)'); g.addColorStop(1, 'rgba(8,5,3,' + a[3] + ')'); c2.fillStyle = g; c2.fillRect(0, 0, S.l, S.h); } if (e.noir > 0) { c2.fillStyle = 'rgba(0,0,0,' + e.noir + ')'; c2.fillRect(0, 0, S.l, S.h); }
    }
    return S;
  }
  Toile.NT = NT; Toile.NP = NP; if (typeof module !== 'undefined') module.exports = Toile; else racine.Toile = Toile;
})(typeof window === 'undefined' ? this : window);
