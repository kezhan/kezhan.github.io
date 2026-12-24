// Mon cahier d'écriture : les modèles. Tous les tracés sont dessinés ici, à la main, trait par trait, dans l'ordre et le sens
// où on les apprend à l'école en France. Aucune police n'est utilisée.
// Repère : la ligne d'écriture est y = 0, y descend vers le bas, un interligne Seyès vaut 100.
//   cursives : corps jusqu'à -100 (1er interligne), t et d jusqu'à -200, grandes boucles et majuscules jusqu'à -300,
//   jambages jusqu'à +200 ; capitales d'imprimerie et chiffres (4 ans) : de -300 à 0.
// Chemins : M x y, L x y, C (cubique), Q (quadratique), E cx cy rx ry a0 a1 (arc d'ellipse en degrés : 0 à droite, -90 en haut ;
// un angle qui diminue tourne « comme un rond d'écolier », dans le sens inverse des aiguilles d'une montre). « ; » sépare les traits.
(function () {
  'use strict';
  var PAS = 4;

  function lire(txt, depart) {
    var t = txt.replace(/([MLCQE])/g, ' $1 ').trim().split(/[\s,]+/), i = 0, pts = [], c = depart ? { x: depart.x, y: depart.y } : null;
    function n() { return parseFloat(t[i++]); }
    function va(x, y) { c = { x: x, y: y }; pts.push(c); }
    if (c) pts.push(c);
    while (i < t.length) {
      var k = t[i++], a, b, d, e, f, g, s, u, p0;
      if (k === 'M' || k === 'L') va(n(), n());
      else if (k === 'Q') {
        a = n(); b = n(); d = n(); e = n(); p0 = c;
        for (s = 1; s <= 16; s++) { u = s / 16; va((1 - u) * (1 - u) * p0.x + 2 * u * (1 - u) * a + u * u * d, (1 - u) * (1 - u) * p0.y + 2 * u * (1 - u) * b + u * u * e); }
      } else if (k === 'C') {
        a = n(); b = n(); d = n(); e = n(); f = n(); g = n(); p0 = c;
        for (s = 1; s <= 24; s++) {
          u = s / 24; var v = 1 - u;
          va(v * v * v * p0.x + 3 * v * v * u * a + 3 * v * u * u * d + u * u * u * f, v * v * v * p0.y + 3 * v * v * u * b + 3 * v * u * u * e + u * u * u * g);
        }
      } else if (k === 'E') {
        a = n(); b = n(); d = n(); e = n(); f = n(); g = n();
        var nb = Math.max(8, Math.ceil(Math.abs(g - f) / 6));
        for (s = 0; s <= nb; s++) { u = (f + (g - f) * s / nb) * Math.PI / 180; va(a + d * Math.cos(u), b + e * Math.sin(u)); }
      }
    }
    return pts;
  }
  function regulier(pts, pas) {          // rééchantillonne à pas constant ; un point seul reste un point
    pas = pas || PAS;
    if (pts.length < 2) return pts.slice();
    var out = [pts[0]], reste = pas, i, a, b, d, u;
    for (i = 1; i < pts.length; i++) {
      a = pts[i - 1]; b = pts[i]; d = Math.hypot(b.x - a.x, b.y - a.y);
      if (!d) continue;
      u = reste;
      while (u <= d) { out.push({ x: a.x + (b.x - a.x) * u / d, y: a.y + (b.y - a.y) * u / d }); u += pas; }
      reste = u - d;
    }
    var f = pts[pts.length - 1], l = out[out.length - 1];
    if (Math.hypot(f.x - l.x, f.y - l.y) > 0.5) out.push(f);
    return out;
  }
  function decale(pts, dx, dy) { return pts.map(function (p) { return { x: p.x + dx, y: p.y + (dy || 0) }; }); }
  function traits(txt) { return txt.split(';').map(function (s) { return regulier(lire(s)); }); }
  function suite(n, f) { var s = []; for (var i = 0; i < n; i++) s.push(f(i)); return s; }
  function boite(tr) {
    var b = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 };
    tr.forEach(function (t) { t.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); });
    return b;
  }

  // ====================================================================================================================
  // 4 ANS — les gestes qui préparent l'écriture, sur une bande de 1000 de large et 300 de haut, avec leur décor
  // ====================================================================================================================
  function spirale(cx, cy, r0, r1, tours) {   // du centre vers le dehors, en tournant comme un rond d'écolier
    var s = 'M', i, n = Math.round(tours * 48), a, r;
    for (i = 0; i <= n; i++) { a = -i / n * tours * 2 * Math.PI; r = r0 + (r1 - r0) * i / n; s += (i ? ' L' : '') + (cx + r * Math.cos(a)).toFixed(1) + ' ' + (cy + r * Math.sin(a)).toFixed(1); }
    return s;
  }
  var nuage = function (x, y, k) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + (k || 1) + ')"><path d="M-70 10a30 30 0 0 1 14-56a42 42 0 0 1 78-12a34 34 0 0 1 44 68z" fill="#e8eef7" stroke="#b9c6dc" stroke-width="4"/></g>'; };
  var fleur = function (x, c) { return '<g transform="translate(' + x + ' 0)"><path d="M0 0V-34" stroke="#4d9a5b" stroke-width="5"/><path d="M0 -12c-14 -2 -18 -12 -18 -12c12 -2 18 4 18 12z" fill="#6cbf6a"/><g fill="' + c + '"><circle cx="0" cy="-48" r="9"/><circle cx="12" cy="-38" r="9"/><circle cx="-12" cy="-38" r="9"/><circle cx="7" cy="-26" r="9"/><circle cx="-7" cy="-26" r="9"/></g><circle cx="0" cy="-37" r="7" fill="#f6c85f"/></g>'; };
  var GESTES = {
    pluie: { t: suite(6, function (i) { var x = 110 + i * 156; return 'M' + x + ' -262 L' + x + ' -24'; }).join(';'),
      d: function () { return suite(3, function (i) { return nuage(190 + i * 312, -300, 1.15); }).join('') + suite(6, function (i) { return '<ellipse cx="' + (110 + i * 156) + '" cy="-6" rx="38" ry="9" fill="#cfe3f5"/>'; }).join(''); } },
    herbe: { t: suite(8, function (i) { var x = 80 + i * 120; return 'M' + x + ' -150 L' + x + ' -8'; }).join(';'),
      d: function () { return '<path d="M20 0H980" stroke="#8a6a44" stroke-width="10" stroke-linecap="round"/>' + suite(8, function (i) { return '<path d="M' + (66 + i * 120) + ' -150l14 -26l14 26z" fill="#c98f52"/>'; }).join('') + '<path d="M30 -100H970M30 -50H970" stroke="#e6c79c" stroke-width="12" stroke-linecap="round" opacity=".7"/>'; } },
    rails: { t: suite(3, function (i) { var y = -250 + i * 105; return 'M70 ' + y + ' L930 ' + y; }).join(';'),
      d: function () { return suite(3, function (i) { var y = -250 + i * 105; return '<g transform="translate(34 ' + y + ')"><rect x="-26" y="-22" width="44" height="30" rx="8" fill="' + ['#e2574c', '#f0a024', '#3f8fd6'][i] + '"/><circle cx="-14" cy="12" r="8" fill="#39405c"/><circle cx="8" cy="12" r="8" fill="#39405c"/></g><g transform="translate(962 ' + y + ')"><path d="M-12 -30V16" stroke="#8a6a44" stroke-width="6"/><path d="M-12 -30h30l-8 10l8 10h-30z" fill="#5fb878"/></g>'; }).join(''); } },
    tricot: { t: suite(4, function (i) { var y = -264 + i * 76; return 'M' + (150 + (i % 2) * 40) + ' ' + y + ' L' + (810 + (i % 2) * 40) + ' ' + y; }).join(';'),
      d: function () { return '<rect x="110" y="-300" width="780" height="300" rx="46" fill="#fbe3d6" stroke="#eab59a" stroke-width="5"/><circle cx="60" cy="-60" r="46" fill="#e8776a"/><path d="M24 -80q36 -18 72 0M20 -56q40 -20 80 0" fill="none" stroke="#c9584c" stroke-width="5"/>'; } },
    toboggan: { t: suite(4, function (i) { var x = 60 + i * 235; return 'M' + x + ' -270 L' + (x + 170) + ' -20'; }).join(';'),
      d: function () { return suite(4, function (i) { var x = 60 + i * 235; return '<path d="M' + (x - 8) + ' -270V0M' + (x - 34) + ' -270V0M' + (x - 34) + ' -200h26M' + (x - 34) + ' -130h26M' + (x - 34) + ' -60h26" stroke="#c98f52" stroke-width="7" stroke-linecap="round"/><ellipse cx="' + (x + 190) + '" cy="-4" rx="34" ry="9" fill="#f3dfae"/>'; }).join(''); } },
    montagnes: { t: 'M40 -20 L170 -270 L300 -20 L430 -270 L560 -20 L690 -270 L820 -20 L950 -270',
      d: function () { return suite(4, function (i) { var x = 170 + i * 260; return '<path d="M' + (x - 150) + ' 0L' + x + ' -290L' + (x + 150) + ' 0z" fill="#dfe6f2"/><path d="M' + (x - 36) + ' -220L' + x + ' -290L' + (x + 36) + ' -220l-18 12l-18 -12l-18 12z" fill="#fff"/>'; }).join('') + '<circle cx="905" cy="-292" r="0" fill="none"/>'; } },
    bulles: { t: suite(3, function (i) { return 'E' + (180 + i * 320) + ' -150 120 125 -90 -450'; }).join(';'),
      d: function () { return suite(3, function (i) { var x = 180 + i * 320; return '<ellipse cx="' + x + '" cy="-150" rx="120" ry="125" fill="#e6f4fb"/><path d="M' + (x - 70) + ' -200q10 -40 50 -52" fill="none" stroke="#fff" stroke-width="12" stroke-linecap="round"/>'; }).join(''); } },
    ballons: { t: suite(4, function (i) { return 'E' + (130 + i * 245) + ' -190 88 95 -90 -450'; }).join(';'),
      d: function () { return suite(4, function (i) { var x = 130 + i * 245, c = ['#fbd5d1', '#fde7b8', '#d3ecd6', '#d6e3f8'][i]; return '<ellipse cx="' + x + '" cy="-190" rx="88" ry="95" fill="' + c + '"/><path d="M' + x + ' -95q-16 40 0 60t0 35" fill="none" stroke="#9aa3b8" stroke-width="4"/><path d="M' + (x - 9) + ' -88l9 -8l9 8z" fill="#9aa3b8"/>'; }).join(''); } },
    ponts: { t: 'M40 -20 ' + suite(4, function (i) { var x = 40 + i * 230; return 'C' + x + ' -330 ' + (x + 230) + ' -330 ' + (x + 230) + ' -20'; }).join(' '),
      d: function () { return '<path d="M0 -6q25 -14 50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0V10H0z" fill="#cfe3f5"/>' + suite(5, function (i) { return '<ellipse cx="' + (40 + i * 230) + '" cy="-12" rx="40" ry="16" fill="#9aa9b5"/><ellipse cx="' + (32 + i * 230) + '" cy="-17" rx="20" ry="6" fill="#b9c5cf"/>'; }).join(''); } },
    sauts: { t: 'M30 -20 ' + suite(6, function (i) { var x = 30 + i * 156; return 'C' + x + ' -200 ' + (x + 156) + ' -200 ' + (x + 156) + ' -20'; }).join(' '),
      d: function () { return suite(7, function (i) { return '<path d="M' + (30 + i * 156) + ' 0c-30 -4 -34 -22 -20 -30c14 8 34 8 40 0c14 8 10 26 -20 30z" fill="#7cc47f"/>'; }).join(''); } },
    vagues: { t: 'M30 -150 ' + suite(3, function (i) { var x = 30 + i * 310; return 'C' + (x + 60) + ' -320 ' + (x + 110) + ' -320 ' + (x + 155) + ' -150 C' + (x + 200) + ' 20 ' + (x + 250) + ' 20 ' + (x + 310) + ' -150'; }).join(' '),
      d: function () { return '<g transform="translate(500 -235)"><path d="M-62 0h124l-22 34h-80z" fill="#e2574c"/><path d="M0 0V-92" stroke="#8a6a44" stroke-width="6"/><path d="M6 -90l52 70H6z" fill="#fff" stroke="#c9d3e6" stroke-width="3"/></g><circle cx="900" cy="-270" r="34" fill="#f9d976"/>'; } },
    vaguelettes: { t: 'M30 -150 ' + suite(5, function (i) { var x = 30 + i * 188; return 'C' + (x + 36) + ' -250 ' + (x + 64) + ' -250 ' + (x + 94) + ' -150 C' + (x + 124) + ' -50 ' + (x + 152) + ' -50 ' + (x + 188) + ' -150'; }).join(' '),
      d: function () { return suite(3, function (i) { var x = 170 + i * 330; return '<g transform="translate(' + x + ' -20)"><path d="M-38 0c10 -30 50 -30 66 -6l22 -16v44l-22 -16c-16 24 -56 24 -66 -6z" fill="' + ['#f0a024', '#e2574c', '#3f8fd6'][i] + '"/><circle cx="-18" cy="-4" r="4" fill="#fff"/></g>'; }).join(''); } },
    boucles: { t: 'M20 -15 ' + suite(5, function (i) { var x = 20 + i * 190; return 'C' + (x + 80) + ' -20 ' + (x + 170) + ' -150 ' + (x + 170) + ' -215 C' + (x + 170) + ' -305 ' + (x + 70) + ' -305 ' + (x + 70) + ' -215 C' + (x + 70) + ' -110 ' + (x + 110) + ' -15 ' + (x + 190) + ' -15'; }).join(' '),
      d: function () { return '<g transform="translate(962 -150)"><path d="M-30 30l44 -64l30 24z" fill="#3f8fd6"/><path d="M-30 30l30 -8l-6 -18z" fill="#2a6cab"/></g>' + nuage(120, -280, 0.7) + nuage(640, -292, 0.6); } },
    laine: { t: 'M20 -10 ' + suite(7, function (i) { var x = 20 + i * 136; return 'C' + (x + 58) + ' -14 ' + (x + 122) + ' -100 ' + (x + 122) + ' -150 C' + (x + 122) + ' -215 ' + (x + 50) + ' -215 ' + (x + 50) + ' -150 C' + (x + 50) + ' -76 ' + (x + 80) + ' -10 ' + (x + 136) + ' -10'; }).join(' '),
      d: function () { return '<circle cx="-4" cy="-40" r="0"/><g transform="translate(940 -250)"><circle r="44" fill="#e8776a"/><path d="M-36 -20q36 -18 72 0M-40 4q40 -20 80 0M-30 26q30 -14 60 0" fill="none" stroke="#c9584c" stroke-width="5"/></g>'; } },
    coupes: { t: 'M40 -280 ' + suite(4, function (i) { var x = 40 + i * 230; return 'C' + x + ' 30 ' + (x + 230) + ' 30 ' + (x + 230) + ' -280'; }).join(' '),
      d: function () { return '<path d="M20 -288H980" stroke="#8a6a44" stroke-width="6" stroke-linecap="round"/>' + suite(4, function (i) { var x = 155 + i * 230; return '<path d="M' + (x - 26) + ' -40l26 46l26 -46z" fill="' + ['#e2574c', '#f0a024', '#5fb878', '#3f8fd6'][i] + '" opacity=".55" transform="translate(0 -30)"/>'; }).join(''); } },
    bols: { t: suite(4, function (i) { var x = 50 + i * 240; return 'M' + x + ' -200 C' + x + ' 20 ' + (x + 180) + ' 20 ' + (x + 180) + ' -200'; }).join(';'),
      d: function () { return suite(4, function (i) { var x = 140 + i * 240; return '<path d="M' + (x - 90) + ' -200h180" stroke="#c9d3e6" stroke-width="8" stroke-linecap="round"/><path d="M' + (x - 20) + ' -232q-14 -22 0 -40M' + (x + 20) + ' -232q-14 -22 0 -40" fill="none" stroke="#d5dceb" stroke-width="6" stroke-linecap="round"/><ellipse cx="' + x + '" cy="-2" rx="50" ry="8" fill="#e6ebf5"/>'; }).join(''); } },
    escargot: { t: spirale(520, -150, 6, 140, 2.75),
      d: function () { return '<path d="M250 0c-30 0 -44 -20 -30 -50l30 -62c10 -22 44 -12 36 14l-14 44h400c40 0 70 20 96 54z" fill="#f3c9a0"/><path d="M262 -108l-22 -52M286 -104l6 -56" stroke="#d9a877" stroke-width="7" stroke-linecap="round"/><circle cx="240" cy="-164" r="9" fill="#39405c"/><circle cx="292" cy="-164" r="9" fill="#39405c"/><circle cx="520" cy="-150" r="150" fill="#fbe9c8"/>'; } },
    tourbillons: { t: spirale(250, -150, 5, 125, 2.25) + ';' + spirale(740, -150, 5, 125, 2.25),
      d: function () { return '<circle cx="250" cy="-150" r="134" fill="#fde2e6"/><circle cx="740" cy="-150" r="134" fill="#dff0e0"/><path d="M250 -16V0M740 -16V0" stroke="#c98f52" stroke-width="12" stroke-linecap="round"/>'; } }
  };

  // ---------- chiffres : sens et ordre des traits de l'école ----------
  var CHIFFRES = {
    '0': 'E100 -150 80 150 -70 -430',
    '1': 'M35 -195 L120 -300 L120 0',
    '2': 'M32 -225 C38 -325 176 -322 170 -225 C165 -145 70 -80 25 0 L182 0',
    '3': 'M30 -262 C70 -318 168 -310 164 -232 C160 -172 112 -156 82 -156 C132 -156 180 -130 178 -76 C175 10 62 22 20 -48',
    '4': 'M128 -300 L20 -92 L186 -92;M140 -192 L140 0',
    '5': 'M62 -300 L46 -166 C100 -202 180 -172 180 -90 C180 10 62 22 20 -44;M62 -300 L172 -300',
    '6': 'M152 -296 C72 -262 22 -172 22 -90 C22 22 176 22 176 -86 C176 -178 52 -182 24 -86',
    '7': 'M25 -300 L176 -300 L72 0;M62 -152 L160 -152',
    '8': 'M160 -246 C140 -316 40 -312 40 -236 C40 -170 176 -150 176 -76 C176 16 24 16 24 -76 C24 -150 162 -172 162 -240',
    '9': 'M170 -212 C170 -330 30 -330 30 -212 C30 -100 170 -100 170 -212 L170 -100 C170 12 82 22 30 -30'
  };

  // ---------- capitales d'imprimerie (bâtons) : d'abord le trait qui descend, puis de gauche à droite ----------
  var CAPS = {
    A: 'M100 -300 L15 0;M100 -300 L185 0;M48 -112 L152 -112',
    B: 'M40 -300 L40 0;M40 -300 C172 -300 172 -160 40 -160 C196 -160 196 0 40 0',
    C: 'E108 -150 92 150 -42 -318',
    D: 'M40 -300 L40 0;M40 -300 C232 -300 232 0 40 0',
    E: 'M40 -300 L40 0;M40 -300 L172 -300;M40 -150 L152 -150;M40 0 L172 0',
    F: 'M40 -300 L40 0;M40 -300 L172 -300;M40 -150 L152 -150',
    G: 'E108 -150 92 150 -42 -360 L112 -150',
    H: 'M40 -300 L40 0;M165 -300 L165 0;M40 -150 L165 -150',
    I: 'M60 -300 L60 0',
    J: 'M140 -300 L140 -80 C140 26 30 26 24 -72',
    K: 'M40 -300 L40 0;M172 -300 L42 -146 L178 0',
    L: 'M40 -300 L40 0 L170 0',
    M: 'M30 -300 L30 0;M30 -300 L118 -110 L206 -300 L206 0',
    N: 'M40 -300 L40 0;M40 -300 L172 0;M172 -300 L172 0',
    O: 'E112 -150 96 150 -70 -430',
    P: 'M40 -300 L40 0;M40 -300 C182 -300 182 -140 40 -140',
    Q: 'E112 -150 96 150 -70 -430;M132 -72 L208 10',
    R: 'M40 -300 L40 0;M40 -300 C182 -300 182 -140 40 -140 L178 0',
    S: 'M172 -246 C146 -320 36 -316 36 -232 C36 -162 176 -150 176 -76 C176 16 52 22 24 -56',
    T: 'M100 -300 L100 0;M20 -300 L180 -300',
    U: 'M40 -300 L40 -92 C40 30 172 30 172 -92 L172 -300',
    V: 'M20 -300 L100 0 L180 -300',
    W: 'M10 -300 L66 0 L116 -220 L166 0 L222 -300',
    X: 'M30 -300 L176 0;M176 -300 L30 0',
    Y: 'M25 -300 L100 -152;M175 -300 L100 -152 L100 0',
    Z: 'M30 -300 L176 -300 L30 0 L176 0',
    '-': 'M50 -130 L150 -130'
  };
  var SANS_ACCENT = { 'É': 'E', 'È': 'E', 'Ê': 'E', 'Ë': 'E', 'À': 'A', 'Â': 'A', 'Ä': 'A', 'Î': 'I', 'Ï': 'I', 'Ô': 'O', 'Ö': 'O', 'Ù': 'U', 'Û': 'U', 'Ü': 'U', 'Ç': 'C' };
  var QUEL_ACCENT = { 'É': 'aigu', 'È': 'grave', 'Ê': 'circ', 'Ë': 'trema', 'À': 'grave', 'Â': 'circ', 'Ä': 'trema', 'Î': 'circ', 'Ï': 'trema', 'Ô': 'circ', 'Ö': 'trema', 'Ù': 'grave', 'Û': 'circ', 'Ü': 'trema', 'Ç': 'cedille' };
  function accent(nom, cx, y, k) {       // y : le bas de l'accent ; k : taille
    k = k || 1;
    if (nom === 'aigu') return ['M' + (cx + 12 * k) + ' ' + (y - 34 * k) + ' L' + (cx - 8 * k) + ' ' + y];
    if (nom === 'grave') return ['M' + (cx - 12 * k) + ' ' + (y - 34 * k) + ' L' + (cx + 8 * k) + ' ' + y];
    if (nom === 'circ') return ['M' + (cx - 19 * k) + ' ' + y + ' L' + cx + ' ' + (y - 30 * k) + ' L' + (cx + 19 * k) + ' ' + y];
    if (nom === 'trema') return ['M' + (cx - 14 * k) + ' ' + (y - 16 * k), 'M' + (cx + 14 * k) + ' ' + (y - 16 * k)];
    return [];
  }
  function capitale(ch) {
    if (CAPS[ch]) return traits(CAPS[ch]);
    var base = SANS_ACCENT[ch]; if (!base) return null;
    var tr = traits(CAPS[base]), b = boite(tr), cx = base === 'E' ? 100 : (b.x0 + b.x1) / 2, nom = QUEL_ACCENT[ch];
    if (nom === 'cedille') return tr.concat(traits('M112 0 C140 14 134 52 96 44'));
    return tr.concat(accent(nom, cx, -328, 2.1).map(function (s) { return regulier(lire(s)); }));
  }

  // ====================================================================================================================
  // 7 ANS — l'écriture cursive
  // ====================================================================================================================
  // Chaque minuscule : e = le point où commence le corps de la lettre et la direction dans laquelle on y arrive ;
  // c = le corps, tracé à partir de ce point ; s = la sortie : 'b' en bas sur la ligne, 'h' en haut (o, v, w, b),
  // 'j' le jambage qui remonte en croisant, 'n' on lève le crayon ; ap = ce qu'on pose à la fin du mot (point, barre, accent) ;
  // x = un second trait dans le fil du mot (la lettre x) ; rond = en début de mot, pas de trait d'attaque : on part du haut à droite.
  // Le trait d'attaque et les liaisons sont calculés : ils vont de la sortie de la lettre d'avant jusqu'au point e.
  function bas(x) { return ' L' + x + ' -30 C' + x + ' -8 ' + (x + 9) + ' 0 ' + (x + 26) + ' 0'; }
  function queue(x) { return ' L' + x + ' 138 C' + x + ' 214 ' + (x - 50) + ' 214 ' + (x - 50) + ' 150 C' + (x - 50) + ' 92 ' + (x - 26) + ' 36 ' + x + ' 0'; }
  var BOUCLE = 'C31 -160 58 -198 58 -245 C58 -318 22 -318 22 -245', EB = [24, -100, 0.12, -1], EH = [40, -100, 0.1, -1], EP = [8, -58, 0.08, -1], ER = [68, -84, 0.32, -1];
  var ROND = 'C56 -110 8 -110 8 -50 C8 10 58 14 72 -45';
  var CUR = {
    e: { e: [56, -60, 0.22, -1], c: 'C62 -86 54 -100 40 -100 C24 -100 15 -78 15 -52 C15 -18 36 0 72 0' },
    l: { e: EB, c: BOUCLE + bas(22) },
    b: { e: EB, c: BOUCLE + ' L22 -42 C22 14 76 14 76 -46 C76 -74 72 -92 62 -100 C68 -88 80 -92 92 -100', s: 'h' },
    h: { e: EB, c: BOUCLE + ' L22 0 L22 -55 C22 -116 74 -116 74 -55' + bas(74) },
    k: { e: EB, c: BOUCLE + ' L22 0 L22 -52 C24 -96 70 -116 72 -82 C74 -56 46 -50 28 -54 C52 -52 62 -34 68 -16 C72 -4 82 0 96 0' },
    f: { e: EB, c: BOUCLE + ' L22 140 C22 218 66 214 64 150 C62 92 44 36 22 0 C36 -4 48 0 62 0' },
    i: { e: EH, c: bas(40).slice(1), ap: ['M40 -150'] },
    u: { e: EH, c: 'L40 -42 C40 14 92 14 92 -45 L92 -100' + bas(92) },
    t: { e: [40, -200, 0.04, -1], c: bas(40).slice(1), ap: ['M12 -100 L70 -100'] },
    c: { e: [66, -80, 0.3, -1], c: 'C58 -110 8 -110 8 -50 C8 -12 28 0 52 0 C60 0 68 0 76 0', rond: 1 },
    o: { e: [60, -94, 0.5, -1], c: 'C38 -110 8 -92 8 -50 C8 -14 24 2 42 2 C60 2 76 -18 76 -50 C76 -80 68 -96 54 -100 C62 -84 78 -90 92 -100', s: 'h', rond: 1 },
    a: { e: ER, c: ROND + ' L72 -100' + bas(72), rond: 1 },
    d: { e: ER, c: ROND + ' L72 -200' + bas(72), rond: 1 },
    q: { e: ER, c: ROND + ' L72 -100 L72 200', s: 'n', rond: 1 },
    g: { e: ER, c: ROND + ' L72 -100' + queue(72), s: 'j', rond: 1 },
    n: { e: EP, c: 'C10 -112 46 -116 46 -55 L46 0 L46 -55 C46 -116 98 -116 98 -55' + bas(98) },
    m: { e: EP, c: 'C10 -112 46 -116 46 -55 L46 0 L46 -55 C46 -116 98 -116 98 -55 L98 0 L98 -55 C98 -116 150 -116 150 -55' + bas(150) },
    p: { e: EH, c: 'L40 200 L40 -55 C40 -116 92 -116 92 -55' + bas(92) },
    r: { e: [30, -106, 0.2, -1], c: 'C34 -92 46 -88 58 -96 C66 -101 70 -94 70 -82' + bas(70) },
    s: { e: [44, -106, 0.34, -1], c: 'C50 -78 76 -56 72 -26 C68 2 36 6 14 -10 C36 0 64 0 90 0' },
    v: { e: EP, c: 'C10 -112 44 -116 44 -62 L44 -42 C44 14 94 14 94 -46 C94 -74 90 -92 80 -100 C86 -88 98 -92 110 -100', s: 'h' },
    w: { e: EH, c: 'L40 -42 C40 14 88 14 88 -45 L88 -92 L88 -45 C88 14 136 14 136 -46 C136 -74 132 -92 122 -100 C128 -88 140 -92 152 -100', s: 'h' },
    x: { e: EP, c: 'C10 -112 52 -112 52 -50 C52 -14 34 6 6 -8', x: ['M106 -76 C102 -108 56 -110 54 -50 C52 0 84 0 114 0'] },
    y: { e: EH, c: 'L40 -42 C40 14 92 14 92 -45 L92 -100' + queue(92), s: 'j' },
    z: { e: EP, c: 'C10 -110 58 -118 60 -78 C62 -46 38 -18 20 -2 C42 -14 66 -4 66 40 L66 138 C66 214 16 214 16 150 C16 92 40 36 66 0', s: 'j' },
    j: { e: EH, c: queue(40).slice(1), s: 'j', ap: ['M40 -150'] },
    '-': { e: [20, -45, 1, 0], c: 'L62 -45', s: 'n', seul: 1 }
  };
  var CX = { e: 38, a: 40, u: 66, i: 40, o: 42, c: 44, y: 66 };
  var CUR_ACC = { 'é': ['e', 'aigu'], 'è': ['e', 'grave'], 'ê': ['e', 'circ'], 'ë': ['e', 'trema'], 'à': ['a', 'grave'], 'â': ['a', 'circ'], 'ä': ['a', 'trema'],
    'î': ['i', 'circ'], 'ï': ['i', 'trema'], 'ô': ['o', 'circ'], 'ö': ['o', 'trema'], 'ù': ['u', 'grave'], 'û': ['u', 'circ'], 'ü': ['u', 'trema'], 'ÿ': ['y', 'trema'], 'ç': ['c', 'cedille'] };
  Object.keys(CUR_ACC).forEach(function (k) {
    var base = CUR_ACC[k][0], nom = CUR_ACC[k][1], b = CUR[base], o = {}, p; for (p in b) o[p] = b[p];
    o.ap = nom === 'cedille' ? ['M46 2 C62 12 58 38 34 31'] : accent(nom, CX[base], -126, 1);
    CUR[k] = o;
  });

  // ---------- majuscules cursives : formes d'école simplifiées, hautes de trois interlignes ----------
  // t : les traits ; l : la largeur. Après une majuscule on lève le crayon, la lettre suivante repart de la ligne.
  var DRAPEAU = 'M14 -262 C24 -296 46 -300 46 -272';
  var MAJ = {
    A: { t: 'M6 -22 C16 2 36 4 48 -30 L112 -300 L150 -30 C153 -8 162 0 180 0;M56 -108 L150 -108', l: 180 },
    B: { t: DRAPEAU + ' L46 0;M22 -256 C56 -316 150 -306 150 -236 C150 -186 100 -160 62 -156 C122 -156 166 -124 162 -72 C158 -8 80 12 26 -22', l: 166 },
    C: { t: 'M150 -238 C146 -312 30 -322 20 -160 C12 -30 96 24 172 -44', l: 172 },
    D: { t: DRAPEAU + ' L46 0;M16 -262 C80 -326 204 -280 200 -142 C196 -20 100 14 18 -12', l: 200 },
    E: { t: 'M140 -252 C124 -312 40 -310 40 -240 C40 -192 80 -166 112 -162 C60 -160 16 -122 16 -72 C16 0 110 22 168 -42', l: 168 },
    F: { t: 'M24 -272 C60 -312 96 -262 178 -296;M100 -284 L100 -40 C100 2 58 10 26 -18;M62 -150 L142 -150', l: 178 },
    G: { t: 'M152 -240 C140 -314 28 -318 22 -172 C16 -36 122 -16 156 -112 L156 60 C156 150 78 150 52 96', l: 160 },
    H: { t: DRAPEAU + ' L46 0;M160 -292 L160 -30 C160 -8 170 0 188 0;M46 -150 L160 -150', l: 188 },
    I: { t: 'M26 -268 C52 -312 100 -304 100 -256 L100 -54 C100 12 40 16 18 -30', l: 110 },
    J: { t: 'M26 -268 C52 -312 100 -304 100 -256 L100 108 C100 200 30 200 16 132', l: 110 },
    K: { t: DRAPEAU + ' L46 0;M164 -298 C128 -220 90 -170 50 -158 C96 -158 114 -62 132 -22 C140 -5 152 0 172 0', l: 172 },
    L: { t: 'M142 -250 C132 -312 76 -312 76 -240 L76 -44 C76 -4 50 8 26 -12 C60 -32 104 0 174 0', l: 174 },
    M: { t: DRAPEAU + ' L46 0 L46 -210 C46 -330 126 -330 126 -210 L126 0 L126 -210 C126 -330 206 -330 206 -210 L206 -30 C206 -8 216 0 234 0', l: 234 },
    N: { t: DRAPEAU + ' L46 0 L46 -210 C46 -330 140 -330 140 -210 L140 -30 C140 -8 150 0 168 0', l: 168 },
    O: { t: 'E108 -148 92 150 -70 -430', l: 200 },
    P: { t: DRAPEAU + ' L46 0;M20 -254 C60 -322 172 -304 172 -224 C172 -152 100 -132 50 -142', l: 172 },
    Q: { t: 'E108 -148 92 150 -70 -430;M112 -66 C140 -34 172 0 208 12', l: 208 },
    R: { t: DRAPEAU + ' L46 0;M20 -254 C60 -322 172 -304 172 -228 C172 -164 100 -148 54 -152 C112 -152 122 -62 140 -22 C147 -5 160 0 182 0', l: 182 },
    S: { t: 'M152 -248 C140 -312 48 -312 48 -240 C48 -178 164 -152 164 -76 C164 0 52 24 18 -40', l: 164 },
    T: { t: 'M20 -272 C60 -312 96 -262 180 -296;M100 -284 L100 -40 C100 2 58 10 26 -18', l: 180 },
    U: { t: DRAPEAU + ' L46 -92 C46 26 152 26 152 -92 L152 -300 L152 -30 C152 -8 162 0 180 0', l: 180 },
    V: { t: 'M10 -266 C22 -300 46 -300 54 -268 L102 0 C122 -100 150 -240 178 -300', l: 178 },
    W: { t: 'M10 -266 C22 -300 46 -300 52 -268 L88 0 L128 -230 L168 0 C182 -100 200 -240 222 -300', l: 222 },
    X: { t: 'M18 -290 C62 -290 142 -20 192 -4;M184 -296 C142 -290 62 -10 14 -4', l: 192 },
    Y: { t: DRAPEAU + ' L46 -150 C46 -58 152 -58 152 -150 L152 -300 L152 108 C152 200 82 200 60 132', l: 160 },
    Z: { t: 'M26 -290 L176 -290 L26 0 L182 0;M62 -150 L142 -150', l: 182 }
  };
  var MAJ_ACC = { 'É': ['E', 'aigu'], 'È': ['E', 'grave'], 'Ê': ['E', 'circ'], 'Ë': ['E', 'trema'], 'À': ['A', 'grave'], 'Â': ['A', 'circ'], 'Î': ['I', 'circ'], 'Ï': ['I', 'trema'], 'Ô': ['O', 'circ'], 'Ç': ['C', 'cedille'] };
  var MAJ_CX = { E: 92, A: 112, I: 78, O: 108, C: 100 };

  // Les signes : l'apostrophe tout en haut du corps des lettres, la virgule sur la ligne, ? et ! hauts de deux interlignes, puis leur point.
  var SIGNES = {
    '’': { t: 'M16 -212 C22 -196 18 -182 8 -170', l: 26 }, ',': { t: 'M10 -8 C18 4 14 20 2 32', l: 40 },
    '?': { t: 'M8 -165 C10 -215 74 -215 70 -160 C66 -120 38 -115 38 -52;M38 -6', l: 84 }, '!': { t: 'M22 -200 L22 -52;M22 -6', l: 50 }
  };

  function dir(pts) {                    // la direction à la fin d'un trait
    var b = pts[pts.length - 1], a = pts[Math.max(0, pts.length - 4)], d = Math.hypot(b.x - a.x, b.y - a.y) || 1;
    return { x: (b.x - a.x) / d, y: (b.y - a.y) / d };
  }
  function lien(P0, T0, P1, T1) {        // la liaison : une courbe douce de la sortie d'une lettre à l'entrée de la suivante
    var d = Math.hypot(P1.x - P0.x, P1.y - P0.y), n1 = Math.hypot(T1.x, T1.y) || 1, k0 = 0.36 * d, k1 = 0.42 * d;
    if (T0.x > 0 && P1.x > P0.x) k0 = Math.min(k0, 0.8 * (P1.x - P0.x) / T0.x);
    return lire('C' + (P0.x + T0.x * k0) + ' ' + (P0.y + T0.y * k0) + ' ' + (P1.x - T1.x / n1 * k1) + ' ' + (P1.y - T1.y / n1 * k1) + ' ' + P1.x + ' ' + P1.y, P0);
  }

  // Un mot (ou une phrase) en cursive. Rend { traits, lettres, l } : traits = [{ pts, g }] avec g = 'fil' (le fil du mot),
  // 'ap' (points, barres, accents posés après le mot) ; lettres = [{ ch, ti, a, b }] : la lettre ch occupe les points a..b du trait ti.
  function mot(txt) {
    var out = [], lettres = [], apres = [], fil = null, ox = 0, sortie = 'n', S = null, T = null, i, lettresFil = [];
    function ferme() {
      if (!fil) return;
      var brut = fil, reg = regulier(brut), ratio = (reg.length - 1) / Math.max(1, brut.length - 1), ti = out.length;
      // les bornes des lettres suivent le rééchantillonnage en proportion de la longueur
      var cum = [0], k; for (k = 1; k < brut.length; k++) cum[k] = cum[k - 1] + Math.hypot(brut[k].x - brut[k - 1].x, brut[k].y - brut[k - 1].y);
      lettresFil.forEach(function (l) { lettres.push({ ch: l.ch, ti: ti, a: Math.round(cum[l.a] / PAS), b: Math.min(reg.length - 1, Math.round(cum[Math.min(l.b, brut.length - 1)] / PAS)) }); });
      out.push({ pts: reg, g: 'fil' }); fil = null; lettresFil = []; void ratio;
    }
    function finMot() {
      if (fil && sortie !== 'n') {
        var f = fil[fil.length - 1], q = sortie === 'h' ? 'C' + (f.x + 8) + ' ' + (f.y + 4) + ' ' + (f.x + 18) + ' ' + (f.y + 3) + ' ' + (f.x + 26) + ' ' + (f.y - 6)
          : sortie === 'j' ? 'C' + (f.x + 10) + ' ' + (f.y - 9) + ' ' + (f.x + 20) + ' -20 ' + (f.x + 28) + ' -34'
            : 'C' + (f.x + 12) + ' 0 ' + (f.x + 23) + ' -10 ' + (f.x + 29) + ' -32';
        fil = fil.concat(lire(q, f).slice(1)); if (lettresFil.length) lettresFil[lettresFil.length - 1].b = fil.length - 1;
        ox = f.x + 30;
      }
      ferme(); apres.forEach(function (a) { out.push(a); }); apres = []; sortie = 'n';
    }
    for (i = 0; i < txt.length; i++) {
      var ch = txt[i];
      if (ch === ' ') { finMot(); ox += 95; continue; }
      if (ch === '.') { finMot(); out.push({ pts: [{ x: ox + 14, y: -6 }], g: 'ap', ch: '.' }); ox += 40; continue; }
      if (SIGNES[ch]) {                  // , ? ! et l'apostrophe : à leur place, avant le mot suivant
        finMot(); SIGNES[ch].t.split(';').forEach(function (s, k) { out.push({ pts: decale(regulier(lire(s)), ox), g: 'signe', ch: k ? '' : ch }); }); ox += SIGNES[ch].l; continue;
      }
      var M = MAJ[ch] || (MAJ_ACC[ch] && MAJ[MAJ_ACC[ch][0]]);
      if (M) {
        finMot(); if (out.length) ox += 6;
        var debut = out.length;
        M.t.split(';').forEach(function (s) { out.push({ pts: decale(regulier(lire(s)), ox), g: 'fil' }); });
        if (MAJ_ACC[ch]) {
          var nomA = MAJ_ACC[ch][1], base = MAJ_ACC[ch][0];
          (nomA === 'cedille' ? ['M104 16 C124 26 120 56 92 50'] : accent(nomA, MAJ_CX[base], -322, 1.5)).forEach(function (s) { out.push({ pts: decale(regulier(lire(s)), ox), g: 'ap' }); });
        }
        lettres.push({ ch: ch, ti: debut, a: 0, b: out[debut].pts.length - 1, n: out.length - debut });
        ox += M.l + 16; sortie = 'n'; continue;
      }
      var d = CUR[ch]; if (!d) continue;
      var E = { x: ox + d.e[0], y: d.e[1] }, TE = { x: d.e[2], y: d.e[3] }, a0;
      if (sortie === 'n' || d.seul) {
        finMot();
        E.x = ox + d.e[0];
        fil = (d.rond || d.seul) ? [E] : lien({ x: ox, y: 0 }, { x: 0.99, y: -0.12 }, E, TE);
        a0 = 0;
      } else {
        a0 = fil.length - 1;
        fil = fil.concat(lien(S, T, E, TE).slice(1));
      }
      fil = fil.concat(decale(lire(d.c, { x: d.e[0], y: d.e[1] }), ox).slice(1));
      lettresFil.push({ ch: ch, a: a0, b: fil.length - 1 });
      S = fil[fil.length - 1]; T = dir(fil); sortie = d.s || 'b';
      if (sortie === 'h') T = { x: 0.96, y: 0.28 };
      if (d.x) {                         // la lettre x : on lève, puis le second « c » repart et continue le mot
        var gard = lettresFil; ferme();
        fil = decale(lire(d.x[0]), ox); lettresFil = []; void gard;
        S = fil[fil.length - 1]; T = dir(fil);
      }
      (d.ap || []).forEach(function (s) { apres.push({ pts: decale(regulier(lire(s)), ox), g: 'ap' }); });
      ox = S.x;
      if (sortie === 'n') { finMot(); ox = S.x + 22; }
    }
    finMot();
    var b = boite(out.map(function (t) { return t.pts; }));
    out.forEach(function (t) { t.pts = decale(t.pts, -b.x0); });
    return { traits: out, lettres: lettres, l: b.x1 - b.x0, haut: b.y0, bas: b.y1 };
  }

  function capitales(txt) {              // un prénom en capitales d'imprimerie : les lettres l'une après l'autre
    var out = [], lettres = [], ox = 0, i;
    for (i = 0; i < txt.length; i++) {
      var tr = capitale(txt[i]); if (!tr) continue;
      var b = boite(tr), debut = out.length;
      tr.forEach(function (t) { out.push({ pts: decale(t, ox - b.x0), g: 'fil' }); });
      lettres.push({ ch: txt[i], ti: debut, a: 0, b: out[debut].pts.length - 1, n: tr.length });
      ox += b.x1 - b.x0 + 70;
    }
    var bb = boite(out.map(function (t) { return t.pts; }));
    return { traits: out, lettres: lettres, l: bb.x1, haut: Math.min(-300, bb.y0), bas: Math.max(0, bb.y1) };
  }

  // ---------- une fiche : ce qu'on écrit sur une ligne du cahier ----------
  function centre(tr) { var b = boite(tr); return { tr: tr.map(function (t) { return decale(t, -b.x0); }), b: b }; }
  function fiche(genre, id, nom, dit, extra) {
    var f = { id: genre + ':' + id, genre: genre, txt: id, nom: nom || id, dit: dit || '' }, c, m, k;
    if (genre === 'geste') {
      f.traits = traits(GESTES[id].t).map(function (p) { return { pts: p, g: 'fil' }; }); f.l = GESTES[id].l || 1000; f.haut = -300; f.bas = 0; f.decor = GESTES[id].d(); f.libre = id !== 'montagnes';
    } else if (genre === 'chiffre' || genre === 'cap') {
      c = centre(genre === 'chiffre' ? traits(CHIFFRES[id]) : capitale(id));
      f.traits = c.tr.map(function (p) { return { pts: p, g: 'fil' }; }); f.l = c.b.x1 - c.b.x0; f.haut = Math.min(-300, c.b.y0); f.bas = Math.max(0, c.b.y1);
    } else if (genre === 'caps') {
      m = capitales(id); f.traits = m.traits; f.lettres = m.lettres; f.l = m.l; f.haut = m.haut; f.bas = m.bas;
    } else {                             // cursive : lettre, majuscule, syllabe, mot, phrase, dictée
      m = mot(id); f.traits = m.traits; f.lettres = m.lettres; f.l = m.l; f.haut = m.haut; f.bas = m.bas;
    }
    for (k in (extra || {})) f[k] = extra[k];
    return f;
  }
  function serie(genre, liste, extra) { return liste.map(function (x) { return typeof x === 'string' ? fiche(genre, x, '', '', extra) : fiche(genre, x[0], x[1], x[2], extra); }); }

  var TROIS = ['pointille', 'cote', 'memoire'], DEUX = ['pointille', 'cote'];
  // Du plus simple au plus difficile ; tout est gardé par identifiant, l'ordre peut changer sans rien perdre.
  // 4 ans : les gestes, les capitales en bâtons, puis les chiffres ; sur les pointillés puis à côté, jamais de mémoire (c'est pour l'école élémentaire).
  // 7 ans : les lettres, les liaisons, les syllabes et les mots en minuscules, puis seulement les majuscules, le prénom, les phrases et la dictée.
  var ETAPES = {
    '4': [
      { id: 'verticaux', titre: 'Les traits debout', sous: 'De haut en bas', phases: ['pointille'], fiches: serie('geste', [['pluie', 'La pluie', 'La pluie tombe du nuage. Trace de haut en bas.'], ['herbe', 'La barrière', 'Plante les piquets de la barrière. De haut en bas.']]) },
      { id: 'horizontaux', titre: 'Les traits couchés', sous: 'De gauche à droite', phases: ['pointille'], fiches: serie('geste', [['rails', 'Les petites voitures', 'Les petites voitures roulent jusqu’au drapeau. Trace de gauche à droite.'], ['tricot', 'Les rayures du pull', 'Dessine les rayures du pull. De gauche à droite.']]) },
      { id: 'obliques', titre: 'Les traits penchés', sous: 'Ça glisse !', phases: ['pointille'], fiches: serie('geste', [['toboggan', 'Les toboggans', 'Glisse sur les toboggans. Pars d’en haut.'], ['montagnes', 'Les montagnes', 'Monte et descends les montagnes, sans lever le doigt.']]) },
      { id: 'ronds', titre: 'Les ronds', sous: 'On tourne vers la gauche', phases: ['pointille'], fiches: serie('geste', [['bulles', 'Les bulles', 'Fais le tour des bulles. Pars d’en haut et tourne vers la gauche.'], ['ballons', 'Les ballons', 'Fais le tour des ballons. Pars d’en haut et tourne vers la gauche.']]) },
      { id: 'ponts', titre: 'Les ponts', sous: 'On saute par-dessus', phases: ['pointille'], fiches: serie('geste', [['ponts', 'Les grands ponts', 'Saute de pierre en pierre par-dessus la rivière.'], ['sauts', 'Les sauts de grenouille', 'Saute comme la grenouille, de nénuphar en nénuphar.']]) },
      { id: 'vagues', titre: 'Les vagues', sous: 'Ça monte et ça descend', phases: ['pointille'], fiches: serie('geste', [['vagues', 'Les grandes vagues', 'Dessine les grandes vagues de la mer.'], ['vaguelettes', 'Les petites vagues', 'Dessine les petites vagues pour les poissons.']]) },
      { id: 'boucles', titre: 'Les boucles', sous: 'Ça monte et ça tourne', phases: ['pointille'], fiches: serie('geste', [['boucles', 'Les loopings', 'L’avion fait des loopings. Monte, tourne, et redescends.'], ['laine', 'Le fil de laine', 'Déroule le fil de laine en faisant des boucles.']]) },
      { id: 'coupes', titre: 'Les coupes', sous: 'On plonge dessous', phases: ['pointille'], fiches: serie('geste', [['coupes', 'La guirlande', 'Accroche la guirlande. Descends, puis remonte.'], ['bols', 'Les bols', 'Dessine les bols. Descends, puis remonte.']]) },
      { id: 'spirales', titre: 'Les spirales', sous: 'Comme l’escargot', phases: ['pointille'], fiches: serie('geste', [['escargot', 'L’escargot', 'Dessine la coquille de l’escargot. Pars du milieu et tourne, tourne.'], ['tourbillons', 'Les sucettes', 'Dessine les sucettes. Pars du milieu et tourne.']]) },
      { id: 'cap1', titre: 'Les lettres droites', sous: 'I L T H E F', phases: DEUX, fiches: serie('cap', ['I', 'L', 'T', 'H', 'E', 'F']) },
      { id: 'cap2', titre: 'Les lettres penchées', sous: 'A V N M', phases: DEUX, fiches: serie('cap', ['A', 'V', 'N', 'M']) },
      { id: 'cap3', titre: 'Les lettres en zigzag', sous: 'W X Y Z K', phases: DEUX, fiches: serie('cap', ['W', 'X', 'Y', 'Z', 'K']) },
      { id: 'cap4', titre: 'Les lettres rondes', sous: 'O C G Q', phases: DEUX, fiches: serie('cap', ['O', 'C', 'G', 'Q']) },
      { id: 'cap5', titre: 'Les lettres à ventre', sous: 'D P B R', phases: DEUX, fiches: serie('cap', ['D', 'P', 'B', 'R']) },
      { id: 'cap6', titre: 'Les lettres qui tournent', sous: 'U J S', phases: DEUX, fiches: serie('cap', ['U', 'J', 'S']) },
      { id: 'chiffres1', titre: 'Les chiffres 0 1 2 3 4', sous: 'Dans le bon sens', phases: DEUX, fiches: serie('chiffre', ['0', '1', '2', '3', '4']) },
      { id: 'chiffres2', titre: 'Les chiffres 5 6 7 8 9', sous: 'Dans le bon sens', phases: DEUX, fiches: serie('chiffre', ['5', '6', '7', '8', '9']) },
      { id: 'prenom', titre: 'Mon prénom', sous: 'En grandes lettres', phases: ['pointille', 'cote'], prenom: true, fiches: [] }
    ],
    '7': [
      { id: 'coupes', titre: 'Les coupes', sous: 'i u t', phases: TROIS, fiches: serie('cur', ['i', 'u', 't']) },
      { id: 'boucles', titre: 'Les boucles', sous: 'e l b h k f', phases: TROIS, fiches: serie('cur', ['e', 'l', 'b', 'h', 'k', 'f']) },
      { id: 'ronds', titre: 'Les ronds', sous: 'c o a d q g', phases: TROIS, fiches: serie('cur', ['c', 'o', 'a', 'd', 'q', 'g']) },
      { id: 'ponts', titre: 'Les ponts', sous: 'm n p', phases: TROIS, fiches: serie('cur', ['n', 'm', 'p']) },
      { id: 'autres1', titre: 'Quatre petites lettres', sous: 'r s v w', phases: TROIS, fiches: serie('cur', ['r', 's', 'v', 'w']) },
      { id: 'autres2', titre: 'Les jambages et le x', sous: 'j y z x', phases: TROIS, fiches: serie('cur', ['j', 'y', 'z', 'x']) },
      { id: 'liaisons1', titre: 'Les liaisons du bas', sous: 'le il un ma ti de', phases: TROIS, fiches: serie('cur', ['le', 'il', 'un', 'ma', 'ti', 'de']) },
      { id: 'liaisons2', titre: 'Les liaisons du haut', sous: 'après o, v, w, b', phases: TROIS, fiches: serie('cur', ['ou', 'on', 'oi', 've', ['vr', '', 'Les lettres v et r, attachées.'], ['br', '', 'Les lettres b et r, attachées.'], ['bl', '', 'Les lettres b et l, attachées.'], 'wa']) },
      { id: 'accents', titre: 'Accents, tréma, cédille', sous: 'é è ê à ù ç î ë', phases: TROIS, fiches: serie('cur', [['é', '', 'La lettre e, accent aigu.'], ['è', '', 'La lettre e, accent grave.'], ['ê', '', 'La lettre e, accent circonflexe.'], ['à', '', 'La lettre a, accent grave.'], ['ù', '', 'La lettre u, accent grave.'], ['ç', '', 'La lettre c, cédille.'], ['î', '', 'La lettre i, accent circonflexe.'], ['ë', '', 'La lettre e, tréma.']]) },
      { id: 'syllabes', titre: 'Les syllabes', sous: 'la mi ro tu che pou', phases: ['pointille', 'cote'], fiches: serie('cur', ['la', 'mi', 'ro', 'tu', 'che', 'pou']) },
      { id: 'mots1', titre: 'Petits mots', sous: 'lune ami papa chat vélo', phases: ['pointille', 'cote'], fiches: serie('cur', ['lune', 'ami', 'papa', 'chat', 'vélo']) },
      { id: 'mots2', titre: 'Mots plus longs', sous: 'école livre maman forêt garçon', phases: ['pointille', 'cote'], fiches: serie('cur', ['école', 'livre', 'maman', 'forêt', 'garçon']) },
      { id: 'maj1', titre: 'Les majuscules (1)', sous: 'L M N A C E', phases: TROIS, fiches: serie('cur', ['L', 'M', 'N', 'A', 'C', 'E']) },
      { id: 'maj2', titre: 'Les majuscules (2)', sous: 'I J P B R S', phases: TROIS, fiches: serie('cur', ['I', 'J', 'P', 'B', 'R', 'S']) },
      { id: 'prenom', titre: 'Mon prénom', sous: 'Avec sa majuscule', phases: ['pointille', 'cote', 'memoire'], prenom: true, fiches: [] },
      { id: 'phrases', titre: 'Les phrases', sous: 'Une majuscule, un point', phases: ['cote'], fiches: serie('cur', ['Le chat dort.', 'Papa lit.', 'Il a un vélo.', 'Marie rame.']) },
      { id: 'dictee', titre: 'La dictée', sous: 'Écoute, puis écris', phases: ['dictee'], fiches: serie('cur', ['ami', 'lune', 'vélo', 'papa', 'école', 'chat']) }
    ]
  };

  // le niveau où chaque page s'apprend d'habitude (pour Joueurs.avance) ; il se lit comme un âge
  var NIVEAUX = {
    '4': [3.5, 3.6, 3.8, 4, 4, 4.2, 4.3, 4.4, 4.5, 4.6, 4.8, 5, 5, 5.2, 5.3, 5.4, 5.6, 5.8],
    '7': [6, 6, 6.2, 6.3, 6.4, 6.5, 6.7, 6.8, 7, 7, 7, 7.2, 7.4, 7.5, 7.6, 7.7, 7.8]
  };

  window.Modeles = { PAS: PAS, ETAPES: ETAPES, NIVEAUX: NIVEAUX, SIGNES: SIGNES, serie: serie, fiche: fiche, mot: mot, capitale: capitale, capitales: capitales, MAJ_ACC: MAJ_ACC, CUR_ACC: CUR_ACC, boite: boite, regulier: regulier, CUR: CUR, MAJ: MAJ, CAPS: CAPS, CHIFFRES: CHIFFRES, GESTES: GESTES, SANS_ACCENT: SANS_ACCENT };
})();
