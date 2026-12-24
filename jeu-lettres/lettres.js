// L'école des lettres : les modèles. Chaque signe est une suite de traits, dans l'ordre et le sens où on les écrit à l'école.
// Repère : y vers le bas, ligne d'écriture à y = 300, un interligne Seyès = 100.
//   capitales et chiffres : de 0 à 300 ; cursives : corps de 200 à 300, boucles hautes à 0, d et t à 100, jambages à 500.
// Chemins : M x y, L x y, C (cubique), Q (quadratique), E cx cy rx ry a0 a1 (arc d'ellipse, angles en degrés, 0 = à droite,
// 90 = en bas, 270 = en haut ; a1 < a0 tourne comme un rond d'écolier, vers la gauche). « ; » sépare les traits.
(function () {
  'use strict';
  var PAS = 4;

  function lire(txt, depart) {           // un trait -> points bruts ; depart : point courant si le trait ne commence pas par M
    var t = txt.replace(/([MLCQE])/g, ' $1 ').trim().split(/[\s,]+/), i = 0, pts = [], c = depart ? { x: depart.x, y: depart.y } : null;
    function n() { return parseFloat(t[i++]); }
    function va(x, y) { c = { x: x, y: y }; pts.push(c); }
    if (c) pts.push(c);
    while (i < t.length) {
      var k = t[i++], a, b, d, e, f, g, s, u;
      if (k === 'M') { va(n(), n()); }
      else if (k === 'L') { va(n(), n()); }
      else if (k === 'Q') {
        a = n(); b = n(); d = n(); e = n(); var q0 = c;
        for (s = 1; s <= 20; s++) { u = s / 20; va((1 - u) * (1 - u) * q0.x + 2 * u * (1 - u) * a + u * u * d, (1 - u) * (1 - u) * q0.y + 2 * u * (1 - u) * b + u * u * e); }
      } else if (k === 'C') {
        a = n(); b = n(); d = n(); e = n(); f = n(); g = n(); var p0 = c;
        for (s = 1; s <= 28; s++) {
          u = s / 28; var v = 1 - u;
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
  function regulier(pts) {               // rééchantillonne à pas constant ; un point seul reste un point (le point du i)
    if (pts.length < 2) return pts.slice();
    var out = [pts[0]], reste = PAS, i, a, b, d, u;
    for (i = 1; i < pts.length; i++) {
      a = pts[i - 1]; b = pts[i]; d = Math.hypot(b.x - a.x, b.y - a.y);
      if (!d) continue;
      u = reste;
      while (u <= d) { out.push({ x: a.x + (b.x - a.x) * u / d, y: a.y + (b.y - a.y) * u / d }); u += PAS; }
      reste = u - d;
    }
    var f = pts[pts.length - 1], l = out[out.length - 1];
    if (Math.hypot(f.x - l.x, f.y - l.y) > 0.5) out.push(f);
    return out;
  }
  function decale(pts, dx, dy) { return pts.map(function (p) { return { x: p.x + dx, y: p.y + (dy || 0) }; }); }
  function traits(txt) { return txt.split(';').map(function (s) { return regulier(lire(s)); }); }

  // ---------- les gestes d'avant les lettres ----------
  function suite(n, f) { var s = []; for (var i = 0; i < n; i++) s.push(f(i)); return s; }
  var spirale = (function () { var s = 'M', i, a, r; for (i = 0; i <= 150; i++) { a = -i / 150 * 2.6 * 2 * Math.PI; r = 8 + 132 * i / 150; s += (i ? ' L' : '') + ' ' + (160 + r * Math.cos(a)).toFixed(1) + ' ' + (150 + r * Math.sin(a)).toFixed(1); } return s; })();
  var GESTES = {
    pluie: suite(5, function (i) { var x = 60 + i * 130; return 'M' + x + ' 20 L' + x + ' 280'; }).join(';'),
    routes: 'M40 50 L660 50;M40 150 L660 150;M40 250 L660 250',
    montagnes: 'M30 280 L130 30 L230 280 L330 30 L430 280 L530 30 L630 280',
    chateau: 'M30 280 L30 90 L150 90 L150 280 L270 280 L270 90 L390 90 L390 280 L510 280 L510 90 L630 90 L630 280',
    ponts: 'M30 280 ' + suite(4, function (i) { var x = 30 + i * 150; return 'C' + x + ' -20 ' + (x + 150) + ' -20 ' + (x + 150) + ' 280'; }).join(' '),
    coupes: 'M30 30 ' + suite(4, function (i) { var x = 30 + i * 150; return 'C' + x + ' 330 ' + (x + 150) + ' 330 ' + (x + 150) + ' 30'; }).join(' '),
    vagues: 'M30 160 ' + suite(3, function (i) { var x = 30 + i * 200; return 'C' + (x + 40) + ' 20 ' + (x + 70) + ' 20 ' + (x + 100) + ' 160 C' + (x + 130) + ' 300 ' + (x + 160) + ' 300 ' + (x + 200) + ' 160'; }).join(' '),
    ronds: suite(3, function (i) { return 'E' + (130 + i * 250) + ' 150 105 120 270 -90'; }).join(';'),
    escargot: spirale,
    boucles: 'M20 285 ' + suite(4, function (i) { var x = 20 + i * 150; return 'C' + (x + 60) + ' 280 ' + (x + 135) + ' 170 ' + (x + 135) + ' 95 C' + (x + 135) + ' 5 ' + (x + 55) + ' 5 ' + (x + 55) + ' 95 C' + (x + 55) + ' 190 ' + (x + 80) + ' 285 ' + (x + 150) + ' 285'; }).join(' '),
    soleil: 'E200 150 70 70 270 -90;M200 60 L200 5;M264 86 L303 47;M290 150 L345 150;M264 214 L303 253;M200 240 L200 295;M136 214 L97 253;M110 150 L55 150;M136 86 L97 47'
  };

  // ---------- chiffres ----------
  var CHIFFRES = {
    '0': 'E150 150 105 150 270 -90',
    '1': 'M65 115 L175 0 L175 300',
    '2': 'M65 85 C65 -28 238 -28 238 82 C238 160 110 215 58 300 L250 300',
    '3': 'M65 45 C110 -20 232 -15 232 75 C232 128 175 148 125 148 C190 148 246 170 246 225 C246 320 100 325 55 250',
    '4': 'M185 0 L45 205 L255 205;M195 95 L195 300',
    '5': 'M90 0 L78 132 C150 92 246 120 246 207 C246 322 100 325 55 250;M90 0 L235 0',
    '6': 'M215 12 C110 40 55 140 55 212 C55 328 242 328 242 212 C242 112 80 112 56 212',
    '7': 'M55 0 L245 0 L120 300;M105 155 L230 155',
    '8': 'M208 48 C182 -16 75 -16 75 70 C75 132 236 158 236 230 C236 322 64 322 64 230 C64 158 226 132 226 70 C226 44 216 36 208 48',
    '9': 'M236 100 C236 -33 64 -33 64 100 C64 233 236 233 236 100 L236 190 C236 322 120 330 68 268'
  };

  // ---------- capitales en bâtons ----------
  var CAPS = {
    A: 'M150 0 L30 300;M150 0 L270 300;M78 185 L222 185',
    B: 'M60 0 L60 300;M60 0 C225 0 225 142 60 142 C255 142 255 300 60 300',
    C: 'E150 150 120 150 312 48',
    D: 'M60 0 L60 300;M60 0 C305 0 305 300 60 300',
    E: 'M60 0 L60 300;M60 0 L225 0;M60 150 L195 150;M60 300 L225 300',
    F: 'M60 0 L60 300;M60 0 L225 0;M60 150 L195 150',
    G: 'E150 150 120 150 312 0 L175 150',
    H: 'M60 0 L60 300;M240 0 L240 300;M60 150 L240 150',
    I: 'M150 0 L150 300',
    J: 'M195 0 L195 205 C195 332 60 332 50 222',
    K: 'M60 0 L60 300;M235 0 L60 160;M60 160 L245 300',
    L: 'M60 0 L60 300 L225 300',
    M: 'M40 0 L40 300;M40 0 L150 195 L260 0 L260 300',
    N: 'M60 0 L60 300;M60 0 L240 300;M240 0 L240 300',
    O: 'E150 150 130 150 270 -90',
    P: 'M60 0 L60 300;M60 0 C235 0 235 160 60 160',
    Q: 'E150 150 130 150 270 -90;M190 215 L275 312',
    R: 'M60 0 L60 300;M60 0 C235 0 235 160 60 160 L235 300',
    S: 'M236 55 C200 -18 60 -18 60 75 C60 150 242 150 242 225 C242 322 80 322 55 242',
    T: 'M150 0 L150 300;M40 0 L260 0',
    U: 'M60 0 L60 200 C60 335 240 335 240 200 L240 0',
    V: 'M40 0 L150 300 L260 0',
    W: 'M15 0 L85 300 L150 50 L215 300 L285 0',
    X: 'M50 0 L250 300;M250 0 L50 300',
    Y: 'M40 0 L150 150;M260 0 L150 150 L150 300',
    Z: 'M50 0 L250 0 L50 300 L250 300',
    '-': 'M90 170 L210 170'
  };
  var ACCENTS = { 'É': ['E', 'aigu'], 'È': ['E', 'grave'], 'Ê': ['E', 'circ'], 'Ë': ['E', 'trema'], 'À': ['A', 'grave'], 'Â': ['A', 'circ'],
    'Î': ['I', 'circ'], 'Ï': ['I', 'trema'], 'Ô': ['O', 'circ'], 'Ù': ['U', 'grave'], 'Û': ['U', 'circ'], 'Ü': ['U', 'trema'], 'Ç': ['C', 'cedille'] };
  function accentCap(nom, cx) {
    if (nom === 'aigu') return 'M' + (cx + 28) + ' -85 L' + (cx - 22) + ' -30';
    if (nom === 'grave') return 'M' + (cx - 28) + ' -85 L' + (cx + 22) + ' -30';
    if (nom === 'circ') return 'M' + (cx - 45) + ' -30 L' + cx + ' -85 L' + (cx + 45) + ' -30';
    if (nom === 'trema') return 'M' + (cx - 35) + ' -55;M' + (cx + 35) + ' -55';
    return 'M150 300 C190 322 180 372 125 360';
  }
  function capitale(ch) {
    if (CAPS[ch]) return traits(CAPS[ch]);
    var a = ACCENTS[ch]; if (!a) return null;
    var base = traits(CAPS[a[0]]), xs = [].concat.apply([], base).map(function (p) { return p.x; });
    var cx = a[0] === 'E' ? 140 : Math.round((Math.min.apply(0, xs) + Math.max.apply(0, xs)) / 2);
    return base.concat(traits(accentCap(a[1], cx)));
  }

  // ---------- cursives minuscules ----------
  // t : le tracé principal, « | » sépare le trait d'attaque (depuis la ligne) du corps ; x : traits suivants sans lever le fil du mot
  // (le x) ; ap : ce qu'on pose après le mot (points, barres, accents) ; av : avance ; s : sortie 'b' basse, 'h' haute, 'n' on lève.
  // rond : la lettre commence en haut à droite du rond ; en début de mot elle n'a pas de trait d'attaque.
  var ATT = 'M0 300 C22 298 42 252 45 200 |', ROND = 'M0 300 C16 292 18 205 73 207 |', OV = ' E56 250 34 50 300 ';
  function bas(x) { return ' L' + x + ' 268 C' + x + ' 292 ' + (x + 10) + ' 300 ' + (x + 28) + ' 300'; }
  var BOUCLE = 'M0 300 Q22 285 30 215 | C38 145 76 110 76 60 C76 -20 30 -20 30 60';
  function queue(x) { return ' L' + x + ' 440 C' + x + ' 512 ' + (x - 50) + ' 512 ' + (x - 50) + ' 448 C' + (x - 50) + ' 380 ' + (x - 10) + ' 300 ' + (x + 33) + ' 300'; }
  var CUR = {
    i: { t: ATT + bas(45), ap: ['M45 150'], av: 73 },
    u: { t: ATT + ' L45 250 C45 316 100 316 100 240 L100 200' + bas(100), av: 128 },
    t: { t: 'M0 300 C22 298 45 230 45 100 |' + bas(45), ap: ['M18 200 L74 200'], av: 73 },
    e: { t: 'M0 300 Q25 298 45 275 | C58 260 65 245 65 232 C65 188 18 188 18 245 C18 285 40 300 70 300', av: 70 },
    l: { t: BOUCLE + bas(30), av: 58 },
    b: { t: BOUCLE + ' L30 250 C30 316 88 316 88 248 L88 203', av: 88, s: 'h' },
    h: { t: BOUCLE + ' L30 300 L30 250 C30 186 84 186 84 250' + bas(84), av: 112 },
    k: { t: BOUCLE + ' L30 300 L30 252 C32 206 82 192 82 224 C82 250 56 254 38 250 C62 252 72 268 78 284 C82 296 92 300 108 300', av: 108 },
    f: { t: BOUCLE + ' L30 445 C30 516 78 516 78 445 C78 385 56 325 30 300 L72 300', av: 72 },
    j: { t: ATT + queue(45), ap: ['M45 150'], av: 78 },
    y: { t: ATT + ' L45 250 C45 316 100 316 100 240 L100 200' + queue(100), av: 133 },
    c: { t: ROND + OV + '90 C72 300 86 300 100 300', av: 100, rond: 1 },
    o: { t: ROND + OV + '-60 Q88 197 100 200', av: 100, s: 'h', rond: 1 },
    a: { t: ROND + OV + '-20 L90 200' + bas(90), av: 118, rond: 1 },
    d: { t: ROND + OV + '-20 L90 100' + bas(90), av: 118, rond: 1 },
    q: { t: ROND + OV + '-20 L90 200 L90 480', av: 104, s: 'n', rond: 1 },
    g: { t: ROND + OV + '-20 L90 200' + queue(90), av: 123, rond: 1 },
    n: { t: 'M0 300 C4 250 12 202 33 202 | C52 202 55 232 55 255 L55 300 L55 250 C55 186 105 186 105 250' + bas(105), av: 133 },
    m: { t: 'M0 300 C4 250 12 202 33 202 | C52 202 55 232 55 255 L55 300 L55 250 C55 186 105 186 105 250 L105 300 L105 250 C105 186 155 186 155 250' + bas(155), av: 183 },
    p: { t: ATT + ' L45 480 L45 250 C45 186 97 186 97 250' + bas(97), av: 125 },
    r: { t: 'M0 300 C16 292 34 240 40 192 | C46 214 62 210 76 202' + bas(76), av: 104 },
    s: { t: 'M0 300 C20 296 46 240 58 196 | C66 226 86 250 80 278 C74 304 44 304 24 290 C48 300 78 300 100 300', av: 100 },
    v: { t: 'M0 300 C4 250 12 202 30 202 | C50 204 48 240 48 256 C48 316 98 316 98 250 L98 203', av: 98, s: 'h' },
    w: { t: ATT + ' L45 250 C45 316 97 316 97 250 L97 212 L97 250 C97 316 149 316 149 250 L149 203', av: 149, s: 'h' },
    x: { t: 'M0 300 C14 298 8 216 28 203 | C50 190 60 225 60 250 C60 286 40 306 12 296', x: ['M114 224 C110 194 62 190 60 250 C58 300 90 300 118 300'], av: 118 },
    z: { t: 'M0 300 C6 250 14 204 36 204 | C72 204 74 252 40 296 C80 300 88 380 88 440 C88 512 38 512 38 448 C38 380 80 300 122 300', av: 122 }
  };
  var CUR_ACC = { 'é': ['e', 'M56 148 L34 178'], 'è': ['e', 'M30 148 L52 178'], 'ê': ['e', 'M24 180 L42 152 L60 180'], 'à': ['a', 'M44 148 L66 178'],
    'â': ['a', 'M38 180 L56 152 L74 180'], 'ù': ['u', 'M60 148 L82 178'], 'î': ['i', 'M27 180 L45 152 L63 180'], 'ô': ['o', 'M38 180 L56 152 L74 180'],
    'ç': ['c', 'M58 300 C76 316 70 342 44 336'] };
  Object.keys(CUR_ACC).forEach(function (k) {
    var b = CUR[CUR_ACC[k][0]], o = {}; for (var p in b) o[p] = b[p];
    o.ap = (k === 'î' ? [] : (b.ap || []).slice()).concat([CUR_ACC[k][1]]); CUR[k] = o;
  });

  function mot(txt) {                    // un mot en cursive : le fil continu, puis les points, barres et accents
    var out = [], apres = [], fil = null, ox = 0, sortie = 'n', i;
    function ferme() { if (fil) { out.push(fil); fil = null; } }
    for (i = 0; i < txt.length; i++) {
      var d = CUR[txt[i]]; if (!d) continue;
      var morceaux = d.t.split('|'), att = decale(lire(morceaux[0]), ox), S = att[att.length - 1], A = att[att.length - 2];
      if (sortie === 'n') { ferme(); fil = d.rond ? [S] : att; }
      else if (sortie === 'b') fil = fil.concat(att.slice(1));
      else {                             // la lettre d'avant finit en haut : petite guirlande depuis le haut
        var n = Math.hypot(S.x - A.x, S.y - A.y) || 1, dist = Math.hypot(S.x - ox, S.y - 200), L = Math.max(12, dist * 0.4);
        var bz = 'C' + (ox + dist * 0.3) + ' ' + (200 + Math.min(26, dist * 0.45)) + ' ' + (S.x - (S.x - A.x) / n * L) + ' ' + (S.y - (S.y - A.y) / n * L) + ' ' + S.x + ' ' + S.y;
        fil = fil.concat(lire(bz, { x: ox, y: 200 }).slice(1));
      }
      fil = fil.concat(decale(lire(morceaux[1], { x: S.x - ox, y: S.y }), ox).slice(1));
      (d.x || []).forEach(function (s) { ferme(); fil = decale(lire(s), ox); });
      (d.ap || []).forEach(function (s) { apres.push(decale(lire(s), ox)); });
      sortie = d.s || 'b'; ox += d.av;
      if (sortie === 'n') ferme();
    }
    if (fil) {                           // la petite queue de fin de mot
      var f = fil[fil.length - 1];
      fil = fil.concat(lire(sortie === 'h' ? 'C' + (f.x + 8) + ' 214 ' + (f.x + 22) + ' 212 ' + (f.x + 32) + ' 197' : 'C' + (f.x + 12) + ' 300 ' + (f.x + 24) + ' 290 ' + (f.x + 32) + ' 268', f).slice(1));
      ferme();
    }
    return out.concat(apres).map(regulier);
  }

  function boite(tr) {
    var b = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 };
    tr.forEach(function (t) { t.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); });
    return b;
  }
  function recentre(tr) {                // ramène le bord gauche à 0
    var b = boite(tr); return tr.map(function (t) { return decale(t, -b.x0); });
  }

  // ---------- les pages d'écriture ----------
  function fiche(genre, id, nom, quoi) {
    var tr = genre === 'geste' ? traits(GESTES[id]) : genre === 'chiffre' ? traits(CHIFFRES[id]) : genre === 'cap' ? capitale(id) : mot(id);
    tr = recentre(tr);
    var b = boite(tr), haut, basY;
    if (genre === 'cur') { haut = Math.min(b.y0, 100) < 100 ? -10 : 90; basY = b.y1 > 330 ? 510 : 330; } else { haut = Math.min(-10, b.y0 - 12); basY = Math.max(310, b.y1 + 12); }
    return { id: (genre === 'cur' ? 'c-' : genre === 'cap' ? 'M-' : genre === 'chiffre' ? 'n-' : 'g-') + id, genre: genre, nom: nom || id, quoi: quoi || '', traits: tr, l: b.x1, haut: haut, bas: basY };
  }
  function serie(genre, liste) { return liste.map(function (x) { return typeof x === 'string' ? fiche(genre, x) : fiche(genre, x[0], x[1], x[2]); }); }

  // Du plus simple au plus difficile ; ce qui est écrit est gardé par identifiant, l'ordre peut changer sans rien perdre.
  // 4 ans : les gestes, puis les capitales en bâtons, puis seulement les chiffres (plus de courbes, plutôt pour la grande section).
  var PAGES = {
    '4': [
      { id: 'lignes', titre: 'Les lignes', sous: 'Tout droit !', fiches: serie('geste', [['pluie', '', 'La pluie tombe : de haut en bas'], ['routes', '', 'Les routes : de gauche à droite'], ['montagnes', '', 'Les montagnes pointues'], ['chateau', '', 'Les créneaux du château']]) },
      { id: 'ponts', titre: 'Les ponts et les vagues', sous: 'Ça saute et ça ondule', fiches: serie('geste', [['ponts', '', 'Les ponts : on saute par-dessus'], ['coupes', '', 'Les coupes : on plonge dessous'], ['vagues', '', 'Les vagues de la mer']]) },
      { id: 'ronds', titre: 'Les ronds et les boucles', sous: 'Ça tourne', fiches: serie('geste', [['ronds', '', 'Les ronds : on part d’en haut, vers la gauche'], ['soleil', '', 'Le soleil et ses rayons'], ['escargot', '', 'La coquille de l’escargot'], ['boucles', '', 'Les boucles qui montent']]) },
      { id: 'droites', titre: 'Les lettres toutes droites', sous: 'I L T H E F', fiches: serie('cap', ['I', 'L', 'T', 'H', 'E', 'F']) },
      { id: 'penchees', titre: 'Les lettres penchées', sous: 'V A N M W', fiches: serie('cap', ['V', 'A', 'N', 'M', 'W']) },
      { id: 'croisees', titre: 'Les lettres qui se croisent', sous: 'X Y Z K', fiches: serie('cap', ['X', 'Y', 'Z', 'K']) },
      { id: 'rondes', titre: 'Les lettres rondes', sous: 'O Q C G D', fiches: serie('cap', ['O', 'Q', 'C', 'G', 'D']) },
      { id: 'courbes', titre: 'Les lettres à bosses', sous: 'U J P B R S', fiches: serie('cap', ['U', 'J', 'P', 'B', 'R', 'S']) },
      { id: 'chiffres1', titre: 'Les chiffres de 0 à 4', sous: '0 1 2 3 4', fiches: serie('chiffre', ['0', '1', '2', '3', '4']) },
      { id: 'chiffres2', titre: 'Les chiffres de 5 à 9', sous: '5 6 7 8 9', fiches: serie('chiffre', ['5', '6', '7', '8', '9']) },
      { id: 'prenom', titre: 'Mon prénom', sous: 'Rien que pour moi', prenom: true, fiches: [] }
    ],
    '7': [
      { id: 'pointes', titre: 'Les pointes', sous: 'i u t j y', fiches: serie('cur', ['i', 'u', 't', 'j', 'y']) },
      { id: 'boucles', titre: 'Les boucles', sous: 'e l b h k f', fiches: serie('cur', ['e', 'l', 'b', 'h', 'k', 'f']) },
      { id: 'ronds', titre: 'Les ronds', sous: 'c o a d q g', fiches: serie('cur', ['c', 'o', 'a', 'd', 'q', 'g']) },
      { id: 'ponts', titre: 'Les ponts', sous: 'n m p r v w', fiches: serie('cur', ['n', 'm', 'p', 'r', 'v', 'w']) },
      { id: 'malices', titre: 'Les malicieuses', sous: 's x z é à ç', fiches: serie('cur', ['s', 'x', 'z', 'é', 'à', 'ç']) },
      { id: 'liaisons1', titre: 'Les liaisons du bas', sous: 'il le un ch ai eu', fiches: serie('cur', ['il', 'le', 'un', 'ch', 'ai', 'eu']) },
      { id: 'liaisons2', titre: 'Les liaisons du haut', sous: 'ou on oi br ve bl', fiches: serie('cur', ['ou', 'on', 'oi', 'br', 've', 'bl']) },
      // tirage : la page propose ce nombre de mots, pris au hasard dans la liste (ceux qu'on n'a pas encore écrits d'abord)
      { id: 'mots1', titre: 'Petits mots', sous: 'ami lune papa…', tirage: 5, fiches: serie('cur', ['ami', 'lune', 'papa', 'chat', 'vélo', 'moto', 'rose', 'nuit', 'joli', 'pomme']) },
      { id: 'mots2', titre: 'Mots de l’école', sous: 'école livre bravo…', tirage: 5, fiches: serie('cur', ['école', 'livre', 'stylo', 'maman', 'bravo', 'table', 'crayon', 'élève', 'lire', 'mardi']) }
    ]
  };

  window.Lettres = { PAGES: PAGES, fiche: fiche, mot: mot, capitale: capitale, boite: boite, recentre: recentre, CUR: CUR, CAPS: CAPS, ACCENTS: ACCENTS, CHIFFRES: CHIFFRES, GESTES: GESTES, PAS: PAS };
})();
