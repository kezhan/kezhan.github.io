// Les lettres : tous les tracés sont dessinés ici, à la main, trait par trait, dans l'ordre et le sens où on les apprend à l'école.
// Aucune police n'est utilisée. Sert à jeu-ecriture (modeles.js) et au module d'écriture commun (lettres.js, ecriture.js).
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
  function boite(tr) {
    var b = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 };
    tr.forEach(function (t) { t.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); });
    return b;
  }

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
  var SANS_ACCENT = { 'É': 'E', 'È': 'E', 'Ê': 'E', 'Ë': 'E', 'À': 'A', 'Â': 'A', 'Ä': 'A', 'Î': 'I', 'Ï': 'I', 'Ô': 'O', 'Ö': 'O', 'Ù': 'U', 'Û': 'U', 'Ü': 'U', 'Ç': 'C', 'Á': 'A', 'Í': 'I', 'Ó': 'O', 'Ú': 'U', 'Ñ': 'N' };
  var QUEL_ACCENT = { 'É': 'aigu', 'È': 'grave', 'Ê': 'circ', 'Ë': 'trema', 'À': 'grave', 'Â': 'circ', 'Ä': 'trema', 'Î': 'circ', 'Ï': 'trema', 'Ô': 'circ', 'Ö': 'trema', 'Ù': 'grave', 'Û': 'circ', 'Ü': 'trema', 'Ç': 'cedille', 'Á': 'aigu', 'Í': 'aigu', 'Ó': 'aigu', 'Ú': 'aigu', 'Ñ': 'tilde' };
  function accent(nom, cx, y, k) {       // y : le bas de l'accent ; k : taille
    k = k || 1;
    if (nom === 'aigu') return ['M' + (cx + 12 * k) + ' ' + (y - 34 * k) + ' L' + (cx - 8 * k) + ' ' + y];
    if (nom === 'grave') return ['M' + (cx - 12 * k) + ' ' + (y - 34 * k) + ' L' + (cx + 8 * k) + ' ' + y];
    if (nom === 'circ') return ['M' + (cx - 19 * k) + ' ' + y + ' L' + cx + ' ' + (y - 30 * k) + ' L' + (cx + 19 * k) + ' ' + y];
    if (nom === 'trema') return ['M' + (cx - 14 * k) + ' ' + (y - 16 * k), 'M' + (cx + 14 * k) + ' ' + (y - 16 * k)];
    if (nom === 'tilde') return ['M' + (cx - 24 * k) + ' ' + (y - 6 * k) + ' C' + (cx - 14 * k) + ' ' + (y - 30 * k) + ' ' + (cx - 4 * k) + ' ' + (y - 24 * k) + ' ' + cx + ' ' + (y - 14 * k) + ' C' + (cx + 6 * k) + ' ' + (y - 2 * k) + ' ' + (cx + 16 * k) + ' ' + y + ' ' + (cx + 24 * k) + ' ' + (y - 24 * k)];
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
    // œ : le e s'appuie sur le dos du o ; ß : le s long (la grande boucle), puis son petit ventre
    'œ': { e: [60, -94, 0.5, -1], c: 'C38 -110 8 -92 8 -50 C8 -14 24 2 42 2 C60 2 76 -18 76 -50 C76 -76 70 -90 58 -96 C70 -96 78 -76 80 -56 C104 -58 130 -72 126 -88 C119 -106 82 -106 80 -52 C80 -18 104 0 140 0', rond: 1 },
    'ß': { e: EB, c: 'L22 -240 C22 -318 84 -318 84 -240 C84 -190 66 -168 46 -160 C96 -156 104 -100 102 -64 C100 -10 66 8 40 -8 C62 4 96 0 122 0' },
    '-': { e: [20, -45, 1, 0], c: 'L62 -45', s: 'n', seul: 1 }
  };
  var CX = { e: 38, a: 40, u: 66, i: 40, o: 42, c: 44, y: 66, n: 72 };
  var CUR_ACC = { 'é': ['e', 'aigu'], 'è': ['e', 'grave'], 'ê': ['e', 'circ'], 'ë': ['e', 'trema'], 'à': ['a', 'grave'], 'â': ['a', 'circ'], 'ä': ['a', 'trema'],
    'î': ['i', 'circ'], 'ï': ['i', 'trema'], 'ô': ['o', 'circ'], 'ö': ['o', 'trema'], 'ù': ['u', 'grave'], 'û': ['u', 'circ'], 'ü': ['u', 'trema'], 'ÿ': ['y', 'trema'], 'ç': ['c', 'cedille'],
    'á': ['a', 'aigu'], 'í': ['i', 'aigu'], 'ó': ['o', 'aigu'], 'ú': ['u', 'aigu'], 'ñ': ['n', 'tilde'] };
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
  var MAJ_ACC = { 'É': ['E', 'aigu'], 'È': ['E', 'grave'], 'Ê': ['E', 'circ'], 'Ë': ['E', 'trema'], 'À': ['A', 'grave'], 'Â': ['A', 'circ'], 'Î': ['I', 'circ'], 'Ï': ['I', 'trema'], 'Ô': ['O', 'circ'], 'Ç': ['C', 'cedille'],
    'Ä': ['A', 'trema'], 'Ö': ['O', 'trema'], 'Ü': ['U', 'trema'], 'Á': ['A', 'aigu'], 'Í': ['I', 'aigu'], 'Ó': ['O', 'aigu'], 'Ú': ['U', 'aigu'], 'Ñ': ['N', 'tilde'] };
  var MAJ_CX = { E: 92, A: 112, I: 78, O: 108, C: 100, U: 100, N: 92 };

  // Les signes : l'apostrophe tout en haut du corps des lettres, la virgule sur la ligne, ? et ! hauts de deux interlignes, puis leur point.
  var SIGNES = {
    '’': { t: 'M16 -212 C22 -196 18 -182 8 -170', l: 26 }, ',': { t: 'M10 -8 C18 4 14 20 2 32', l: 40 },
    '¿': { t: 'M46 -98;M46 -62 C46 -10 10 0 8 46 C6 104 72 104 78 58', l: 92 }, '¡': { t: 'M22 -98;M22 -62 L22 96', l: 50 },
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

  (typeof window === 'undefined' ? globalThis : window).Cursive = { PAS: PAS, lire: lire, regulier: regulier, decale: decale, traits: traits, boite: boite, accent: accent, lien: lien, dir: dir, CHIFFRES: CHIFFRES, CAPS: CAPS, capitale: capitale, CUR: CUR, CUR_ACC: CUR_ACC,
    MAJ: MAJ, MAJ_ACC: MAJ_ACC, MAJ_CX: MAJ_CX, SIGNES: SIGNES, SANS_ACCENT: SANS_ACCENT, QUEL_ACCENT: QUEL_ACCENT, mot: mot, capitales: capitales };
})();
