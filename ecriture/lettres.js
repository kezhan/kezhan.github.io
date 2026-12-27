// Les lettres attendues : pour chaque signe, toutes les façons correctes de le tracer (attaché ou script, en levant ou non, haut ou court).
// Même repère que cursive.js : la ligne est y = 0, y descend, le corps des petites lettres vaut 100. En script et en attaché court les hampes
// montent à 200 et les jambages descendent à 100 ; en attaché à la française (Seyès), à 300 et à 200.
// forme(ch) -> [{ s: 'lie' | 'script', t: [traits], m: [marques], mal: '' | 'sens' | 'ordre' }] ; pose(texte, style) -> le modèle à montrer.
(function () {
  'use strict';
  var C = window.Cursive;
  // « | » sépare les façons de faire, « ; » les traits (le crayon se lève), comme dans cursive.js
  var ROND = 'M84 -78 C74 -106 10 -106 10 -50 C10 8 74 8 84 -40', ROND2 = 'M62 -98 C40 -108 10 -96 10 -50 C10 8 74 8 84 -46 L84 -98 ';
  var SCRIPT = {
    a: ROND + ' L84 -100 L84 0|' + ROND + ' L84 -60;M84 -100 L84 0|M84 -100 L84 0;M84 -78 C74 -106 10 -106 10 -50 C10 8 74 8 84 -22|M20 -84 C40 -106 82 -106 82 -66 L82 0;M82 -58 C40 -64 8 -52 10 -26 C14 6 66 4 82 -24',
    b: 'M14 -200 L14 0 L14 -50 C14 -112 88 -112 88 -50 C88 10 14 10 14 -40|M14 -200 L14 0;M14 -60 C24 -112 88 -112 88 -50 C88 10 24 10 14 -30|M14 -200 L14 -40 C16 10 88 10 88 -50 C88 -112 18 -108 14 -50',
    c: 'M84 -78 C70 -108 10 -108 10 -50 C10 8 70 8 84 -22',
    d: ROND + ' L84 -200 L84 0|' + ROND + ' L84 -60;M84 -200 L84 0',
    e: 'M12 -52 L84 -52 C84 -114 10 -114 10 -50 C10 8 66 8 82 -20',
    f: 'M72 -186 C54 -208 32 -200 32 -160 L32 0',
    g: ROND + ' L84 -100 L84 50 C84 112 20 112 12 74|' + ROND + ' L84 -60;M84 -100 L84 50 C84 112 20 112 12 74',
    h: 'M14 -200 L14 0 L14 -55 C14 -112 80 -112 80 -55 L80 0|M14 -200 L14 0;M14 -55 C20 -112 80 -112 80 -55 L80 0',
    i: 'M14 -100 L14 0|M14 -100 L14 -22 C14 0 26 2 38 -8',
    j: 'M44 -100 L44 50 C44 108 6 108 -4 82',
    k: 'M14 -200 L14 0;M76 -100 L16 -44 L78 0|M14 -200 L14 0;M76 -100 L16 -44;M30 -56 L78 0|M14 -200 L14 0 L14 -44 L76 -100 L30 -56 L78 0',
    l: 'M14 -200 L14 0|M14 -200 L14 -24 C14 0 28 2 42 -8',
    m: 'M14 -100 L14 0 L14 -58 C16 -112 66 -112 66 -58 L66 0 L66 -58 C68 -112 118 -112 118 -58 L118 0|M14 -100 L14 0;M14 -58 C18 -112 66 -112 66 -58 L66 0;M66 -58 C70 -112 118 -112 118 -58 L118 0',
    n: 'M14 -100 L14 0 L14 -55 C14 -112 80 -112 80 -55 L80 0|M14 -100 L14 0;M14 -55 C20 -112 80 -112 80 -55 L80 0',
    o: 'E48 -50 38 50 -60 -430|E48 -50 38 50 -90 -455|E48 -50 38 50 -120 -485',
    p: 'M14 -100 L14 100 L14 -50 C14 -112 88 -112 88 -50 C88 10 14 10 14 -40|M14 -100 L14 100;M14 -60 C24 -112 88 -112 88 -50 C88 10 24 10 14 -30',
    q: ROND + ' L84 -100 L84 100|' + ROND + ' L84 -60;M84 -100 L84 100',
    r: 'M14 -100 L14 0 L14 -55 C18 -92 42 -110 64 -94|M14 -100 L14 0;M14 -55 C18 -92 42 -110 64 -94',
    s: 'M74 -80 C60 -108 12 -108 14 -74 C16 -46 76 -56 76 -26 C76 8 20 8 8 -18',
    t: 'M30 -170 L30 0|M30 -170 L30 -26 C30 2 48 4 64 -8',
    u: 'M14 -100 L14 -42 C14 12 80 12 80 -45 L80 -100 L80 0|M14 -100 L14 -42 C14 12 80 12 80 -45 L80 -100|M14 -100 L14 -42 C14 12 80 12 80 -45;M80 -100 L80 0',
    v: 'M10 -100 L46 0 L82 -100|M10 -100 L46 0;M82 -100 L46 0', w: 'M8 -100 L36 0;M62 -100 L36 0;M62 -100 L88 0;M116 -100 L88 0|M8 -100 L36 0 L62 -90 L88 0 L116 -100|M10 -100 C10 14 62 14 62 -46 L62 -90 L62 -46 C62 14 114 14 114 -100',
    x: 'M12 -100 L80 0;M80 -100 L12 0|M80 -100 L12 0;M12 -100 L80 0',
    y: 'M12 -100 L46 -8;M82 -100 L28 100|M12 -100 L46 -8 L82 -100 L28 100|M14 -100 L14 -42 C14 12 80 12 80 -45 L80 -100 L80 50 C80 112 20 112 12 74',
    z: 'M12 -100 L80 -100 L12 0 L82 0|M12 -100 L80 -100;M80 -100 L12 0;M12 0 L82 0|M12 -100 L80 -100 L12 0;M12 0 L82 0',
    'œ': 'E46 -50 36 50 -60 -420;M84 -52 L150 -52 C150 -114 84 -114 84 -50 C84 8 136 8 150 -20|E46 -50 36 50 -60 -360 L150 -52 C150 -114 84 -114 84 -50 C84 8 136 8 150 -20',
    'ß': 'M14 0 L14 -150 C14 -214 80 -214 80 -160 C80 -124 58 -112 44 -108 C88 -104 96 -76 94 -48 C92 -8 60 6 36 -6|M14 -150 L14 0;M14 -150 C16 -214 80 -214 80 -160 C80 -124 58 -112 44 -108 C88 -104 96 -76 94 -48 C92 -8 60 6 36 -6|M14 100 L14 -150 C14 -214 80 -214 80 -160 C80 -124 58 -112 44 -108 C88 -104 96 -76 94 -48 C92 -8 60 6 36 -6',
    '.': 'M8 -4', ',': 'M10 -8 C16 4 12 18 2 30', '-': 'M10 -50 L64 -50', '’': 'M16 -200 C20 -186 16 -172 8 -160|M12 -200 L10 -160',
    '!': 'M14 -200 L14 -52;M14 -4', '?': 'M8 -165 C10 -215 74 -215 70 -160 C66 -120 38 -115 38 -52;M38 -4',
    '¡': 'M14 -98;M14 -62 L14 96|M14 -200;M14 -160 L14 0|M14 -62 L14 96;M14 -98', '¿': 'M46 -98;M46 -62 C46 -10 10 0 8 46 C6 104 72 104 78 58|M46 -200;M46 -160 C46 -110 10 -98 8 -52 C6 4 72 4 78 -40|M46 -62 C46 -10 10 0 8 46 C6 104 72 104 78 58;M46 -98',
    '&': 'M112 0 C80 -40 24 -110 24 -154 C24 -214 84 -210 80 -160 C76 -112 6 -106 8 -48 C10 22 92 14 108 -84'
  };
  // d'autres façons de tracer les capitales et les chiffres (repère de cursive.js : hautes de 300)
  var CAPS2 = {
    A: 'M15 0 L100 -300 L185 0;M48 -112 L152 -112', B: 'M40 -300 L40 0 L40 -300 C172 -300 172 -160 40 -160 C196 -160 196 0 40 0', D: 'M40 -300 L40 0 L40 -300 C232 -300 232 0 40 0',
    E: 'M172 -300 L40 -300 L40 0 L172 0;M40 -150 L152 -150|M40 -300 L40 0 L172 0;M40 -300 L172 -300;M40 -150 L152 -150', F: 'M172 -300 L40 -300 L40 0;M40 -150 L152 -150',
    G: 'E108 -150 92 150 -42 -360;M112 -150 L200 -150 L200 0', H: 'M40 -300 L40 0;M40 -150 L165 -150;M165 -300 L165 0', I: 'M60 -300 L60 0;M20 -300 L100 -300;M20 0 L100 0|M20 -300 L100 -300;M60 -300 L60 0;M20 0 L100 0|M0 -230 L60 -300 L60 0',
    J: 'M140 -300 L140 -80 C140 26 30 26 24 -72;M80 -300 L190 -300', K: 'M40 -300 L40 0;M172 -300 L42 -146;M70 -170 L178 0', M: 'M30 0 L30 -300 L118 -110 L206 -300 L206 0|M30 -300 L30 0 L30 -300 L118 -110 L206 -300 L206 0|M30 -300 L30 0;M30 -300 L118 -110;M206 -300 L118 -110;M206 -300 L206 0',
    N: 'M40 0 L40 -300 L172 0 L172 -300|M40 -300 L40 0 L40 -300 L172 0 L172 -300|M40 -300 L40 0;M40 -300 L172 0 L172 -300', O: 'E112 -150 96 150 -90 -455', P: 'M40 -300 L40 0 L40 -300 C182 -300 182 -140 40 -140', R: 'M40 -300 L40 0 L40 -300 C182 -300 182 -140 40 -140 L178 0|M40 -300 L40 0;M40 -300 C182 -300 182 -140 40 -140;M80 -140 L178 0',
    T: 'M20 -300 L180 -300;M100 -300 L100 0', U: 'M40 -300 L40 -92 C40 30 172 30 172 -92 L172 -300 L172 0', V: 'M20 -300 L100 0;M180 -300 L100 0', X: 'M176 -300 L30 0;M30 -300 L176 0', Y: 'M175 -300 L70 0;M25 -300 L100 -152|M25 -300 L100 -152 L175 -300;M100 -152 L100 0',
    '1': 'M120 -300 L120 0|M60 -240 L120 -300 L120 0', '4': 'M60 -300 L20 -92 L186 -92;M140 -192 L140 0|M128 -300 L20 -92 L186 -92;M128 -300 L128 0', '7': 'M25 -300 L176 -300 L72 0', '9': 'M170 -212 C170 -330 30 -330 30 -212 C30 -100 170 -100 170 -212 L170 0', '0': 'E100 -150 80 150 -90 -455'
  };
  var MARQUE = { i: 'point', j: 'point', t: 'barre', f: 'barre' }, F = {}, K = 2 / 3;
  function base(ch) { return ch.normalize('NFD')[0]; }
  function accentDe(ch) { var a = C.CUR_ACC[ch] || C.MAJ_ACC[ch]; return a ? a[1] : C.QUEL_ACCENT[ch] || ''; }
  function marques(ch) { var b = base(ch), a = accentDe(ch), l = []; if (a) l.push(a); if (MARQUE[b] && !(b === 'i' && a)) l.push(MARQUE[b]); return l; }
  function ech(t, k) { return t.map(function (p) { return { x: p.x * k, y: p.y * k }; }); }
  function court(t) { return t.map(function (p) { return { x: p.x, y: p.y < -100 ? -100 + (p.y + 100) * 0.5 : p.y > 0 ? p.y * 0.5 : p.y }; }); }      // l'attaché court : hampes à 200, jambages à 100
  function lit(txt) { return txt.split('|').map(C.traits); }
  function traitDroit(t) { var a = t[0], b = t[t.length - 1]; return Math.hypot(b.x - a.x, b.y - a.y) > 0.97 * C.PAS * (t.length - 1); }
  function couche(t) { var a = t[0], b = t[t.length - 1]; return t.length > 2 && traitDroit(t) && Math.abs(b.y - a.y) < 0.2 * Math.abs(b.x - a.x); }
  function permute(l) { if (l.length < 2) return [l]; var o = []; l.forEach(function (x, i) { permute(l.slice(0, i).concat(l.slice(i + 1))).forEach(function (r) { o.push([x].concat(r)); }); }); return o; }
  function forme(ch) {
    if (F[ch]) return F[ch];
    var b = base(ch), l = [], m = marques(ch), d = C.CUR[b === ch ? ch : b], majuscule = /[A-Z]/.test(b), chiffre = /[0-9]/.test(b);
    if (ch === 'œ' || ch === 'ß') d = C.CUR[ch];
    if (SCRIPT[ch] || SCRIPT[b]) lit(SCRIPT[ch] || SCRIPT[b]).forEach(function (t) { l.push({ s: 'script', t: t }); });
    if (majuscule || chiffre) lit((chiffre ? C.CHIFFRES[b] : C.CAPS[b]) + (CAPS2[b] ? '|' + CAPS2[b] : '')).forEach(function (t) { l.push({ s: 'script', t: t.map(function (x) { return C.regulier(ech(x, K)); }) }); });
    if (d && !d.seul) {
      var c = [C.regulier(C.lire(d.c, { x: d.e[0], y: d.e[1] }))]; if (d.x) c.push(C.regulier(C.lire(d.x[0])));
      var bc = c.map(function (t) { return C.regulier(court(t)); }); // l'attaque : le trait qui monte de la ligne jusqu'à la lettre. Elle est facultative, mais quand elle est là, elle appartient à cette lettre
      var att = C.regulier(C.lien({ x: 0, y: 0 }, { x: 0.99, y: -0.12 }, { x: d.e[0], y: d.e[1] }, { x: d.e[2], y: d.e[3] })), ne = att.length - 1;
      function avec(c0) { return [att.slice(0, ne).concat(c0[0])].concat(c0.slice(1)); }
      if (d.rond) { l.push({ s: 'lie', t: c }); } l.push({ s: 'lie', t: avec(c), e: ne }); if ('bdfghjklpqtyzß'.indexOf(b) >= 0) { var ac = att.map(function (p) { return { x: p.x, y: p.y < -100 ? -100 + (p.y + 100) * 0.5 : p.y }; }); att = ac; l.push({ s: 'lie', t: avec(bc), court: 1, e: ne }); }
    }
    if (majuscule) { var mj = C.traits(C.MAJ[b].t); l.push({ s: 'lie', t: mj }); l.push({ s: 'lie', court: 1, t: mj.map(function (x) { return C.regulier(ech(x, K)); }) }); }
    // une barre couchée se trace dans les deux sens (beaucoup de gauchers la tirent vers la gauche)
    var plus = []; l.forEach(function (v) { v.t.forEach(function (t, i) { if (v.t.length > 1 && couche(t)) { var u = v.t.slice(); u[i] = t.slice().reverse(); plus.push({ s: v.s, t: u, court: v.court, e: v.e }); } }); }); l = l.concat(plus);
    var bons = l.slice();
    // ce qu'on reconnaît pour le dire gentiment : la bonne forme tracée à l'envers, ou dans un autre ordre
    bons.slice(0, 14).forEach(function (v) {
      var longs = v.t.filter(function (t) { return t.length > 8; }); if (!longs.length) return;
      l.push({ s: v.s, mal: 'sens', t: v.t.map(function (t) { return t.length > 8 && !couche(t) ? t.slice().reverse() : t; }) });
      if (v.t.length > 1 && v.t.length < 4) v.t.forEach(function (t, i) { if (t.length > 8 && !couche(t)) { var u = v.t.slice(); u[i] = t.slice().reverse(); l.push({ s: v.s, mal: 'sens', t: u }); } });
      if (v.t.length > 1 && v.t.length < 4 && v.s === 'script') permute(v.t).slice(1).forEach(function (u) { l.push({ s: v.s, mal: 'ordre', t: u }); });
    });
    l.forEach(function (v) { v.m = m; v.mal = v.mal || ''; v.b = C.boite(v.t); if (v.e) v.b = C.boite([v.t[0].slice(v.e)].concat(v.t.slice(1))); });
    return (F[ch] = l);
  }
  function connu(ch) { return ch === ' ' || forme(ch).length > 0; }

  // ---------- le modèle à montrer ----------
  function marqueScript(ch, bo) {        // les marques dessinées d'une lettre script : points, accents, barres
    var b = base(ch), o = [], maj = /[A-Z]/.test(b), cx = b === 'f' ? 32 : b === 't' ? 30 : b === 'j' ? 44 : b === 'i' ? 14 : (bo.x0 + bo.x1) / 2;
    marques(ch).forEach(function (m) {
      if (m === 'point') o.push([{ x: cx, y: -150 }]);
      else if (m === 'barre') o.push(C.regulier(C.lire('M' + (cx - 28) + ' -100 L' + (cx + 30) + ' -100')));
      else if (m === 'cedille') o.push(C.regulier(C.lire('M' + (cx + 2) + ' 2 C' + (cx + 20) + ' 12 ' + (cx + 16) + ' 40 ' + (cx - 10) + ' 32')));
      else C.accent(m, cx, maj ? -222 : -126, 1.15).forEach(function (s) { o.push(C.regulier(C.lire(s))); });
    });
    return o;
  }
  // rend { traits: [{ pts, i, m }], lettres: [{ ch, i, x0, x1 }], l, haut, bas } ; i = rang de la lettre dans le texte
  function pose(txt, style) {
    var out = [], lettres = [], ox = 0, i, r;
    if (style !== 'script') {
      r = C.mot(txt); var tall = style !== 'court';
      out = r.traits.map(function (t) { return { pts: tall || t.g === 'signe' ? t.pts : C.regulier(court(t.pts)), m: t.g === 'ap' }; });
      if (!tall) out = out.map(function (t, k) { if (r.traits[k].g !== 'ap') return t; return { pts: r.traits[k].pts.map(function (p) { return { x: p.x, y: p.y > -190 ? p.y : p.y + 100 }; }), m: true }; });
      if (!tall) r.lettres.forEach(function (l) {      // une capitale se réduit d'un tiers, sans se déformer ; ce qui suit se rapproche
        if (!l.n) return; var g = r.traits.slice(l.ti, l.ti + l.n).map(function (t) { return t.pts; }), b = C.boite(g), dx = (b.x1 - b.x0) / 3;
        g.forEach(function (pts, k) { out[l.ti + k] = { pts: C.regulier(pts.map(function (p) { return { x: b.x1 + (p.x - b.x1) * K, y: p.y * K }; })), m: false }; }); void dx;
      });
      var rang = 0; r.lettres.forEach(function (l) { while (txt[rang] !== l.ch && rang < txt.length) rang++; var xs = r.traits[l.ti].pts.slice(l.a, l.b + 1).map(function (p) { return p.x; }); lettres.push({ ch: l.ch, i: rang, x0: Math.min.apply(0, xs), x1: Math.max.apply(0, xs) }); rang++; });
    } else for (i = 0; i < txt.length; i++) {
      if (txt[i] === ' ') { ox += 70; continue; }
      var v = forme(txt[i])[0]; if (!v) continue; var bo = v.b, dx = ox - bo.x0, mq = marqueScript(txt[i], bo), bm = mq.length ? C.boite(mq) : bo, k = i;
      v.t.forEach(function (t) { out.push({ pts: C.decale(t, dx), i: k }); }); mq.forEach(function (t) { out.push({ pts: C.decale(t, dx), i: k, m: true }); });
      lettres.push({ ch: txt[i], i: i, x0: ox, x1: ox + bo.x1 - bo.x0 }); ox += Math.max(bo.x1, 'tf'.indexOf(txt[i]) >= 0 ? bm.x1 : bo.x1) - bo.x0 + (/[A-Z]/.test(base(txt[i])) ? 20 : 26);
    }
    var b = C.boite(out.map(function (t) { return t.pts; })); if (b.x0) { out.forEach(function (t) { t.pts = C.decale(t.pts, -b.x0); }); lettres.forEach(function (l) { l.x0 -= b.x0; l.x1 -= b.x0; }); }
    return { traits: out, lettres: lettres, l: b.x1 - b.x0, haut: b.y0, bas: b.y1 };
  }
  // chaque signe du texte a-t-il un modèle dans ce style ? (« & » n'en a pas en attaché)
  function sait(txt, style) { return Array.from(txt).every(function (c) { return c === ' ' || pose(c, style).traits.length > 0; }); }
  window.LettresEcrites = { sait: sait, forme: forme, marques: marques, base: base, connu: connu, pose: pose, court: court, SCRIPT: SCRIPT };
})();
