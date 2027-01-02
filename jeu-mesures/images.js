// Drawings of the school-year benches (annees.js) : small pictures in a square of 100, the picture stories, the weather, the two triangle figures.
(function (racine) {
  'use strict';
  var D = racine.Dessins, C = D.C, P = D.picto, K = D.COULEURS, E = D.etabli, W = D.CHOSES, B3 = 'stroke="' + C.bois3 + '" stroke-width="3" stroke-linejoin="round"', T = 'stroke="' + C.encre + '" stroke-linecap="round" stroke-linejoin="round" fill="none"';
  function g(t, d) { return '<g transform="' + t + '">' + d + '</g>'; }
  function txt(x, y, t, s, c) { return '<text x="' + x + '" y="' + y + '" font-size="' + s + '" font-weight="700" text-anchor="middle" fill="' + (c || C.encre) + '">' + t + '</text>'; }
  function roue(x, r) { return '<circle cx="' + x + '" cy="80" r="' + r + '" fill="' + C.encre + '"/><circle cx="' + x + '" cy="80" r="' + r * 0.4 + '" fill="#fff"/>'; }
  P.livre = '<path d="M16 20q0-8 8-8h58v64H24q-8 0-8 8z" fill="' + C.rouge + '" ' + B3 + '/><path d="M16 84q0-8 8-8h58v14H24q-8 0-8-6z" fill="#fff" ' + B3 + '/><path d="M34 30h34M34 42h24" stroke="#fff" stroke-width="5" stroke-linecap="round"/>';
  P.arbre = '<path d="M44 56h12l4 40H40z" fill="' + C.bois2 + '" ' + B3 + '/><path d="M50 4q20 0 22 18q18 4 14 24q-4 18-36 18t-36-18q-4-20 14-24q2-18 22-18z" fill="' + C.vert + '" stroke="#3b8f4d" stroke-width="3"/>';
  P.camion = '<path d="M4 30h58v44H4z" fill="' + C.jaune + '" ' + B3 + '/><path d="M62 42h20l14 16v16H62z" fill="' + C.rouge + '" ' + B3 + '/><path d="M70 48h10l8 10H70z" fill="#d5f1fb"/>' + roue(22, 11) + roue(78, 11);
  P.echelle = '<path d="M32 4v92M68 4v92M32 20h36M32 38h36M32 56h36M32 74h36" stroke="' + C.bois2 + '" stroke-width="7" stroke-linecap="round"/>';
  P.route = '<path d="M4 34q20-22 40-6q16-20 52 4v60H4z" fill="#bfe0a6"/><path d="M38 92L48 30h6l10 62z" fill="#6c7a86"/><path d="M51 36v8M51 54v10M51 74v12" stroke="#fff" stroke-width="3"/><path d="M14 46V30l8-7l8 7v16zM74 44V32l7-6l7 6v12z" fill="' + C.creme + '" ' + B3 + '/>';
  P.train = '<path d="M6 26h64q24 4 24 36v12H6z" fill="' + C.bleu + '" stroke="#2c6f92" stroke-width="3" stroke-linejoin="round"/><path d="M14 36h16v16H14zM38 36h16v16H38zM62 36h10q10 4 12 16H62z" fill="#d5f1fb"/><path d="M6 62h88" stroke="' + C.jaune + '" stroke-width="5"/>' + g('translate(0 2)', roue(24, 8) + roue(50, 8) + roue(76, 8)) + '<path d="M2 92h96" ' + T + ' stroke-width="3"/>';
  P.avion = '<path d="M8 56q6-12 30-12h40q16 0 18 10q-2 8-18 8H24q-12 0-16-6z" fill="#fff" stroke="#6f93a8" stroke-width="3" stroke-linejoin="round"/><path d="M44 50L30 84h12l26-32zM46 46L38 22h9l20 24zM16 46L8 26h10l14 18z" fill="' + C.bleu + '" stroke="#2c6f92" stroke-width="2.500" stroke-linejoin="round"/>';
  P.graine = '<ellipse cx="50" cy="52" rx="15" ry="26" transform="rotate(35 50 52)" fill="#f3dfae" stroke="#c9a65e" stroke-width="3"/><ellipse cx="45" cy="44" rx="4" ry="9" transform="rotate(35 45 44)" fill="#fff" opacity=".7"/>';
  P.piece = '<path d="M8 46h84v12H8z" fill="#e7b73e" stroke="#a87b16" stroke-width="3" stroke-linejoin="round"/><path d="M16 47v10M26 47v10M36 47v10M46 47v10M56 47v10M66 47v10M76 47v10M86 47v10" stroke="#a87b16" stroke-width="2"/><path d="M50 14v24M50 66v24M43 31l7 8l7-8M43 73l7-8l7 8" ' + T + ' stroke-width="4"/>';
  P.plume = W.plume;
  P.chien = '<path d="M28 58h42q10 0 12 10v26H70V76H40v18H28z" fill="#c98a52" ' + B3 + '/><path d="M82 64q12-4 10-20" stroke="#c98a52" stroke-width="7" fill="none" stroke-linecap="round"/><path d="M10 26q16-18 36-6q8 18-2 36q-14 10-26-2q-10-2-12-12z" fill="#d99c63" ' + B3 + '/><path d="M36 18q16 2 14 30q-12-2-14-30z" fill="' + C.bois3 + '"/><circle cx="25" cy="32" r="3.500" fill="' + C.encre + '"/><circle cx="9" cy="39" r="5" fill="' + C.encre + '"/>';
  P.velo = '<g fill="none" stroke-linecap="round" stroke-linejoin="round"><circle cx="22" cy="66" r="18" stroke="' + C.encre + '" stroke-width="4"/><circle cx="78" cy="66" r="18" stroke="' + C.encre + '" stroke-width="4"/><path d="M22 66l16-28h32L48 66zM48 66L36 32M78 66L66 24h12" stroke="' + C.rouge + '" stroke-width="5"/><path d="M28 30h16" stroke="' + C.encre + '" stroke-width="6"/></g>';
  P.elephant = '<path d="M30 30q34-14 58 8q8 12 6 54H78V74H52v18H36V66z" fill="#a9b6c0" stroke="#6b7a85" stroke-width="3" stroke-linejoin="round"/><path d="M40 22Q14 18 12 46q0 26-8 34q14 6 18-20q16 6 24-6z" fill="#a9b6c0" stroke="#6b7a85" stroke-width="3" stroke-linejoin="round"/><path d="M36 26q20 0 18 22q-12 12-20-2q-4-12 2-20z" fill="#c5cfd6" stroke="#6b7a85" stroke-width="2.500"/><circle cx="23" cy="40" r="3" fill="' + C.encre + '"/>';
  W['kg-sac'] = P.sac; W['kg-chien'] = g('translate(0 4)', P.chien); W['kg-pot'] = W.pot;
  W['kg-caisse'] = '<path d="M34 42V28h32v14" fill="none" stroke="' + C.acier2 + '" stroke-width="7" stroke-linejoin="round"/><path d="M6 42h88v54H6z" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="3" stroke-linejoin="round"/><path d="M6 62h88" stroke="#a93a31" stroke-width="3"/><rect x="42" y="55" width="16" height="16" rx="3" fill="' + C.jaune + '" stroke="' + C.encre + '" stroke-width="2.500"/>';
  D.TAILLE_MASSE[2000] = 1.02; D.TAILLE_MASSE[5000] = 1.12; D.TAILLE_MASSE[10000] = 1.2;

  D.PICTO_OK = function (nom) { return !!P[nom]; };

  /* the picture stories: image number i of n */
  var ciel = { matin: '#ffe3c2', midi: '#cdeefb', soir: '#f9b98f', nuit: '#2b3f6b' };
  var S = {
    bougie: function (i) { var h = [62, 44, 26, 9][i], y = 90 - h; return '<ellipse cx="50" cy="91" rx="32" ry="6" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="2.500"/><path d="M38 ' + y + 'h24V90H38z" fill="#fff3d6" stroke="#d9b877" stroke-width="3"/>' + (i ? '<path d="M38 ' + (y + 2) + 'q-' + (4 + 3 * i) + ' 2-' + (5 + 3 * i) + ' ' + Math.min(h - 2, 14) + 'h' + (5 + 3 * i) + 'z" fill="#fff3d6" stroke="#d9b877" stroke-width="2.500"/>' : '') + '<path d="M50 ' + y + 'v-7" ' + T + ' stroke-width="3"/><path d="M50 ' + (y - 24) + 'q11 12 0 19q-11-7 0-19z" fill="' + C.jaune + '" stroke="' + C.rouge + '" stroke-width="2.500"/>'; },
    pomme: function (i) { return i === 0 ? W.pomme : i === 1 ? '<path d="M50 36Q20 22 18 56Q18 90 42 96Q50 92 58 96Q66 94 72 88q-14-4-10-15q-12-4-6-15q-6-8 6-15q4-8 14-4Q66 30 50 36Z" fill="#e2483d"/><path d="M72 88q-14-4-10-15q-12-4-6-15q-6-8 6-15q4-8 14-4q8 10 6 20q-2 18-10 29z" fill="#fff" opacity="0"/><path d="M72 88q-14-4-10-15q-12-4-6-15q-6-8 6-15q4-8 14-4" fill="none" stroke="#f7e6b5" stroke-width="7" stroke-linecap="round"/><path d="M50 38q-2-14 6-22" stroke="' + C.bois3 + '" stroke-width="4" fill="none" stroke-linecap="round"/>'
      : '<path d="M30 30q20 10 40 0q-20 30 0 62q-20-8-40 0q20-32 0-62z" fill="#f7e6b5" stroke="#d9b877" stroke-width="3" stroke-linejoin="round"/><path d="M30 30q20 10 40 0l-5 9q-15 5-30 0zM70 92q-20-8-40 0l5-9q15-5 30 0z" fill="#e2483d"/><path d="M50 34q-2-12 6-20" stroke="' + C.bois3 + '" stroke-width="4" fill="none" stroke-linecap="round"/><ellipse cx="47" cy="60" rx="3" ry="6" fill="' + C.bois3 + '"/>'; },
    fleur: function (i) {
      var t = '<path d="M28 70h44l-7 26H35z" fill="#d9744a" stroke="#a8502c" stroke-width="3" stroke-linejoin="round"/><path d="M30 71h40" stroke="#6b4423" stroke-width="5" stroke-linecap="round"/>', y = [0, 54, 32, 30][i], f = '<path d="M50 62q-16 0-18-12q16-2 18 12zM50 58q16 0 18-12q-16-2-18 12z" fill="' + C.vert + '"/>', a = '', k;
      if (!i) return t + '<ellipse cx="50" cy="52" rx="7" ry="10" fill="#8a5a2b" stroke="#5e3b19" stroke-width="2"/><path d="M50 22v14M44 31l6 7l6-7" ' + T + ' stroke-width="4"/>';
      if (i === 3) { for (k = 0; k < 6; k++) a += '<ellipse cx="50" cy="13" rx="8" ry="11" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="2" transform="rotate(' + k * 60 + ' 50 28)"/>'; a += '<circle cx="50" cy="28" r="8" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="2"/>'; }
      if (i === 2) a = '<path d="M50 12q12 10 0 22q-12-12 0-22z" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="2.500"/>';
      return t + '<path d="M50 69V' + y + '" stroke="' + C.vert + '" stroke-width="5" stroke-linecap="round"/>' + (i === 1 ? '<path d="M50 56q-14-2-15-12q14 0 15 12zM50 56q14-2 15-12q-14 0-15 12z" fill="' + C.vert + '"/>' : f) + a;
    },
    maison: function (i) {
      var sol = '<path d="M4 94h92" stroke="' + C.bois3 + '" stroke-width="5" stroke-linecap="round"/>', h = [14, 46, 46, 46][i], s = '<rect x="18" y="' + (92 - h) + '" width="64" height="' + h + '" fill="' + C.creme + '" ' + B3 + '/>', k;
      for (k = 1; k * 11 < h; k++) s += '<path d="M19 ' + (92 - k * 11) + 'h62" stroke="' + C.bois2 + '" stroke-width="1.500"/>';
      if (i > 1) s += i === 2 ? '<path d="M14 46L50 14l36 32M50 14v32M32 30v16M68 30v16" fill="none" stroke="' + C.bois2 + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>' : '<path d="M8 48L50 10l42 38z" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="3" stroke-linejoin="round"/><rect x="42" y="64" width="16" height="28" fill="' + C.bleu + '" stroke="#2c6f92" stroke-width="2.500"/><rect x="24" y="58" width="12" height="12" fill="#d5f1fb" stroke="#2c6f92" stroke-width="2.500"/>';
      return sol + s;
    },
    jour: function (i) {
      var c = ['matin', 'midi', 'soir', 'nuit'][i], p = [[24, 66], [50, 24], [78, 66], [60, 30]][i], s = '<rect x="4" y="4" width="92" height="92" rx="12" fill="' + ciel[c] + '"/>';
      s += i === 3 ? '<path d="M58 14a22 22 0 1 0 20 32a19 19 0 0 1-20-32z" fill="#ffe27a"/><circle cx="22" cy="24" r="2.500" fill="#fff"/><circle cx="32" cy="48" r="2" fill="#fff"/><circle cx="84" cy="22" r="2.500" fill="#fff"/>' : '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="14" fill="' + (i === 2 ? C.rouge : C.jaune) + '" stroke="' + C.jaune2 + '" stroke-width="2.500"/>' + (i === 1 ? '<path d="M50 3v3M50 42v6M26 24h6M68 24h6M33 8l4 4M67 8l-4 4M33 40l4-4M67 40l-4-4" stroke="' + C.jaune2 + '" stroke-width="3" stroke-linecap="round"/>' : '');
      s += '<path d="M4 72q24-12 46 0t46 0v12q0 12-12 12H16Q4 96 4 84z" fill="' + (i === 3 ? '#2f5a45' : '#8cc27a') + '"/><path d="M40 84V64l12-10l12 10v20z" fill="' + C.creme + '" stroke="' + C.bois3 + '" stroke-width="2.500" stroke-linejoin="round"/><path d="M36 65l16-13l16 13" fill="none" stroke="' + C.rouge + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><rect x="48" y="68" width="8" height="8" fill="' + (i === 3 ? '#ffe27a' : '#d5f1fb') + '"/>';
      return s;
    },
    poussin: function (i) {
      var nid = '<path d="M10 74h80q-4 22-40 22T10 74z" fill="' + C.bois2 + '" ' + B3 + '/><path d="M18 82l64 6M16 90l60-10M26 76l40 18" stroke="' + C.bois3 + '" stroke-width="2"/>';
      if (i === 2) return '<path d="M26 62q0-34 24-34t24 34q0 18-24 18T26 62z" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="3"/><circle cx="42" cy="48" r="3.500" fill="' + C.encre + '"/><circle cx="58" cy="48" r="3.500" fill="' + C.encre + '"/><path d="M45 54h10l-5 7z" fill="#f08a2c"/><path d="M26 60q-10 2-10 12q10 0 14-4M74 60q10 2 10 12q-10 0-14-4" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="3" stroke-linejoin="round"/><path d="M12 84l8-10l8 8l8-8l8 8l8-8l8 8l8-8l8 8l8-8l6 10q-8 14-39 14T12 84z" fill="#fff" stroke="#b9ad98" stroke-width="3" stroke-linejoin="round"/>';
      return '<path d="M50 18q24 14 24 42q0 24-24 24t-24-24q0-28 24-42z" fill="#fffaf0" stroke="#b9ad98" stroke-width="3"/>' + (i ? '<path d="M28 48l9 7l8-9l9 10l8-9l10 8" ' + T + ' stroke-width="3.500"/>' : '') + nid;
    }
  };
  D.SUITES = S;
  D.suite = function (nom, i, sur) { return D.svg(S[nom](i, sur), '0 0 100 100', 'picto'); };

  /* the sky beside the thermometer */
  D.METEO = {
    soleil: '<circle cx="50" cy="50" r="22" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="4"/><path d="M50 8v12M50 80v12M8 50h12M80 50h12M20 20l9 9M71 71l9 9M80 20l-9 9M29 71l-9 9" stroke="' + C.jaune2 + '" stroke-width="6" stroke-linecap="round"/>',
    nuage: '<path d="M26 74q-20 0-20-17q0-15 16-17q4-22 26-22q20 0 26 18q20 0 20 19q0 19-20 19z" fill="#dfe9f0" stroke="#7f95a5" stroke-width="4" stroke-linejoin="round"/>',
    neige: '<path d="M50 8v84M14 29l72 42M86 29L14 71M50 24l-9-9M50 24l9-9M50 76l-9 9M50 76l9 9M28 37l-12 3M28 37l-3-12M72 63l12-3M72 63l3 12M72 37l12 3M72 37l3-12M28 63l-12-3M28 63l-3 12" stroke="#4f9cc7" stroke-width="5" stroke-linecap="round" fill="none"/>'
  };

  /* two figures more: a triangle in its dotted rectangle, a gable */
  var ancienne = D.figure;
  D.figure = function (f) {
    if (f.genre !== 'demi' && f.genre !== 'pignon') return ancienne(f);
    var u = '\u00a0' + f.u, H = f.b + (f.h || 0), k = Math.min(200 / f.a, 130 / H), w = f.a * k, l = f.b * k, x = 46 + (200 - w) / 2, y = 34 + (f.h || 0) * k + (130 - H * k) / 2, h;
    function cote(a, b, t, o) { return '<text x="' + a.toFixed(1) + '" y="' + b.toFixed(1) + '" font-size="17" font-weight="700" text-anchor="' + (o || 'middle') + '" fill="' + C.encre + '">' + t + '</text>'; }
    if (f.genre === 'pignon') {
      h = '<path d="M' + x + ' ' + (y + l) + 'V' + y + 'L' + (x + w / 2) + ' ' + (y - f.h * k) + 'L' + (x + w) + ' ' + y + 'V' + (y + l) + 'z" fill="#f3d3a2" ' + B3 + '/><path d="M' + x + ' ' + y + 'h' + w + 'M' + (x + w / 2) + ' ' + y + 'v' + -f.h * k + 'H' + (x + w + 4) + '" stroke="' + C.bois3 + '" stroke-width="2.500" stroke-dasharray="7 6" fill="none"/>';
      return D.svg(h + cote(x + w / 2, y + l + 20, f.a + u) + cote(x + w + 9, y + l / 2 + 7, f.b + u, 'start') + cote(x + w + 9, y - f.h * k / 2 + 6, f.h + u, 'start'), '0 0 316 190', 'figure');
    }
    h = '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + l + '" fill="#fff" stroke="' + C.acier2 + '" stroke-width="2.500" stroke-dasharray="7 6"/><path d="M' + x + ' ' + (y + l) + 'h' + w + 'L' + (f.cas === 'milieu' ? x + w / 2 : x) + ' ' + y + 'z" fill="#f3d3a2" ' + B3 + '/>';
    return D.svg(h + cote(x + w / 2, y + l + 20, f.a + u) + cote(x + w + 9, y + l / 2 + 7, f.cache === 'b' ? '?' : f.b + u, 'start'), '0 0 316 190', 'figure');
  };

  /* the wall of the workshop */
  function etiq(x, y, t, c) { return '<rect x="' + (x - 19) + '" y="' + (y - 15) + '" width="38" height="30" rx="8" fill="' + c + '" stroke="' + C.encre + '" stroke-width="2.500"/>' + txt(x, y + 7, t, 20); }
  function caisse(x, t, c) { return '<path d="M' + (x - 21) + ' 62h42l-4 32h-34z" fill="' + c + '" stroke="' + C.encre + '" stroke-width="2.500" stroke-linejoin="round"/>' + txt(x, 86, t, 18); }
  E.ruban = D.long('crayon', 10, 30, 70, 15, K[2]) + '<path d="M10 62h70v18H10z" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="2.500"/><path d="M80 50v42" stroke="' + C.encre + '" stroke-width="4" stroke-dasharray="6 5"/>';
  E.trois = g('translate(18 0) scale(.64)', P.balance) + g('translate(2 66) scale(.32)', W.plume) + g('translate(34 66) scale(.32)', W.pomme) + g('translate(66 66) scale(.32)', W.marteau);
  E.journee = g('translate(2 6) scale(.46)', S.jour(0)) + g('translate(52 6) scale(.46)', S.jour(1)) + g('translate(2 52) scale(.46)', S.jour(2)) + g('translate(52 52) scale(.46)', S.jour(3));
  E.tri1 = g('translate(6 0) scale(.42)', P.crayon) + g('translate(54 0) scale(.42)', P.porte) + caisse(27, 'cm', C.jaune) + caisse(73, 'm', '#9fd3ec');
  E.regle1 = D.long('crayon', 14, 26, 60, 16, K[1]) + g('translate(6 42)', D.regle(8, 0, 1, 8, 0, true).replace(/<text x="[\d.]+" y="[\d.]+" font-size="[\d.]+" text-anchor="end".*?<\/text>/, ''));
  E.tracer1 = '<path d="M12 40h62" stroke="' + C.bleu + '" stroke-width="6" stroke-linecap="round"/><circle cx="12" cy="40" r="6" fill="' + C.rouge + '"/><circle cx="74" cy="40" r="6" fill="' + C.rouge + '"/>' + txt(44, 76, '6 cm', 26);
  E.barres = '<path d="M8 40h34v18H8z" fill="' + C.rouge + '" ' + B3 + '/><path d="M42 40h20v18H42z" fill="' + C.jaune + '" ' + B3 + '/><path d="M62 40h30v18H62z" fill="' + C.bleu + '" ' + B3 + '/><path d="M8 24v-8M8 20h84M92 24v-8" ' + T + ' stroke-width="4"/>' + txt(50, 86, '1 m', 26);
  E.kilos = D.masse(36, 92, 5000, 50) + D.masse(78, 92, 1000, 36);
  E.pichet = '<path d="M46 20h40v66q0 8-8 8H54q-8 0-8-8z" fill="#eaf7fd" stroke="#6f93a8" stroke-width="4"/><path d="M48 50h36v34q0 8-8 8H56q-8 0-8-8z" fill="' + C.eau + '"/><path d="M6 58h26l-4 36H10z" fill="' + C.eau + '" stroke="#6f93a8" stroke-width="4" stroke-linejoin="round"/>';
  E.semaine = '<rect x="10" y="16" width="80" height="74" rx="8" fill="#fff" ' + B3 + '/><path d="M10 36V24q0-8 8-8h64q8 0 8 8v12z" fill="' + C.rouge + '"/><path d="M28 8v14M72 8v14" ' + T + ' stroke-width="5"/><path d="M22 50h10M40 50h10M58 50h10M76 50h4M22 64h10M40 64h10M58 64h10M76 64h4M22 78h10M40 78h10" stroke="' + C.acier2 + '" stroke-width="7"/>';
  E.tri2 = g('translate(4 2) scale(.4)', P.pomme) + g('translate(56 2) scale(.4)', P.route) + caisse(27, 'g', '#cdeebb') + caisse(73, 'km', '#9fd3ec');
  E.thermo = '<path d="M50 12v54" stroke="#fff" stroke-width="20" stroke-linecap="round"/><path d="M50 12v54" stroke="' + C.encre + '" stroke-width="22" stroke-linecap="round" opacity=".001"/><path d="M40 60V14a10 10 0 0 1 20 0v46a18 18 0 1 1-20 0z" fill="#fff" stroke="' + C.encre + '" stroke-width="3.500"/><circle cx="50" cy="76" r="12" fill="' + C.rouge + '"/><path d="M50 72V36" stroke="' + C.rouge + '" stroke-width="8" stroke-linecap="round"/><path d="M66 20h12M66 32h8M66 44h12M66 56h8" ' + T + ' stroke-width="3.500"/>';
  E.mm = '<rect x="6" y="38" width="88" height="40" rx="5" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="2.500"/><path d="M14 38v20M21 38v10M28 38v10M35 38v10M42 38v10M49 38v15M56 38v10M63 38v10M70 38v10M77 38v10M84 38v20" ' + T + ' stroke-width="2.500"/><path d="M14 24h49" stroke="' + C.rouge + '" stroke-width="8" stroke-linecap="round"/>';
  E.tour = '<path d="M28 50V14h44v36z" fill="#f3d3a2"/><path d="M28 50V14h44" fill="none" stroke="' + C.rouge + '" stroke-width="6"/><path d="M72 14v36" stroke="' + C.bleu + '" stroke-width="6"/><path d="M28 50h44" stroke="' + C.vert + '" stroke-width="6"/><path d="M6 80h36" stroke="' + C.rouge + '" stroke-width="8"/><path d="M42 80h24" stroke="' + C.bleu + '" stroke-width="8"/><path d="M66 80h28" stroke="' + C.vert + '" stroke-width="8"/>';
  E.bonds = '<path d="M6 72h88M10 62v20M38 66v12M66 66v12M92 62v20" ' + T + ' stroke-width="4"/><path d="M10 58q14-34 28 0M38 58q14-34 28 0M66 58q13-30 26 0" fill="none" stroke="' + C.rouge + '" stroke-width="5" stroke-linecap="round"/>';
  E.tri3 = g('translate(4 2) scale(.4)', P.fourmi) + g('translate(56 2) scale(.4)', P.elephant) + caisse(27, 'mm', C.jaune) + caisse(73, 't', '#f3b7a8');
  E.carreler = '<g stroke="' + C.encre + '" stroke-width="2.500"><path d="M10 34h26v26H10zM36 34h26v26H36zM10 60h26v26H10zM62 60h26v26H62z" fill="#9fd3ec"/><path d="M36 60h26v26H36z" fill="#fff" stroke-dasharray="5 4"/><path d="M58 8h26v26H58z" fill="#9fd3ec" transform="rotate(12 71 21)"/></g>';
  E.cadre = '<path d="M12 18h44v62H12z" fill="#cfe6f6" stroke="' + C.bleu + '" stroke-width="3.500" stroke-dasharray="7 5"/><path d="M12 18h72v38H12z" fill="#f3d3a2" opacity=".85" ' + B3 + '/><circle cx="84" cy="56" r="9" fill="' + C.rouge + '" stroke="#fff" stroke-width="3"/>';
  E.ouvrir = '<path d="M84 78A68 68 0 0 0 50 19L16 78z" fill="' + C.jaune + '" opacity=".6"/><path d="M90 78H16L54 12" fill="none" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><path d="M66 22q16 12 20 34M66 22l1 12M66 22l12 1" fill="none" stroke="' + C.rouge + '" stroke-width="5" stroke-linecap="round"/>';
  E.triangle = '<path d="M12 22h76v58H12z" fill="#fff" stroke="' + C.acier2 + '" stroke-width="3" stroke-dasharray="7 5"/><path d="M12 80h76L12 22z" fill="#f3d3a2" ' + B3 + '/>';
  E.imperial = etiq(28, 30, 'in', C.jaune) + etiq(72, 30, 'cm', '#9fd3ec') + etiq(28, 72, 'mi', C.jaune) + etiq(72, 72, 'km', '#9fd3ec') + txt(50, 36, '≈', 16) + txt(50, 78, '≈', 16);
})(typeof window !== 'undefined' ? window : globalThis);
