// La fête foraine du hasard : tous les dessins, en SVG (aucune image à télécharger, aucun emoji).
// Chaque fonction rend le dedans d'un <svg> ; sauf mention contraire, la case fait 100 sur 100.
(function (racine) {
  'use strict';
  var HEX = { rouge: '#e8505b', bleu: '#3f8fdc', jaune: '#f7bd2f', vert: '#41b072', violet: '#9566d8', gris: '#cfd4e0' };
  var FONCE = { rouge: '#b5303b', bleu: '#2466ae', jaune: '#cf9512', vert: '#278551', violet: '#6c42ad', gris: '#9aa1b5' };
  var CLAIR = { rouge: '#f7a3a9', bleu: '#a5cdf5', jaune: '#fde59a', vert: '#a4e0bf', violet: '#cdb5f0', gris: '#e8ebf2' };
  var C = { encre: '#2b3358', nuit: '#2b3358', creme: '#fffaf0', trait: '#d8c9b4', rose: '#f6a5b8', bois: '#c98f4e', gris: '#b9bfd0' };
  var PARF = { fraise: ['#f58fae', '#d96a8c'], vanille: ['#fbeaa8', '#e3c96d'], chocolat: ['#96644a', '#6f452f'], pistache: ['#b2d98f', '#86b662'], citron: ['#fbe04e', '#dcbb1f'] };
  var COULEURS = [HEX.rouge, HEX.jaune, HEX.bleu, HEX.vert, '#fff', HEX.violet];
  var TAU = Math.PI * 2;
  function n(v) { return String(Math.round(v * 10) / 10); }
  function svg(dedans, vb, cls) { return '<svg viewBox="' + (vb || '0 0 100 100') + '"' + (cls ? ' class="' + cls + '"' : '') + ' aria-hidden="true">' + dedans + '</svg>'; }
  function mini(x, y, w, h, dedans, vb) { return '<svg x="' + n(x) + '" y="' + n(y) + '" width="' + n(w) + '" height="' + n(h) + '" viewBox="' + (vb || '0 0 100 100') + '">' + dedans + '</svg>'; }

  /* ───────── Pompon, le lapin forain ───────── */
  function chapeau(sorte) {
    if (sorte === 'pointu') return '<path d="M50 -4 L68 33 H32 Z" fill="' + HEX.violet + '" stroke="' + FONCE.violet + '" stroke-width="2" stroke-linejoin="round"/><circle cx="50" cy="-3" r="5" fill="' + HEX.jaune + '"/><circle cx="46" cy="20" r="2.600" fill="' + HEX.jaune + '"/><circle cx="56" cy="27" r="2.200" fill="#fff"/>';
    if (sorte === 'melon') return '<path d="M32 31 C32 6 68 6 68 31 Z" fill="' + HEX.vert + '" stroke="' + FONCE.vert + '" stroke-width="2"/><rect x="25" y="29" width="50" height="6" rx="3" fill="' + FONCE.vert + '"/><rect x="33" y="24" width="34" height="5" fill="' + HEX.jaune + '"/>';
    return '<rect x="35" y="4" width="30" height="28" rx="3" fill="' + C.nuit + '"/><rect x="35" y="21" width="30" height="7" fill="' + HEX.rouge + '"/><path d="M50 20.500l1.400 2.800 3.100.400-2.300 2.100.600 3-2.800-1.500-2.800 1.500.600-3-2.300-2.100 3.100-.400z" fill="' + HEX.jaune + '"/><rect x="25" y="30" width="50" height="6" rx="3" fill="' + C.nuit + '"/>';
  }
  function noeud(c, x, y, k) {
    c = c || 'rouge';
    return '<g transform="translate(' + x + ' ' + y + ') scale(' + (k || 1) + ')"><path d="M0 0 L-15 -8 V8 Z M0 0 L15 -8 V8 Z" fill="' + HEX[c] + '" stroke="' + FONCE[c] + '" stroke-width="1.800" stroke-linejoin="round"/><circle r="4.200" fill="' + FONCE[c] + '"/></g>';
  }
  function pompon(humeur, chap, nd) {
    var yeux, bouche;
    if (humeur === 'joie') { yeux = '<path d="M34.500 59 q5 -7 10 0 M55.500 59 q5 -7 10 0" fill="none" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/>'; bouche = '<path d="M41 71 q9 12 18 0 Z" fill="#c2414f" stroke="' + C.encre + '" stroke-width="2" stroke-linejoin="round"/><rect x="46.500" y="71" width="7" height="5" rx="1" fill="#fff" stroke="' + C.encre + '" stroke-width="1"/>'; }
    else if (humeur === 'triste') { yeux = '<circle cx="40" cy="60" r="3.600" fill="' + C.encre + '"/><circle cx="60" cy="60" r="3.600" fill="' + C.encre + '"/><path d="M33 53 l9 -3 M67 53 l-9 -3" stroke="' + C.encre + '" stroke-width="2.400" stroke-linecap="round"/>'; bouche = '<path d="M43 77 q7 -6 14 0" fill="none" stroke="' + C.encre + '" stroke-width="2.400" stroke-linecap="round"/>'; }
    else { yeux = '<circle cx="40" cy="59" r="4.200" fill="' + C.encre + '"/><circle cx="60" cy="59" r="4.200" fill="' + C.encre + '"/><circle cx="41.400" cy="57.500" r="1.400" fill="#fff"/><circle cx="61.400" cy="57.500" r="1.400" fill="#fff"/>'; bouche = '<path d="M43 72 q7 7 14 0" fill="none" stroke="' + C.encre + '" stroke-width="2.400" stroke-linecap="round"/><rect x="46.800" y="73.500" width="6.400" height="5" rx="1" fill="#fff" stroke="' + C.encre + '" stroke-width="1"/>'; }
    return '<g transform="rotate(-16 30 40)"><ellipse cx="27" cy="24" rx="8.500" ry="23" fill="#fff" stroke="' + C.trait + '" stroke-width="2"/><ellipse cx="27" cy="25" rx="4" ry="16" fill="' + C.rose + '"/></g>' +
      '<g transform="rotate(16 70 40)"><ellipse cx="73" cy="24" rx="8.500" ry="23" fill="#fff" stroke="' + C.trait + '" stroke-width="2"/><ellipse cx="73" cy="25" rx="4" ry="16" fill="' + C.rose + '"/></g>' +
      '<ellipse cx="50" cy="62" rx="31" ry="27" fill="#fff" stroke="' + C.trait + '" stroke-width="2"/>' +
      '<circle cx="30" cy="70" r="6" fill="' + C.rose + '" opacity=".55"/><circle cx="70" cy="70" r="6" fill="' + C.rose + '" opacity=".55"/>' +
      yeux + '<path d="M46.500 65.500 h7 l-3.500 4.200 z" fill="#e9728d" stroke="#e9728d" stroke-width="1.600" stroke-linejoin="round"/>' + bouche +
      chapeau(chap || 'hautdeforme') + noeud(nd || 'rouge', 50, 92, 1);
  }
  // en pied, dans une case de 120 sur 130
  function pomponGrand(humeur) {
    var bras = humeur === 'joie' ? '<path d="M38 92 Q20 78 16 62 M82 92 Q100 78 104 62" fill="none" stroke="#fff" stroke-width="11" stroke-linecap="round"/><path d="M38 92 Q20 78 16 62 M82 92 Q100 78 104 62" fill="none" stroke="' + C.trait + '" stroke-width="1" opacity="0"/><circle cx="16" cy="60" r="7" fill="#fff" stroke="' + C.trait + '" stroke-width="1.600"/><circle cx="104" cy="60" r="7" fill="#fff" stroke="' + C.trait + '" stroke-width="1.600"/>' :
      '<circle cx="34" cy="108" r="7" fill="#fff" stroke="' + C.trait + '" stroke-width="1.600"/><circle cx="86" cy="108" r="7" fill="#fff" stroke="' + C.trait + '" stroke-width="1.600"/>';
    return '<ellipse cx="60" cy="126" rx="34" ry="4" fill="rgba(43,51,88,.14)"/><ellipse cx="46" cy="123" rx="11" ry="6" fill="#fff" stroke="' + C.trait + '" stroke-width="1.600"/><ellipse cx="74" cy="123" rx="11" ry="6" fill="#fff" stroke="' + C.trait + '" stroke-width="1.600"/>' +
      bras + '<path d="M36 122 Q30 84 60 82 Q90 84 84 122 Z" fill="' + HEX.rouge + '" stroke="' + FONCE.rouge + '" stroke-width="2"/><path d="M52 84 L60 122 L68 84 Z" fill="#fff"/><circle cx="60" cy="100" r="2.600" fill="' + HEX.jaune + '"/><circle cx="60" cy="111" r="2.600" fill="' + HEX.jaune + '"/>' +
      '<svg x="14" y="0" width="92" height="92" viewBox="0 -6 100 106">' + pompon(humeur) + '</svg>';
  }

  /* ───────── les lots, les canards, les gourmandises, les manèges ───────── */
  function etoilePts(cx, cy, R, r) { var p = []; for (var i = 0; i < 10; i++) { var a = -Math.PI / 2 + i * Math.PI / 5, q = i % 2 ? r : R; p.push(n(cx + Math.cos(a) * q) + ',' + n(cy + Math.sin(a) * q)); } return p.join(' '); }
  function lot(f, c) {
    var h = HEX[c], d = FONCE[c], l = CLAIR[c];
    if (f === 'balle') return '<circle cx="50" cy="50" r="41" fill="' + h + '" stroke="' + d + '" stroke-width="4"/><path d="M12 42 Q50 62 88 42" fill="none" stroke="#fff" stroke-width="7" opacity=".85"/><ellipse cx="36" cy="28" rx="10" ry="6" fill="#fff" opacity=".55" transform="rotate(-28 36 28)"/>';
    if (f === 'cube') return '<rect x="11" y="11" width="78" height="78" rx="12" fill="' + h + '" stroke="' + d + '" stroke-width="4"/><rect x="24" y="24" width="52" height="52" rx="6" fill="' + l + '" opacity=".7"/><rect x="18" y="16" width="30" height="7" rx="3.500" fill="#fff" opacity=".5"/>';
    if (f === 'etoile') return '<polygon points="' + etoilePts(50, 53, 46, 21) + '" fill="' + h + '" stroke="' + d + '" stroke-width="4" stroke-linejoin="round"/><polygon points="' + etoilePts(50, 53, 22, 10) + '" fill="' + l + '" opacity=".75"/>';
    return '<path d="M50 88 C10 60 6 34 22 20 C34 10 46 16 50 28 C54 16 66 10 78 20 C94 34 90 60 50 88 Z" fill="' + h + '" stroke="' + d + '" stroke-width="4" stroke-linejoin="round"/><ellipse cx="31" cy="33" rx="9" ry="6" fill="#fff" opacity=".5" transform="rotate(-35 31 33)"/>';
  }
  function canard(c) {
    var h = HEX[c], d = FONCE[c];
    return '<path d="M14 62 C14 44 34 44 46 50 C50 50 54 48 56 44 L60 44 C76 44 90 52 88 68 C86 84 66 88 46 88 C26 88 14 80 14 62 Z" fill="' + h + '" stroke="' + d + '" stroke-width="3.500" stroke-linejoin="round"/>' +
      '<circle cx="62" cy="34" r="19" fill="' + h + '" stroke="' + d + '" stroke-width="3.500"/><path d="M78 30 L96 36 L79 42 Z" fill="#f08a2c" stroke="#c96a12" stroke-width="2.500" stroke-linejoin="round"/>' +
      '<circle cx="67" cy="29" r="3.800" fill="' + C.encre + '"/><circle cx="68.200" cy="27.800" r="1.200" fill="#fff"/><path d="M30 62 Q44 56 56 66 Q44 78 30 70 Z" fill="' + d + '" opacity=".55"/>' +
      '<path d="M56 16 a6 6 0 1 1 8 -1" fill="none" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/>';
  }
  var OBJ = {
    ballon: '<path d="M50 70 Q46 82 52 96" fill="none" stroke="' + C.encre + '" stroke-width="2.400" stroke-linecap="round"/><ellipse cx="50" cy="38" rx="27" ry="33" fill="' + HEX.rouge + '" stroke="' + FONCE.rouge + '" stroke-width="3.500"/><path d="M45 70 h10 l-5 -6 z" fill="' + FONCE.rouge + '"/><ellipse cx="39" cy="24" rx="6" ry="10" fill="#fff" opacity=".5" transform="rotate(24 39 24)"/>',
    pomme: '<rect x="47" y="2" width="6" height="40" rx="3" fill="' + C.bois + '"/><circle cx="50" cy="60" r="32" fill="#d92f3f" stroke="#9c1c2a" stroke-width="3.500"/><path d="M26 52 Q34 36 50 34" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round" opacity=".6"/>',
    sucette: '<rect x="47" y="52" width="6" height="46" rx="3" fill="#fff" stroke="' + C.trait + '" stroke-width="2"/><circle cx="50" cy="36" r="31" fill="' + HEX.jaune + '" stroke="' + FONCE.jaune + '" stroke-width="3.500"/><path d="M50 36 m0 -6 a6 6 0 1 1 -6 6 a12 12 0 1 1 12 12 a18 18 0 1 1 -18 -18 a24 24 0 0 1 24 -6" fill="none" stroke="' + HEX.rouge + '" stroke-width="5" stroke-linecap="round"/>',
    peluche: '<circle cx="24" cy="24" r="14" fill="#b9814f" stroke="#8a5a2f" stroke-width="3"/><circle cx="76" cy="24" r="14" fill="#b9814f" stroke="#8a5a2f" stroke-width="3"/><circle cx="50" cy="54" r="38" fill="#c8915c" stroke="#8a5a2f" stroke-width="3.500"/><ellipse cx="50" cy="66" rx="17" ry="13" fill="#f3dcb8"/><circle cx="36" cy="46" r="4.500" fill="' + C.encre + '"/><circle cx="64" cy="46" r="4.500" fill="' + C.encre + '"/><ellipse cx="50" cy="60" rx="5.500" ry="4" fill="' + C.encre + '"/><path d="M43 69 q7 6 14 0" fill="none" stroke="' + C.encre + '" stroke-width="2.400" stroke-linecap="round"/>',
    barbe: '<path d="M46 60 L54 60 L52 98 L48 98 Z" fill="#fff" stroke="' + C.trait + '" stroke-width="2"/><path d="M22 48 a14 14 0 0 1 8 -24 a18 18 0 0 1 34 -6 a16 16 0 0 1 16 24 a13 13 0 0 1 -12 20 a20 20 0 0 1 -32 2 a13 13 0 0 1 -14 -16 z" fill="#f9a9c6" stroke="#de7ea2" stroke-width="3.500" stroke-linejoin="round"/><path d="M36 34 q8 -8 18 -4 M44 50 q10 4 18 -4" fill="none" stroke="#fff" stroke-width="3.500" stroke-linecap="round" opacity=".7"/>',
    glace: '<path d="M30 50 L50 97 L70 50 Z" fill="#e7b266" stroke="#b9823a" stroke-width="3.500" stroke-linejoin="round"/><path d="M38 60 l22 14 M46 76 l12 -22" stroke="#b9823a" stroke-width="2" opacity=".7"/><circle cx="50" cy="34" r="26" fill="' + PARF.fraise[0] + '" stroke="' + PARF.fraise[1] + '" stroke-width="3.500"/><path d="M26 44 q8 10 16 2 q8 10 16 0 q8 8 16 -2" fill="' + PARF.fraise[0] + '" stroke="' + PARF.fraise[1] + '" stroke-width="3.500" stroke-linejoin="round"/><ellipse cx="40" cy="22" rx="7" ry="4.500" fill="#fff" opacity=".55" transform="rotate(-28 40 22)"/>',
    crepe: '<path d="M10 30 Q50 6 90 30 L52 94 Q50 97 48 94 Z" fill="#f3cf86" stroke="#c9953f" stroke-width="3.500" stroke-linejoin="round"/><path d="M24 34 Q50 20 76 34" fill="none" stroke="#c9953f" stroke-width="2.600" opacity=".7"/><circle cx="42" cy="50" r="5" fill="#8a5a3c"/><circle cx="58" cy="44" r="4" fill="#8a5a3c"/><circle cx="52" cy="64" r="4.500" fill="#8a5a3c"/>',
    carrousel: '<path d="M8 40 L50 8 L92 40 Z" fill="' + HEX.rouge + '" stroke="' + FONCE.rouge + '" stroke-width="3.500" stroke-linejoin="round"/><path d="M36 40 L50 8 L64 40 Z" fill="#fff"/><circle cx="50" cy="7" r="5" fill="' + HEX.jaune + '"/><rect x="10" y="84" width="80" height="9" rx="4" fill="' + HEX.bleu + '" stroke="' + FONCE.bleu + '" stroke-width="2.500"/><path d="M20 40 V84 M50 40 V84 M80 40 V84" stroke="' + HEX.jaune + '" stroke-width="4"/><path d="M28 68 q2 -12 12 -10 l4 -8 l5 5 q4 0 5 5 l-4 1 q8 2 8 12 l-5 0 l-2 -6 l-14 0 l-2 6 l-5 0 z" fill="#fff" stroke="' + C.encre + '" stroke-width="2.200" stroke-linejoin="round"/>',
    granderoue: '<path d="M50 46 L26 96 M50 46 L74 96" stroke="' + C.encre + '" stroke-width="4.500" stroke-linecap="round"/><circle cx="50" cy="46" r="36" fill="none" stroke="' + HEX.bleu + '" stroke-width="4.500"/><path d="M50 10 V82 M14 46 H86 M24.500 20.500 L75.500 71.500 M75.500 20.500 L24.500 71.500" stroke="' + HEX.bleu + '" stroke-width="2.400"/><circle cx="50" cy="46" r="6" fill="' + HEX.jaune + '" stroke="' + FONCE.jaune + '" stroke-width="2"/>' +
      [[50, 10, 'rouge'], [86, 46, 'jaune'], [50, 82, 'vert'], [14, 46, 'rouge'], [75.500, 20.500, 'vert'], [75.500, 71.500, 'rouge'], [24.500, 71.500, 'jaune'], [24.500, 20.500, 'jaune']].map(function (k) { return '<rect x="' + (k[0] - 7) + '" y="' + (k[1] - 5) + '" width="14" height="11" rx="4" fill="' + HEX[k[2]] + '" stroke="' + FONCE[k[2]] + '" stroke-width="1.600"/>'; }).join(''),
    autos: '<path d="M70 44 V14" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/><circle cx="70" cy="12" r="4" fill="' + HEX.jaune + '"/><path d="M12 62 Q12 44 32 44 H62 Q88 44 90 64 V74 H12 Z" fill="' + HEX.bleu + '" stroke="' + FONCE.bleu + '" stroke-width="3.500" stroke-linejoin="round"/><rect x="5" y="70" width="90" height="14" rx="7" fill="' + C.encre + '"/><path d="M34 44 Q36 30 52 30 Q62 30 62 44 Z" fill="#dff1ff" stroke="' + FONCE.bleu + '" stroke-width="3"/><circle cx="24" cy="60" r="5" fill="' + HEX.jaune + '"/><path d="M40 60 H74" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".7"/>',
    train: '<rect x="14" y="40" width="44" height="34" rx="6" fill="' + HEX.vert + '" stroke="' + FONCE.vert + '" stroke-width="3.500"/><rect x="54" y="22" width="34" height="52" rx="6" fill="' + HEX.rouge + '" stroke="' + FONCE.rouge + '" stroke-width="3.500"/><rect x="62" y="30" width="18" height="16" rx="3" fill="#dff1ff"/><rect x="22" y="22" width="12" height="20" rx="2" fill="' + C.encre + '"/><path d="M18 16 q10 -12 20 0" fill="none" stroke="' + C.gris + '" stroke-width="5" stroke-linecap="round"/><circle cx="30" cy="80" r="11" fill="' + C.encre + '"/><circle cx="30" cy="80" r="4" fill="' + HEX.jaune + '"/><circle cx="72" cy="80" r="11" fill="' + C.encre + '"/><circle cx="72" cy="80" r="4" fill="' + HEX.jaune + '"/>'
  };
  OBJ.canard = canard('jaune');
  function ticket() { return '<path d="M4 20 H96 V40 a10 10 0 0 0 0 20 V80 H4 V60 a10 10 0 0 0 0 -20 Z" fill="' + HEX.jaune + '" stroke="' + FONCE.jaune + '" stroke-width="4" stroke-linejoin="round"/><path d="M30 24 V76" stroke="' + FONCE.jaune + '" stroke-width="3" stroke-dasharray="5 5"/><polygon points="' + etoilePts(62, 51, 17, 8) + '" fill="#fff"/>'; }

  /* ───────── les enfants ───────── */
  var TETES = {
    lila: ['#f6cfa8', '#7a4a2a', 'couettes'], tom: ['#f1c08f', '#d9632a', 'casquette'], nour: ['#c98d5c', '#2a2330', 'boucles'], sacha: ['#f8d9b8', '#e7b93f', 'meche'],
    a: ['#f6cfa8', '#2a2330', 'meche'], b: ['#a8704a', '#2a2330', 'couettes'], c: ['#f8d9b8', '#b5502a', 'boucles'], d: ['#e0a878', '#7a4a2a', 'casquette'], e: ['#8a5a3c', '#2a2330', 'meche'], f: ['#f6cfa8', '#e7b93f', 'couettes']
  };
  function visage(k) {
    var t = TETES[k] || TETES[['a', 'b', 'c', 'd', 'e', 'f', 'lila', 'tom', 'nour', 'sacha'][k % 10]], peau = t[0], ch = t[1], dessus = '', derriere = '';
    if (t[2] === 'couettes') { derriere = '<circle cx="14" cy="52" r="13" fill="' + ch + '"/><circle cx="86" cy="52" r="13" fill="' + ch + '"/>'; dessus = '<path d="M18 50 Q16 14 50 14 Q84 14 82 50 Q70 30 50 30 Q30 30 18 50 Z" fill="' + ch + '"/><circle cx="20" cy="44" r="4" fill="' + HEX.rouge + '"/><circle cx="80" cy="44" r="4" fill="' + HEX.rouge + '"/>'; }
    else if (t[2] === 'casquette') { dessus = '<path d="M18 44 Q18 12 50 12 Q82 12 82 44 Z" fill="' + HEX.bleu + '" stroke="' + FONCE.bleu + '" stroke-width="2.500"/><path d="M60 40 Q88 36 98 46 Q84 50 60 46 Z" fill="' + FONCE.bleu + '"/><path d="M20 52 q-2 8 2 12 M80 52 q2 8 -2 12" stroke="' + ch + '" stroke-width="5" stroke-linecap="round"/>'; }
    else if (t[2] === 'boucles') { derriere = [[20, 40], [28, 24], [44, 15], [60, 16], [74, 26], [82, 42], [16, 58], [84, 58]].map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="13" fill="' + ch + '"/>'; }).join(''); dessus = '<path d="M24 42 Q34 26 50 28 Q66 26 76 42 Q62 34 50 36 Q38 34 24 42 Z" fill="' + ch + '"/>'; }
    else dessus = '<path d="M17 50 Q14 12 50 12 Q86 12 83 50 Q78 30 58 30 Q40 40 17 50 Z" fill="' + ch + '"/>';
    return derriere + '<circle cx="50" cy="56" r="34" fill="' + peau + '" stroke="rgba(43,51,88,.25)" stroke-width="2"/>' + dessus +
      '<circle cx="38" cy="58" r="4" fill="' + C.encre + '"/><circle cx="62" cy="58" r="4" fill="' + C.encre + '"/><circle cx="30" cy="68" r="5" fill="#f08a8a" opacity=".5"/><circle cx="70" cy="68" r="5" fill="#f08a8a" opacity=".5"/><path d="M40 72 q10 9 20 0" fill="none" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/>';
  }
  // le dessin du pictogramme : un bonhomme tout rond ; « demi » n'en montre que la moitié gauche
  function bonhomme(demi) {
    var b = '<circle cx="50" cy="50" r="42" fill="' + HEX.jaune + '" stroke="' + FONCE.jaune + '" stroke-width="5"/><circle cx="36" cy="42" r="5.500" fill="' + C.encre + '"/><circle cx="64" cy="42" r="5.500" fill="' + C.encre + '"/><path d="M30 60 q20 20 40 0" fill="none" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round"/>';
    return demi ? '<clipPath id="demi"><rect x="0" y="0" width="50" height="100"/></clipPath><g clip-path="url(#demi)">' + b + '</g><path d="M50 8 V92" stroke="' + FONCE.jaune + '" stroke-width="5" stroke-linecap="round"/>' : b;
  }
  // des bâtons de comptage, par paquets de cinq (quatre debout, un en travers) : un svg complet, large comme il faut
  function batons(k) {
    var s = '', x = 6, i;
    for (i = 0; i < k; i++) {
      if (i % 5 === 4) { s += '<path d="M' + (x - 34) + ' 24 L' + (x - 2) + ' 8" />'; x += 8; }
      else { s += '<path d="M' + x + ' 5 V27" />'; x += 8; }
    }
    var w = Math.max(x + 2, 12);
    return '<svg class="batons" viewBox="0 0 ' + w + ' 32" style="aspect-ratio:' + w + '/32" role="img" aria-label="' + k + '"><g fill="none" stroke="' + C.encre + '" stroke-width="3.400" stroke-linecap="round">' + s + '</g></svg>';
  }

  /* ───────── le sac, la roue, les dés ───────── */
  // un sac de 200 sur 220 ; opts.tire : la boule qui vient de sortir
  function placesSac(k) {
    var rangs = k <= 4 ? [k] : k <= 6 ? [3, k - 3] : k <= 8 ? [4, k - 4] : [4, 4, k - 8], p = [], y = 182, r = k <= 6 ? 21 : 18;
    rangs.forEach(function (q, l) { for (var i = 0; i < q; i++) p.push({ x: 100 + (i - (q - 1) / 2) * (r * 2 + 3) + (l % 2 ? 0 : 0), y: y - l * (r * 2 - 1), r: r }); });
    return p;
  }
  function boule(c, x, y, r, cls) { return '<g' + (cls ? ' class="' + cls + '"' : '') + '><circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + HEX[c] + '" stroke="' + FONCE[c] + '" stroke-width="2.600"/><ellipse cx="' + n(x - r * 0.32) + '" cy="' + n(y - r * 0.36) + '" rx="' + n(r * 0.26) + '" ry="' + n(r * 0.17) + '" fill="#fff" opacity=".6"/></g>'; }
  function sac(boules, opts) {
    opts = opts || {};
    var p = placesSac(Math.max(boules.length, opts.places || 0)), s = '';
    s += '<path d="M66 40 C28 70 14 120 22 178 C26 206 44 214 100 214 C156 214 174 206 178 178 C186 120 172 70 134 40 Z" fill="#fff7e6" stroke="' + C.bois + '" stroke-width="5" stroke-linejoin="round"/>';
    p.forEach(function (q, i) { if (i >= boules.length) s += '<circle cx="' + n(q.x) + '" cy="' + n(q.y) + '" r="' + n(q.r - 2) + '" fill="none" stroke="' + C.gris + '" stroke-width="2.400" stroke-dasharray="5 5"/>'; else s += boule(boules[i], q.x, q.y, q.r, 'b' + i); });
    s += '<path d="M66 40 C28 70 14 120 22 178 C26 206 44 214 100 214 C156 214 174 206 178 178 C186 120 172 70 134 40 Z" fill="rgba(233,190,120,.16)" stroke="none"/>';
    s += '<path d="M58 14 Q70 30 66 40 H134 Q130 30 142 14 Q120 22 100 14 Q80 22 58 14 Z" fill="#f1d7a6" stroke="' + C.bois + '" stroke-width="5" stroke-linejoin="round"/><path d="M60 40 H140" stroke="' + HEX.rouge + '" stroke-width="7" stroke-linecap="round"/><path d="M134 41 q14 6 10 22 M138 41 q20 2 22 14" fill="none" stroke="' + HEX.rouge + '" stroke-width="4" stroke-linecap="round"/>';
    if (opts.lettre) s += '<circle cx="34" cy="60" r="19" fill="' + C.nuit + '"/><text x="34" y="68" font-size="24" font-weight="800" text-anchor="middle" fill="#fff">' + opts.lettre + '</text>';
    return s;
  }
  // une roue de 200 sur 200 ; la part i va de i à i+1 (en n-ièmes de tour) à partir du haut, dans le sens des aiguilles
  function secteur(cx, cy, r, a0, a1) {
    var x0 = cx + Math.sin(a0) * r, y0 = cy - Math.cos(a0) * r, x1 = cx + Math.sin(a1) * r, y1 = cy - Math.cos(a1) * r;
    return 'M' + cx + ' ' + cy + ' L' + n(x0) + ' ' + n(y0) + ' A' + r + ' ' + r + ' 0 ' + (a1 - a0 > Math.PI ? 1 : 0) + ' 1 ' + n(x1) + ' ' + n(y1) + ' Z';
  }
  function roue(parts, opts) {
    opts = opts || {};
    var k = parts.length, s = '', i, cx = 100, cy = 106, r = 84;
    s += '<path d="M100 106 L64 198 H136 Z" fill="' + C.nuit + '" opacity=".9"/><circle cx="' + cx + '" cy="' + cy + '" r="' + (r + 8) + '" fill="' + C.nuit + '"/>';
    s += '<g class="rot" style="transform-origin:' + cx + 'px ' + cy + 'px">';
    for (i = 0; i < k; i++) {
      var p = k === 1 ? '' : secteur(cx, cy, r, i * TAU / k, (i + 1) * TAU / k), att = opts.touche ? ' class="part" data-a="part" data-i="' + i + '" tabindex="0" role="button" aria-label="Part ' + (i + 1) + ' : ' + parts[i] + '"' : '';
      s += k === 1 ? '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="' + HEX[parts[i]] + '"/>' : '<path d="' + p + '" fill="' + HEX[parts[i]] + '" stroke="#fff" stroke-width="2.600" stroke-linejoin="round"' + att + '/>';
    }
    for (i = 0; i < 12; i++) s += '<circle cx="' + n(cx + Math.sin(i * TAU / 12 + 0.26) * (r + 4)) + '" cy="' + n(cy - Math.cos(i * TAU / 12 + 0.26) * (r + 4)) + '" r="2.600" fill="' + (i % 2 ? HEX.jaune : '#fff') + '" pointer-events="none"/>';
    s += '<circle cx="' + cx + '" cy="' + cy + '" r="13" fill="#fff" stroke="' + C.nuit + '" stroke-width="4" pointer-events="none"/><polygon points="' + etoilePts(cx, cy, 8, 3.600) + '" fill="' + HEX.jaune + '" pointer-events="none"/></g>';
    s += '<path d="M88 4 H112 L100 30 Z" fill="' + HEX.jaune + '" stroke="' + C.nuit + '" stroke-width="4" stroke-linejoin="round" pointer-events="none"/>';
    if (opts.lettre) s += '<circle cx="24" cy="26" r="19" fill="' + C.nuit + '"/><text x="24" y="34" font-size="24" font-weight="800" text-anchor="middle" fill="#fff">' + opts.lettre + '</text>';
    return s;
  }
  var POINTS = { 1: [[50, 50]], 2: [[30, 30], [70, 70]], 3: [[28, 28], [50, 50], [72, 72]], 4: [[30, 30], [70, 30], [30, 70], [70, 70]], 5: [[28, 28], [72, 28], [50, 50], [28, 72], [72, 72]], 6: [[30, 26], [70, 26], [30, 50], [70, 50], [30, 74], [70, 74]] };
  function de(v, c) {
    var fond = c ? HEX[c] : '#fff', bord = c ? FONCE[c] : C.encre, pt = c ? '#fff' : C.encre;
    return '<rect x="8" y="8" width="84" height="84" rx="18" fill="' + fond + '" stroke="' + bord + '" stroke-width="5"/>' + (POINTS[v] || []).map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="8.500" fill="' + pt + '"/>'; }).join('');
  }

  /* ───────── la guirlande ───────── */
  function pendu(cle) {
    var p = cle.split('-'), h = HEX[p[1]], d = FONCE[p[1]];
    if (p[0] === 'fanion') return '<path d="M12 12 H88 L50 92 Z" fill="' + h + '" stroke="' + d + '" stroke-width="4" stroke-linejoin="round"/><path d="M26 22 H74" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".55"/>';
    return '<path d="M50 4 V16" stroke="' + C.encre + '" stroke-width="3"/><rect x="36" y="12" width="28" height="9" rx="3" fill="' + C.encre + '"/><ellipse cx="50" cy="54" rx="34" ry="35" fill="' + h + '" stroke="' + d + '" stroke-width="4"/><path d="M50 20 V89 M34 24 Q24 54 34 85 M66 24 Q76 54 66 85" fill="none" stroke="' + d + '" stroke-width="2.600" opacity=".7"/><rect x="38" y="86" width="24" height="8" rx="3" fill="' + C.encre + '"/>';
  }
  var TROU = '<circle cx="50" cy="52" r="36" fill="#fff" stroke="' + C.gris + '" stroke-width="5" stroke-dasharray="9 8"/><path d="M40 42 q0 -12 10 -12 q11 0 11 10 q0 7 -8 10 q-3 2 -3 7" fill="none" stroke="' + C.gris + '" stroke-width="6" stroke-linecap="round"/><circle cx="50" cy="70" r="3.600" fill="' + C.gris + '"/>';

  /* ───────── les glaces et les tenues ───────── */
  function bouleGlace(p, cx, cy, r) { var q = PARF[p]; return '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="' + q[0] + '" stroke="' + q[1] + '" stroke-width="3"/><ellipse cx="' + (cx - r * 0.35) + '" cy="' + (cy - r * 0.4) + '" rx="' + r * 0.26 + '" ry="' + r * 0.16 + '" fill="#fff" opacity=".55"/>'; }
  var CORNET = '<path d="M30 52 L50 98 L70 52 Z" fill="#e7b266" stroke="#b9823a" stroke-width="3" stroke-linejoin="round"/><path d="M38 62 l20 14 M46 78 l12 -22" stroke="#b9823a" stroke-width="2" opacity=".7"/>';
  var POT = '<path d="M24 52 H76 L68 96 H32 Z" fill="' + HEX.bleu + '" stroke="' + FONCE.bleu + '" stroke-width="3" stroke-linejoin="round"/><path d="M27 64 H73" stroke="#fff" stroke-width="5" opacity=".6"/>';
  function item(k) {
    if (k === 'cornet') return CORNET.replace(/52/g, '30').replace('L50 98', 'L50 92');
    if (k === 'pot') return '<g transform="translate(0 -22)">' + POT + '</g>';
    if (PARF[k]) return bouleGlace(k, 50, 50, 34);
    if (k.indexOf('noeud-') === 0) return noeud(k.slice(6), 50, 50, 2.800);
    return '<g transform="translate(-28 22) scale(1.550)">' + chapeau(k) + '</g>';
  }
  function combo(theme, a, b) {
    if (theme === 'tenue') return '<svg viewBox="0 -8 100 110" x="0" y="0" width="100" height="100">' + pompon('', a, b.slice(6)) + '</svg>';
    if (theme === 'boules') return CORNET + bouleGlace(a, 50, 40, 21) + bouleGlace(b, 50, 15, 18);
    return (a === 'pot' ? POT : CORNET) + bouleGlace(b, 50, 34, 24);
  }
  // l'arbre des choix : la racine, une branche par premier choix, une feuille par combinaison. Rend { svg, w, h }.
  // fait : la liste des feuilles trouvées (« i-j »), ou 'tout'
  function arbre(theme, A, B, fait) {
    var nb = A.length * B.length, pas = 46, w = Math.max(nb * pas + 16, 200), h = 168, s = '', i, j, t = 30, fe = 40;
    var xf = function (q) { return (w - nb * pas) / 2 + (q + 0.5) * pas; };
    s += '<g fill="none" stroke="' + C.bois + '" stroke-width="3" stroke-linecap="round">';
    for (i = 0; i < A.length; i++) {
      var xa = (xf(i * B.length) + xf(i * B.length + B.length - 1)) / 2;
      s += '<path d="M' + n(w / 2) + ' 12 L' + n(xa) + ' 52"/>';
      for (j = 0; j < B.length; j++) s += '<path d="M' + n(xa) + ' 76 L' + n(xf(i * B.length + j)) + ' 118"/>';
    }
    s += '</g><circle cx="' + n(w / 2) + '" cy="10" r="7" fill="' + C.nuit + '"/>';
    for (i = 0; i < A.length; i++) {
      var x = (xf(i * B.length) + xf(i * B.length + B.length - 1)) / 2;
      s += '<circle cx="' + n(x) + '" cy="64" r="' + (t / 2 + 4) + '" fill="#fff" stroke="' + C.bois + '" stroke-width="2.400"/>' + mini(x - t / 2, 64 - t / 2, t, t, item(A[i]));
      for (j = 0; j < B.length; j++) {
        var xx = xf(i * B.length + j), ok = fait === 'tout' || (fait && fait.indexOf(i + '-' + j) >= 0);
        if (fait === 'points') s += '<circle cx="' + n(xx) + '" cy="136" r="17" fill="#fff" stroke="' + C.bois + '" stroke-width="2.400"/>' + mini(xx - 12, 124, 24, 24, item(B[j]));
        else if (ok) s += '<rect x="' + n(xx - fe / 2 - 1) + '" y="' + (118) + '" width="' + (fe + 2) + '" height="' + (fe + 6) + '" rx="9" fill="#fff" stroke="' + HEX.vert + '" stroke-width="2.600"/>' + mini(xx - fe / 2, 121, fe, fe, combo(theme, A[i], B[j]));
        else s += '<rect x="' + n(xx - fe / 2 - 1) + '" y="118" width="' + (fe + 2) + '" height="' + (fe + 6) + '" rx="9" fill="#fff" stroke="' + C.gris + '" stroke-width="2.400" stroke-dasharray="5 5"/><text x="' + n(xx) + '" y="149" font-size="22" font-weight="800" text-anchor="middle" fill="' + C.gris + '">?</text>';
      }
    }
    return { svg: s, w: w, h: h };
  }

  /* ───────── un diagramme en barres, pour le lire (300 sur 210) ───────── */
  var PALETTE = ['rouge', 'bleu', 'jaune', 'vert'];
  function barres(cats, nb, max) {
    var s = '', i, x0 = 30, y0 = 168, hh = 150, w = 262, pas = hh / max, lc = w / cats.length;
    for (i = 0; i <= max; i++) s += '<path d="M' + x0 + ' ' + n(y0 - i * pas) + ' H' + (x0 + w) + '" stroke="' + (i ? '#e3e6f0' : C.encre) + '" stroke-width="' + (i ? 1.400 : 3) + '"/><text x="' + (x0 - 6) + '" y="' + n(y0 - i * pas + 4) + '" font-size="11" font-weight="700" text-anchor="end" fill="' + C.encre + '">' + i + '</text>';
    cats.forEach(function (c, k) {
      var cx = x0 + (k + 0.5) * lc, bw = Math.min(lc * 0.56, 44), col = PALETTE[k % 4];
      s += '<rect x="' + n(cx - bw / 2) + '" y="' + n(y0 - nb[k] * pas) + '" width="' + n(bw) + '" height="' + n(nb[k] * pas) + '" rx="3" fill="' + HEX[col] + '" stroke="' + FONCE[col] + '" stroke-width="2"/>' + mini(cx - 16, y0 + 6, 32, 32, OBJ[c]);
    });
    return s + '<path d="M' + x0 + ' ' + (y0 - hh - 6) + ' V' + y0 + '" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/>';
  }

  /* ───────── petits signes ───────── */
  var SIGNE = {
    oui: '<circle cx="50" cy="50" r="44" fill="' + HEX.vert + '"/><path d="M27 52 l16 16 L74 34" fill="none" stroke="#fff" stroke-width="11" stroke-linecap="round" stroke-linejoin="round"/>',
    non: '<circle cx="50" cy="50" r="44" fill="' + HEX.rouge + '"/><path d="M32 32 L68 68 M68 32 L32 68" fill="none" stroke="#fff" stroke-width="11" stroke-linecap="round"/>',
    peut: '<circle cx="50" cy="50" r="44" fill="#f39a2e"/><path d="M36 38 q0 -16 14 -16 q15 0 15 14 q0 9 -10 14 q-5 3 -5 9" fill="none" stroke="#fff" stroke-width="10" stroke-linecap="round"/><circle cx="50" cy="77" r="6" fill="#fff"/>',
    egal: '<circle cx="50" cy="50" r="44" fill="' + HEX.bleu + '"/><path d="M28 40 H72 M28 60 H72" stroke="#fff" stroke-width="11" stroke-linecap="round"/>',
    canne: '<path d="M30 92 L62 20 q4 -10 14 -6" fill="none" stroke="' + C.bois + '" stroke-width="7" stroke-linecap="round"/><path d="M76 14 v26 a8 8 0 0 0 16 0" fill="none" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/>',
    fleche: '<path d="M18 50 H78 M56 26 L80 50 L56 74" fill="none" stroke="currentColor" stroke-width="12" stroke-linecap="round" stroke-linejoin="round"/>',
    coche: '<path d="M18 54 l20 20 L82 28" fill="none" stroke="currentColor" stroke-width="13" stroke-linecap="round" stroke-linejoin="round"/>',
    plus: '<path d="M50 20 V80 M20 50 H80" stroke="currentColor" stroke-width="14" stroke-linecap="round"/>',
    moins: '<path d="M20 50 H80" stroke="currentColor" stroke-width="14" stroke-linecap="round"/>'
  };

  // une pièce : P d'un côté, F de l'autre, et deux métaux pour ne pas les confondre
  function piece(v) {
    var pile = v === 'pile';
    return '<circle cx="50" cy="50" r="45" fill="' + (pile ? HEX.jaune : '#dfe5f1') + '" stroke="' + (pile ? FONCE.jaune : FONCE.gris) + '" stroke-width="6"/><circle cx="50" cy="50" r="35" fill="none" stroke="' + (pile ? FONCE.jaune : FONCE.gris) + '" stroke-width="2.500" stroke-dasharray="3 5"/><text x="50" y="68" font-size="52" font-weight="800" text-anchor="middle" fill="' + C.encre + '">' + (pile ? 'P' : 'F') + '</text>';
  }
  // un diagramme circulaire : parts = [[couleur, combien]], sur den parts égales ; traits : on voit chaque petite part
  function disque(parts, den, traits) {
    var a = 0, s = '';
    parts.forEach(function (p) { var b = a + p[1] / den * TAU; s += '<path d="' + secteur(100, 100, 92, a, b) + '" fill="' + HEX[p[0]] + '" stroke="#fff" stroke-width="4" stroke-linejoin="round"/>'; a = b; });
    if (traits) for (var i = 0; i < den; i++) s += '<path d="M100 100 L' + n(100 + Math.sin(i / den * TAU) * 92) + ' ' + n(100 - Math.cos(i / den * TAU) * 92) + '" stroke="#fff" stroke-width="2.500"/>';
    return s + '<circle cx="100" cy="100" r="94" fill="none" stroke="' + C.encre + '" stroke-width="4"/>';
  }
  function chiffres(h, b, x, y, t) { return '<g font-weight="800" text-anchor="middle" fill="' + C.encre + '" font-size="' + t + '"><text x="' + x + '" y="' + y + '">' + h + '</text><text x="' + x + '" y="' + n(y + t * 1.1) + '">' + b + '</text></g><path d="M' + n(x - t * 0.45) + ' ' + n(y + t * 0.16) + ' H' + n(x + t * 0.45) + '" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/>'; }
  function jeton(x, y) { return '<circle cx="' + x + '" cy="' + y + '" r="11" fill="' + HEX.jaune + '" stroke="' + FONCE.jaune + '" stroke-width="3"/>'; }

  /* ───────── les vignettes des activités, les portes de l'accueil ───────── */
  var VB_SAC = '0 0 200 220', VB_ROUE = '0 0 200 200';
  var icone = {
    tri: mini(6, 8, 42, 42, lot('balle', 'rouge')) + mini(52, 8, 42, 42, lot('etoile', 'jaune')) + mini(29, 52, 42, 42, lot('cube', 'bleu')),
    plus: mini(2, 30, 30, 30, OBJ.ballon) + mini(40, 4, 30, 30, OBJ.ballon) + mini(66, 20, 30, 30, OBJ.ballon) + mini(40, 46, 30, 30, OBJ.ballon) + mini(66, 62, 30, 30, OBJ.ballon) + '<path d="M36 10 V90" stroke="' + C.gris + '" stroke-width="3" stroke-dasharray="5 6" stroke-linecap="round"/>',
    peche: '<ellipse cx="50" cy="74" rx="46" ry="18" fill="#9fd8f0"/><path d="M14 72 q8 -6 16 0 M66 80 q8 -6 16 0" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round"/>' + mini(18, 14, 64, 64, canard('jaune')),
    tours: [[0, 3, 'rouge', 'balle'], [1, 5, 'jaune', 'etoile'], [2, 2, 'bleu', 'cube']].map(function (t) { var s = ''; for (var i = 0; i < t[1]; i++) s += mini(12 + t[0] * 27, 76 - i * 17, 22, 22, lot(t[3], t[2])); return s; }).join('') + '<path d="M6 96 H94" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/>',
    sac: mini(8, 4, 84, 92, sac(['rouge', 'bleu', 'rouge', 'jaune', 'rouge']), VB_SAC),
    roue: mini(4, 4, 92, 92, roue(['rouge', 'rouge', 'bleu', 'jaune', 'rouge', 'bleu']), VB_ROUE),
    guirlande: '<path d="M2 16 Q50 34 98 16" fill="none" stroke="' + C.encre + '" stroke-width="3"/>' + mini(4, 18, 30, 30, pendu('fanion-rouge')) + mini(35, 24, 30, 30, pendu('fanion-bleu')) + mini(66, 18, 30, 30, pendu('fanion-rouge')) + mini(30, 58, 40, 40, TROU),
    parade: mini(10, 14, 80, 80, pompon('joie')) + '<polygon points="' + etoilePts(12, 16, 10, 4.500) + '" fill="' + HEX.jaune + '"/><polygon points="' + etoilePts(90, 22, 8, 3.600) + '" fill="' + HEX.rouge + '"/><polygon points="' + etoilePts(88, 84, 7, 3.200) + '" fill="' + HEX.bleu + '"/>',
    sondage: '<rect x="8" y="10" width="84" height="80" rx="10" fill="#fff" stroke="' + C.encre + '" stroke-width="4"/><g fill="none" stroke="' + C.encre + '" stroke-width="4.500" stroke-linecap="round"><path d="M22 26 V46 M32 26 V46 M42 26 V46 M52 26 V46 M16 44 L58 28"/><path d="M22 58 V78 M32 58 V78 M42 58 V78"/></g>' + mini(64, 22, 24, 24, OBJ.barbe) + mini(64, 56, 24, 24, OBJ.glace),
    barres: '<path d="M12 10 V88 H92" fill="none" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><rect x="22" y="48" width="16" height="38" rx="3" fill="' + HEX.rouge + '"/><rect x="45" y="22" width="16" height="64" rx="3" fill="' + HEX.bleu + '"/><rect x="68" y="62" width="16" height="24" rx="3" fill="' + HEX.jaune + '"/>',
    picto: [[0, 3], [1, 4], [2, 2]].map(function (t) { var s = ''; for (var i = 0; i < t[1]; i++) s += mini(8 + i * 22, 10 + t[0] * 28, 20, 20, bonhomme()); return s; }).join(''),
    double: '<rect x="8" y="12" width="84" height="76" rx="8" fill="#fff" stroke="' + C.encre + '" stroke-width="4"/><path d="M36 12 V88 M64 12 V88 M8 37 H92 M8 62 H92" stroke="' + C.encre + '" stroke-width="3"/><rect x="38" y="39" width="24" height="21" fill="' + HEX.jaune + '"/><rect x="10" y="39" width="24" height="21" fill="' + CLAIR.bleu + '"/><rect x="38" y="14" width="24" height="21" fill="' + CLAIR.bleu + '"/>',
    mots: mini(2, 10, 66, 72, sac(['vert', 'vert', 'vert', 'rouge', 'vert', 'vert']), VB_SAC) + mini(58, 50, 40, 40, SIGNE.peut),
    comparer: mini(0, 18, 52, 52, roue(['rouge', 'bleu', 'rouge', 'rouge']), VB_ROUE) + mini(48, 34, 52, 52, roue(['rouge', 'bleu', 'bleu', 'bleu', 'rouge', 'bleu', 'bleu', 'bleu']), VB_ROUE),
    des: '<g transform="rotate(-10 30 50)">' + mini(6, 22, 48, 48, de(5, 'rouge')) + '</g><g transform="rotate(12 70 56)">' + mini(46, 34, 48, 48, de(2, 'bleu')) + '</g>',
    arbre: '<g fill="none" stroke="' + C.bois + '" stroke-width="4" stroke-linecap="round"><path d="M50 12 L26 42 M50 12 L74 42 M26 48 L12 78 M26 48 L38 78 M74 48 L62 78 M74 48 L88 78"/></g><circle cx="50" cy="12" r="7" fill="' + C.nuit + '"/><circle cx="26" cy="45" r="9" fill="' + PARF.fraise[0] + '"/><circle cx="74" cy="45" r="9" fill="' + PARF.pistache[0] + '"/>' + [12, 38, 62, 88].map(function (x, i) { return '<circle cx="' + x + '" cy="82" r="9" fill="' + [HEX.jaune, PARF.chocolat[0], HEX.jaune, PARF.chocolat[0]][i] + '"/>'; }).join(''),
    equitable: '<path d="M50 16 V84 M30 88 H70" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round"/><path d="M14 30 H86" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round"/><path d="M14 30 L4 58 H24 Z M86 30 L76 58 H96 Z" fill="none" stroke="' + C.encre + '" stroke-width="3" stroke-linejoin="round"/><path d="M2 58 a12 10 0 0 0 24 0 Z" fill="' + HEX.rouge + '"/><path d="M74 58 a12 10 0 0 0 24 0 Z" fill="' + HEX.bleu + '"/><circle cx="50" cy="14" r="6" fill="' + HEX.jaune + '"/>',
    moyenne: [0, 1, 2].map(function (k) { var s = ''; for (var i = 0; i < 3; i++) s += mini(8 + k * 30, 62 - i * 22, 26, 26, ticket()); return s; }).join('') + '<path d="M4 94 H96" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/>',
    proba: mini(0, 8, 62, 80, sac(['rouge', 'bleu', 'bleu', 'rouge', 'bleu']), VB_SAC) + chiffres(2, 5, 80, 46, 30),
    contraire: '<path d="' + secteur(50, 50, 42, 0, TAU / 4) + '" fill="' + HEX.rouge + '"/><path d="' + secteur(50, 50, 42, TAU / 4, TAU) + '" fill="' + CLAIR.bleu + '" stroke="' + FONCE.bleu + '" stroke-width="3" stroke-dasharray="6 5"/><path d="M36 58 l10 10 20 -24" fill="none" stroke="' + C.encre + '" stroke-width="6" stroke-linecap="round" stroke-linejoin="round" opacity="0"/><text x="38" y="72" font-size="34" font-weight="800" text-anchor="middle" fill="' + C.encre + '">?</text>',
    chances: chiffres(2, 3, 22, 44, 34) + chiffres(3, 5, 78, 44, 34) + mini(38, 38, 24, 24, SIGNE.egal || SIGNE.peut),
    disque: mini(4, 4, 92, 92, disque([['rouge', 1], ['bleu', 2], ['jaune', 1]], 4), VB_ROUE),
    scores: [[2, 7, -6], [36, 9, 4], [66, 5, -3]].map(function (q) { return '<g transform="rotate(' + q[2] + ' ' + (q[0] + 16) + ' 40)"><rect x="' + q[0] + '" y="18" width="32" height="44" rx="6" fill="#fff" stroke="' + C.encre + '" stroke-width="4"/><text x="' + (q[0] + 16) + '" y="50" font-size="28" font-weight="800" text-anchor="middle" fill="' + FONCE.rouge + '">' + q[1] + '</text></g>'; }).join('') + '<path d="M8 82 H92" stroke="' + HEX.vert + '" stroke-width="7" stroke-linecap="round"/>',
    frequence: mini(4, 8, 40, 40, piece('pile')) + mini(28, 26, 34, 34, piece('face')) + '<path d="M8 90 L20 66 L32 92 L44 72 L56 84 L70 78 L94 80" fill="none" stroke="' + HEX.violet + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>',
    deux: '<path d="M6 34 H94 M6 64 H94 M36 6 V94 M66 6 V94" stroke="' + C.gris + '" stroke-width="3"/>' + mini(40, 8, 22, 22, piece('pile')) + mini(70, 8, 22, 22, piece('face')) + mini(10, 38, 22, 22, piece('pile')) + mini(10, 68, 22, 22, piece('face')) + '<rect x="38" y="36" width="26" height="26" rx="5" fill="' + HEX.jaune + '"/>',
    memoire: mini(0, 40, 24, 24, piece('pile')) + mini(23, 40, 24, 24, piece('pile')) + mini(46, 40, 24, 24, piece('pile')) + '<circle cx="85" cy="52" r="12" fill="#fff" stroke="' + C.encre + '" stroke-width="3" stroke-dasharray="5 4"/><text x="85" y="59" font-size="20" font-weight="800" text-anchor="middle" fill="' + C.encre + '">?</text>',
    forain: mini(2, 6, 66, 66, roue(['rouge', 'bleu', 'bleu', 'bleu', 'bleu', 'bleu', 'bleu', 'bleu']), VB_ROUE) + jeton(62, 82) + jeton(82, 82) + jeton(72, 68) + jeton(18, 86),
    finale: [[30, 34, 'rouge'], [70, 28, 'jaune'], [54, 66, 'violet']].map(function (q) { var s = ''; for (var i = 0; i < 10; i++) { var a = i / 10 * TAU; s += '<path d="M' + n(q[0] + Math.sin(a) * 7) + ' ' + n(q[1] - Math.cos(a) * 7) + ' L' + n(q[0] + Math.sin(a) * 21) + ' ' + n(q[1] - Math.cos(a) * 21) + '" stroke="' + HEX[q[2]] + '" stroke-width="5" stroke-linecap="round"/>'; } return s; }).join('')
  };
  var porte = {
    4: mini(0, 26, 62, 62, canard('jaune')) + mini(50, 4, 46, 46, lot('balle', 'rouge')) + mini(58, 54, 40, 40, lot('etoile', 'bleu')),
    7: '<g transform="rotate(-8 28 40)">' + mini(2, 6, 54, 54, de(5, 'rouge')) + '</g>' + mini(42, 34, 58, 62, icone.barres)
  };

  var D = {
    C: C, HEX: HEX, FONCE: FONCE, CLAIR: CLAIR, COULEURS: COULEURS, PALETTE: PALETTE, n: n, svg: svg, mini: mini,
    pompon: pompon, pomponGrand: pomponGrand, lot: lot, canard: canard, OBJ: OBJ, ticket: ticket, visage: visage, bonhomme: bonhomme, batons: batons,
    sac: sac, placesSac: placesSac, boule: boule, roue: roue, de: de, pendu: pendu, TROU: TROU, item: item, combo: combo, arbre: arbre, barres: barres,
    piece: piece, disque: disque, SIGNE: SIGNE, icone: icone, porte: porte, VB_SAC: VB_SAC, VB_ROUE: VB_ROUE
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Dessins = D;
})(typeof window !== 'undefined' ? window : this);
