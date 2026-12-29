/* « Le marché » de la petite boutique : deux stands côte à côte, les acheteurs avec leur limite écrite sur eux, les cartes à échanger, les petites images. Suite de boutique-dessins.js.
 * Le cadre fait 380 de large, de y = 62 à y = bas(niveau) ; le décor est celui de la rue. */
(function () {
  'use strict';
  var I = window.DessinsBoutique, R = I.brut, E = '#2b2140', T = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', T2 = ' stroke="' + E + '" stroke-width="2.2" stroke-linejoin="round" stroke-linecap="round"', g = R.g, txt = R.txt;
  var COULEURS = ['#ffc928', '#7fb8ea'], CENTRES = [96, 284];
  // la place de chacun : pas entre deux personnes, hauteur, rangs ; tout tient dans le cadre
  var GENS = { 6: { h: 84, parRang: 6, pas: 61, file: 318, rangs: [406] }, 10: { h: 65, parRang: 5, pas: 72, file: 302, rangs: [372, 442] }, 12: { h: 62, parRang: 6, pas: 61, file: 300, rangs: [367, 434] } };
  // un écran haut : les mêmes, plus grands, sur plus de rangs
  var HAUT = { 6: { h: 116, parRang: 3, pas: 118, file: 352, rangs: [462, 566] }, 10: { h: 80, parRang: 4, pas: 92, file: 320, rangs: [406, 492, 578] }, 12: { h: 80, parRang: 4, pas: 92, file: 320, rangs: [406, 492, 578] } }, LARGE = GENS;
  function choisir(haut) { GENS = haut ? HAUT : LARGE; }
  function bas(n) { return GENS[n].rangs[GENS[n].rangs.length - 1] + 8; }
  function chezSoi(n, i) { var G = GENS[n]; return [190 + (i % G.parRang - (G.parRang - 1) / 2) * G.pas, G.rangs[Math.floor(i / G.parRang)]]; }
  function enFile(n, s, k, verres) { var G = GENS[n], pas = Math.min(n === 6 ? G.h * 0.72 : 62, 184 / verres); return [CENTRES[s] + (k - (verres - 1) / 2) * pas, G.file]; }
  function etal(s, e) {
    var h = '', i, c = COULEURS[s], n = e.verres, nom = s ? 'LE VOISIN' : 'TOI';
    h += '<ellipse cx="0" cy="2" rx="88" ry="7" fill="#a97a3f" opacity=".45"/><path d="M-72 0V-134M72 0V-134" stroke="' + E + '" stroke-width="10"/><path d="M-72 0V-134M72 0V-134" stroke="#c98b4a" stroke-width="5"/>';
    h += '<g class="vendeur">' + I.pose(e.vendeur, -36, -136, 72, 105) + '</g>';
    h += '<path d="M-82-58H82V0H-82Z" fill="#fff6de"' + T + '/>'; for (i = 0; i < 6; i++) h += '<path d="M' + (-80 + i * 28) + '-57h14v56h-14z" fill="' + c + '" opacity=".8"/>';
    h += '<rect x="-88" y="-66" width="176" height="12" rx="5" fill="#d99a4e"' + T + '/>';
    for (i = 0; i < n; i++) h += '<g' + (i < e.reste ? '' : ' opacity=".28"') + '>' + g([-62, 62, -40, 40, 0][i], -66, 1.12, R.verre(i < e.reste)) + '</g>';
    h += '<rect x="-46" y="-48" width="92" height="42" rx="8" fill="#2f5d50" stroke="#c98b52" stroke-width="4"/><rect x="-49" y="-51" width="98" height="48" rx="10" fill="none" stroke="' + E + '" stroke-width="2.200"/>' + txt(0, -17, e.prix.length > 5 ? 25 : 31, e.prix || '?', '#fff8ea');
    for (i = 0; i < 6; i++) h += '<path d="M' + (-84 + i * 28) + '-146h28v18a14 11 0 0 1-28 0z" fill="' + (i % 2 ? '#fff8ea' : c) + '"' + T2 + '/>';
    h += '<rect x="-56" y="-168" width="112" height="25" rx="8" fill="' + (s ? '#2f5f94' : '#2f5d50') + '"' + T + '/>' + txt(0, -149, 17, nom, '#fff8ea');
    return '<g class="etal" transform="translate(' + CENTRES[s] + ' 240)">' + h + '</g>';
  }
  // un acheteur ; o : { lim (texte), ou }. Son étiquette dit jusqu'où il va.
  function acheteur(n, i, lim) {
    var c = chezSoi(n, i);
    var h = GENS[n].h, w = h * 0.7, l = lim.length > 4 ? 44 : 38;
    return '<g class="ach" data-i="' + i + '" style="transform:translate(' + c[0].toFixed(1) + 'px,' + c[1] + 'px)"><g class="corps"><ellipse cx="0" cy="0" rx="' + w * 0.42 + '" ry="4" fill="#8a6330" opacity=".4"/>' + I.pose(I.client(i), -w / 2, -h, w, h) + '<g class="main2">' + g(w * 0.36, -h * 0.30, 1, R.verre(true)) + '</g></g><g class="limite"><rect x="' + -l / 2 + '" y="-19" width="' + l + '" height="22" rx="8" fill="#fff"' + T2 + '/>' + txt(0, -2.500, lim.length > 4 ? 15 : 17, lim) + '</g><g class="non2 cher"><circle cx="' + w * 0.36 + '" cy="' + -h * 0.72 + '" r="10" fill="#e8543c"' + T2 + '/><path d="M' + (w * 0.36 - 4) + ' ' + (-h * 0.72 - 4) + 'l8 8m0-8l-8 8" stroke="#fff" stroke-width="3" stroke-linecap="round"/></g><g class="non2 vide">' + '<circle cx="' + w * 0.36 + '" cy="' + -h * 0.7 + '" r="12" fill="#fff"' + T2 + '/>' + g(w * 0.36, -h * 0.7 + 7, 0.75, R.verre(false)) + '</g></g>';
  }
  function etals(e) { return etal(0, e[0]) + etal(1, e[1]); }
  function scene(e, limites) { var n = limites.length; return '<svg id="bqScene" viewBox="0 62 380 ' + (bas(n) - 62) + '" aria-hidden="true" focusable="false">' + I.decor() + '<g id="mqEtals">' + etals(e) + '</g><g id="mqGens">' + limites.map(function (l, i) { return acheteur(n, i, l); }).join('') + '</g></svg>'; }

  /* ---------- les cartes à échanger ---------- */
  var RAYONS = [0, 45, 90, 135, 180, 225, 270, 315].map(function (a) { return '<path d="M50 14V24" transform="rotate(' + a + ' 50 50)" stroke="#e39a16" stroke-width="7" stroke-linecap="round"/>'; }).join('');
  var CARTES = {
    soleil: ['le soleil', '#fff1b8', '<circle cx="50" cy="50" r="20" fill="#ffc928"' + T + '/>' + RAYONS], lune: ['la lune', '#cfd9f7', '<path d="M60 18A34 34 0 1 0 82 64A28 28 0 0 1 60 18Z" fill="#fff6c9"' + T + '/>'],
    etoile: ['l’étoile', '#e3d3f7', '<path d="M50 14L60 38L86 40L66 57L73 82L50 68L27 82L34 57L14 40L40 38Z" fill="#ffd447"' + T + '/>'], poisson: ['le poisson', '#c9ecf7', '<path d="M66 50L88 32V68Z" fill="#f08a4a"' + T + '/><ellipse cx="44" cy="50" rx="30" ry="19" fill="#f7a35c"' + T + '/><circle cx="30" cy="45" r="4" fill="' + E + '"/>'],
    fleur: ['la fleur', '#d3f0d3', '<path d="M50 52V90" stroke="#3f8f4a" stroke-width="6" stroke-linecap="round"/>' + [0, 72, 144, 216, 288].map(function (a) { return '<circle cx="50" cy="24" r="12" fill="#f28ab0"' + T2 + ' transform="rotate(' + a + ' 50 42)"/>'; }).join('') + '<circle cx="50" cy="42" r="9" fill="#ffd447"' + T2 + '/>'] };
  function carte(c) { return '<svg class="carte3" viewBox="0 0 100 124" aria-hidden="true" focusable="false"><rect x="3" y="3" width="94" height="118" rx="14" fill="' + CARTES[c][1] + '"' + T + '/><g transform="translate(0 12)">' + CARTES[c][2] + '</g></svg>'; }

  /* ---------- les petites images ---------- */
  function petit(c, x, y, a) { return '<g transform="translate(' + x + ' ' + y + ') rotate(' + a + ') scale(.42)"><rect x="3" y="3" width="94" height="118" rx="14" fill="' + CARTES[c][1] + '"' + T + '/><g transform="translate(0 12)">' + CARTES[c][2] + '</g></g>'; }
  function toit(x, c, s) { return g(x, 0, s || 1, '<path d="M-16 88V46M16 88V46" stroke="#c98b4a" stroke-width="5" stroke-linecap="round"/><path d="M-20 28H20L24 46H-24Z" fill="' + c + '"' + T + '/><rect x="-22" y="66" width="44" height="22" rx="3" fill="#d99a4e"' + T + '/>'); }
  var tete = function (x, y, c) { return '<path d="M' + (x - 15) + ' ' + (y + 34) + 'Q' + (x - 15) + ' ' + (y + 12) + ' ' + x + ' ' + (y + 12) + 'Q' + (x + 15) + ' ' + (y + 12) + ' ' + (x + 15) + ' ' + (y + 34) + 'Z" fill="' + c + '"' + T + '/><circle cx="' + x + '" cy="' + y + '" r="11" fill="#f2c29b"' + T + '/>'; };
  Object.assign(I.ICO, {
    troc: petit('soleil', 6, 14, -8) + petit('lune', 52, 30, 8) + '<path d="M52 12Q74 8 82 24M76 20L83 27L88 17M48 92Q26 96 18 80M24 84L17 77L12 87" fill="none" stroke="#3f9d6b" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/>',
    voisin: toit(26, '#ffc928') + toit(75, '#7fb8ea'), rares: '<path d="M8 66H92L86 92H14Z" fill="#e2b06a"' + T + '/><path d="M12 79H88"' + T2 + '/>' + g(36, 58, 1.250, R.CITRON) + '<g stroke="#4a8fd9" stroke-width="5" stroke-linecap="round"><path d="M68 10V46M52.400 19L83.600 37M83.600 19L52.400 37"/></g>',
    acheteurs: tete(24, 34, '#f28a7a') + tete(76, 34, '#7fb8ea') + tete(50, 50, '#8fd4a9'), vendeurs: toit(26, '#ffc928') + toit(75, '#7fb8ea'), leprix: '<g transform="rotate(-10 50 50)"><path d="M12 50L34 24H88V76H34Z" fill="#fff8ea"' + T + '/><circle cx="34" cy="50" r="5" fill="' + E + '"/>' + txt(64, 61, 30, '€') + '</g>',
    panier: '<path d="M24 48Q26 12 50 12Q74 12 76 48" fill="none" stroke="#a9682d" stroke-width="7"/>' + g(38, 46, 1.300, R.CITRON) + '<circle cx="62" cy="42" r="13" fill="#e8543c"' + T + '/><path d="M10 48H90L80 90H20Z" fill="#e2b06a"' + T + '/><path d="M14 62H86M18 76H82"' + T2 + '/>',
    plage: '<path d="M4 60Q30 48 52 60T98 58V94H4Z" fill="#f0d5a4"' + T + '/><path d="M56 30H94L86 46H62Z" fill="#a9682d"' + T + '/><path d="M74 30V8L90 24H74" fill="#fff8ea"' + T + '/><path d="M26 58Q18 44 28 34T26 10" fill="none" stroke="#8d86a0" stroke-width="7" stroke-linecap="round"/><path d="M16 66L36 58M18 58L36 66" stroke="#8a5a2b" stroke-width="5" stroke-linecap="round"/><circle cx="62" cy="76" r="8" fill="#ffd447"' + T2 + '/><circle cx="78" cy="78" r="8" fill="#ffd447"' + T2 + '/>',
    concurrence: '<path d="M4 90H96" stroke="' + E + '" stroke-width="3"/>' + [[30, '#ffc928'], [70, '#7fb8ea']].map(function (q) { return g(q[0], 0, 1, '<path d="M0 46L-4 66L-16 82M-4 66L10 72L8 88M-1 50L14 58M-1 50L-14 60" fill="none" stroke="' + E + '" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/><path d="M1 44L-4 66" stroke="' + q[1] + '" stroke-width="12" stroke-linecap="round"/><circle cx="4" cy="30" r="10" fill="#f2c29b"' + T + '/>'); }).join(''),
    aluminium: '<path d="M30 10V34Q30 44 24 44T18 34V10M24 44V92M24 10V34" fill="none" stroke="#8d95a8" stroke-width="6" stroke-linecap="round"/><path d="M74 92V54M74 54Q60 48 62 28Q64 10 74 10Q84 10 86 28Q88 48 74 54Z" fill="#cfd6e2" stroke="#8d95a8" stroke-width="6"/><path d="M42 26l3 7l7 3l-7 3l-3 7l-3-7l-7-3l7-3z" fill="#fff"' + T2 + '/>'
  });
  ['plage', 'concurrence', 'aluminium'].forEach(function (n) { I.ICO[n + 'Q'] = I.ICO[n]; });
  I.ICO.concurrenceQ = '<path d="M14 28H86V74H50L34 90V74H14Z" fill="#fff8ea"' + T + '/>' + txt(50, 64, 38, '?');
  window.DessinsMarche = { choisir: choisir, scene: scene, etals: etals, bas: bas, chezSoi: chezSoi, enFile: enFile, carte: carte, nom: function (c) { return CARTES[c][0]; } };
})();
