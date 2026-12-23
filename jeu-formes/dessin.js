// L'atelier des formes : tous les dessins, tracés ici en SVG (aucune image extérieure).
(function () {
  'use strict';
  var D = window.FORMES_DONNEES, G = window.FORMES_GEO, K = D.couleurs, TRAIT = '#3b2f2a';
  function svg(vb, corps, cls) { return '<svg viewBox="' + vb + '" aria-hidden="true"' + (cls ? ' class="' + cls + '"' : '') + '>' + corps + '</svg>'; }
  function n(v) { return Math.round(v * 1000) / 1000; }
  function fonce(hex, f) {
    var v = parseInt(hex.slice(1), 16), r = Math.round(((v >> 16) & 255) * f), g = Math.round(((v >> 8) & 255) * f), b = Math.round((v & 255) * f);
    return '#' + ((1 << 24) | (r << 16) | (g << 8) | b).toString(16).slice(1);
  }

  // ---------- Tangra, la renarde menuisière : elle est faite de triangles ----------
  function renard() {
    return svg('0 0 120 120',
      '<g stroke-linejoin="round"><path d="M20 10 48 40 16 54Z" fill="#e8742c" stroke="#b4541a" stroke-width="3"/><path d="M100 10 72 40 104 54Z" fill="#e8742c" stroke="#b4541a" stroke-width="3"/>' +
      '<path d="M25 22 40 39 23 46Z" fill="#5a3a2a"/><path d="M95 22 80 39 97 46Z" fill="#5a3a2a"/>' +
      '<path d="M16 52 60 30 104 52 92 86 60 110 28 86Z" fill="#f08a3c" stroke="#b4541a" stroke-width="3"/>' +
      '<path d="M16 52 47 68 60 110 28 86Z" fill="#fff6e4"/><path d="M104 52 73 68 60 110 92 86Z" fill="#fff6e4"/>' +
      '<path d="M16 52 60 30 104 52 92 86 60 110 28 86Z" fill="none" stroke="#b4541a" stroke-width="3"/>' +
      '<path d="M51 97h18l-9 12Z" fill="#3b2f2a"/></g>' +
      '<g class="oeil" fill="#3b2f2a"><ellipse cx="45" cy="62" rx="5" ry="6"/><ellipse cx="75" cy="62" rx="5" ry="6"/></g><circle cx="46.5" cy="60" r="1.6" fill="#fff"/><circle cx="76.5" cy="60" r="1.6" fill="#fff"/>' +
      '<path d="M88 14l14-6-3 15Z" fill="#f6c02c" stroke="#b4541a" stroke-width="2" stroke-linejoin="round" class="crayon"/>', 'renard');
  }

  // ---------- les objets de la chasse aux formes ----------
  var S = ' stroke="' + TRAIT + '" stroke-width="3.5" stroke-linejoin="round" stroke-linecap="round"';
  var OBJ = {
    horloge: '<circle cx="50" cy="50" r="42" fill="#fff"' + S + '/><circle cx="50" cy="50" r="34" fill="#eaf6ff"/><path d="M50 14v7M50 79v7M14 50h7M79 50h7" fill="none"' + S + '/><path d="M50 50V28M50 50l15 9" fill="none"' + S + '/><circle cx="50" cy="50" r="4" fill="' + K.rouge + '"/>',
    ballon: '<circle cx="50" cy="50" r="42" fill="' + K.rouge + '"' + S + '/><path d="M18 24c18 14 46 14 64 0M18 76c18-14 46-14 64 0" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round"/><circle cx="36" cy="34" r="6" fill="#fff" opacity=".5"/>',
    pizza: '<circle cx="50" cy="50" r="42" fill="#e2a24a"' + S + '/><circle cx="50" cy="50" r="33" fill="#f7d774"/><g fill="' + K.rouge + '"><circle cx="38" cy="38" r="7"/><circle cx="62" cy="36" r="6"/><circle cx="66" cy="60" r="7"/><circle cx="42" cy="64" r="6"/></g><g fill="#3fa05a"><circle cx="52" cy="50" r="3"/><circle cx="30" cy="52" r="3"/><circle cx="55" cy="72" r="3"/></g>',
    roue: '<circle cx="50" cy="50" r="42" fill="#3d4450"' + S + '/><circle cx="50" cy="50" r="27" fill="#cfd8e2"' + S + '/><path d="M50 23v54M23 50h54M31 31l38 38M69 31 31 69" fill="none" stroke="#8792a0" stroke-width="4"/><circle cx="50" cy="50" r="8" fill="#8792a0"' + S + '/>',
    bouton: '<circle cx="50" cy="50" r="42" fill="' + K.bleu + '"' + S + '/><circle cx="50" cy="50" r="30" fill="none" stroke="#1f6aa5" stroke-width="5"/><g fill="#143f63"><circle cx="41" cy="41" r="5"/><circle cx="59" cy="41" r="5"/><circle cx="41" cy="59" r="5"/><circle cx="59" cy="59" r="5"/></g>',
    cookie: '<circle cx="50" cy="50" r="42" fill="#d79a55"' + S + '/><g fill="#6b3f22"><circle cx="34" cy="36" r="6"/><circle cx="60" cy="30" r="5"/><circle cx="68" cy="54" r="6"/><circle cx="44" cy="60" r="5"/><circle cx="58" cy="72" r="5"/><circle cx="28" cy="58" r="4"/></g>',
    fenetre: '<rect x="10" y="10" width="80" height="80" rx="3" fill="#a0673c"' + S + '/><rect x="20" y="20" width="60" height="60" fill="#9fdcf5"' + S + '/><path d="M50 20v60M20 50h60" fill="none"' + S + '/><path d="M26 44 40 26M58 44l8-10" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".8"/>',
    cadeau: '<rect x="10" y="10" width="80" height="80" rx="4" fill="' + K.vert + '"' + S + '/><path d="M50 10v80M10 50h80" stroke="' + K.jaune + '" stroke-width="12"/><rect x="10" y="10" width="80" height="80" rx="4" fill="none"' + S + '/><circle cx="50" cy="50" r="9" fill="' + K.jaune + '"' + S + '/>',
    de: '<rect x="10" y="10" width="80" height="80" rx="12" fill="#fff"' + S + '/><g fill="' + K.rouge + '"><circle cx="30" cy="30" r="7"/><circle cx="70" cy="30" r="7"/><circle cx="50" cy="50" r="7"/><circle cx="30" cy="70" r="7"/><circle cx="70" cy="70" r="7"/></g>',
    tableau: '<rect x="10" y="10" width="80" height="80" fill="#d9a441"' + S + '/><rect x="21" y="21" width="58" height="58" fill="#bfe9ff"' + S + '/><path d="M21 79 42 50l14 16 9-9 14 22Z" fill="#5fae6b"/><circle cx="64" cy="36" r="7" fill="' + K.jaune + '"/><rect x="21" y="21" width="58" height="58" fill="none"' + S + '/>',
    gaufre: '<rect x="10" y="10" width="80" height="80" rx="8" fill="#e9b04e"' + S + '/><g fill="#c98a2c"><rect x="20" y="20" width="16" height="16" rx="2"/><rect x="42" y="20" width="16" height="16" rx="2"/><rect x="64" y="20" width="16" height="16" rx="2"/><rect x="20" y="42" width="16" height="16" rx="2"/><rect x="42" y="42" width="16" height="16" rx="2"/><rect x="64" y="42" width="16" height="16" rx="2"/><rect x="20" y="64" width="16" height="16" rx="2"/><rect x="42" y="64" width="16" height="16" rx="2"/><rect x="64" y="64" width="16" height="16" rx="2"/></g>',
    part: '<path d="M8 14h84L50 92Z" fill="#f7d774"' + S + '/><path d="M8 14h84l-6 12H14Z" fill="#e2a24a"' + S + '/><g fill="' + K.rouge + '"><circle cx="38" cy="40" r="7"/><circle cx="60" cy="44" r="6"/><circle cx="50" cy="66" r="6"/></g>',
    chapeau: '<path d="M50 8 90 90H10Z" fill="' + K.violet + '"' + S + '/><path d="M36 37 64 37M26 58h48" stroke="' + K.jaune + '" stroke-width="7"/><path d="M50 8 90 90H10Z" fill="none"' + S + '/><circle cx="50" cy="10" r="7" fill="' + K.jaune + '"' + S + '/>',
    tente: '<path d="M50 10 92 88H8Z" fill="' + K.orange + '"' + S + '/><path d="M50 40 66 88H34Z" fill="#7a4520"' + S + '/><path d="M50 10v30" fill="none"' + S + '/>',
    panneau: '<path d="M50 9 93 86H7Z" fill="' + K.rouge + '"' + S + '/><path d="M50 30 75 75H25Z" fill="#fff"/><path d="M50 44v15" stroke="' + TRAIT + '" stroke-width="6" stroke-linecap="round"/><circle cx="50" cy="68" r="3.5" fill="' + TRAIT + '"/>',
    fanion: '<path d="M14 6v88" fill="none" stroke="#8a5a2e" stroke-width="6" stroke-linecap="round"/><path d="M16 12 94 44 16 76Z" fill="' + K.turquoise + '"' + S + '/><circle cx="38" cy="44" r="8" fill="#fff"/>',
    porte: '<rect x="24" y="6" width="52" height="88" rx="3" fill="#b9753f"' + S + '/><rect x="33" y="15" width="34" height="28" fill="#9c5d2c"/><rect x="33" y="52" width="34" height="33" fill="#9c5d2c"/><circle cx="66" cy="50" r="4.5" fill="' + K.jaune + '"' + S + '/>',
    livre: '<rect x="22" y="8" width="56" height="84" rx="4" fill="' + K.bleu + '"' + S + '/><rect x="22" y="8" width="12" height="84" fill="#1f6aa5"/><rect x="42" y="22" width="28" height="18" rx="2" fill="#fff"/><rect x="22" y="8" width="56" height="84" rx="4" fill="none"' + S + '/>',
    telephone: '<rect x="26" y="6" width="48" height="88" rx="8" fill="#2f3542"' + S + '/><rect x="32" y="16" width="36" height="60" fill="#8fd6f2"/><circle cx="50" cy="85" r="4" fill="#cfd8e2"/><g fill="#fff"><rect x="37" y="22" width="10" height="10" rx="2"/><rect x="53" y="22" width="10" height="10" rx="2"/><rect x="37" y="38" width="10" height="10" rx="2"/><rect x="53" y="38" width="10" height="10" rx="2"/></g>',
    chocolat: '<rect x="6" y="24" width="88" height="52" rx="4" fill="#7a4a2a"' + S + '/><g fill="#5d351c"><rect x="13" y="31" width="20" height="16" rx="2"/><rect x="40" y="31" width="20" height="16" rx="2"/><rect x="67" y="31" width="20" height="16" rx="2"/><rect x="13" y="53" width="20" height="16" rx="2"/><rect x="40" y="53" width="20" height="16" rx="2"/><rect x="67" y="53" width="20" height="16" rx="2"/></g>',
    enveloppe: '<rect x="6" y="22" width="88" height="56" rx="3" fill="#fff"' + S + '/><path d="M6 24 50 56 94 24" fill="none"' + S + '/><circle cx="50" cy="60" r="7" fill="' + K.rouge + '"/>',
    sapin: '<rect x="43" y="78" width="14" height="16" fill="#8a5a2e"' + S + '/><path d="M50 6 74 36H62L82 60H68L90 82H10L32 60H18L38 36H26Z" fill="' + K.vert + '"' + S + '/>'
  };
  function objet(nom) { return svg('0 0 100 100', OBJ[nom]); }
  // objets qui s'allongent : l de 0 à 1
  function long(nom, l) {
    var w = Math.round(l * 200), i, s = '', nb;
    if (nom === 'crayon') return svg('0 0 ' + w + ' 26', '<rect x="2" y="4" width="' + (w - 30) + '" height="18" fill="' + K.jaune + '"' + S + '/><rect x="2" y="4" width="14" height="18" fill="' + K.rose + '"' + S + '/><path d="M' + (w - 28) + ' 4 ' + (w - 3) + ' 13 ' + (w - 28) + ' 22Z" fill="#f1d3a2"' + S + '/><path d="M' + (w - 11) + ' 10 ' + (w - 3) + ' 13 ' + (w - 11) + ' 16Z" fill="' + TRAIT + '"/>');
    nb = Math.round((w - 26) / 21);
    for (i = 0; i < nb; i++) s += '<circle cx="' + (13 + i * 21) + '" cy="' + (i % 2 ? 15 : 12) + '" r="11" fill="' + (i % 2 ? '#62c36f' : K.vert) + '"' + S + '/>';
    s += '<circle cx="' + (13 + nb * 21) + '" cy="12" r="12" fill="' + K.jaune + '"' + S + '/><circle cx="' + (17 + nb * 21) + '" cy="9" r="2.4" fill="' + TRAIT + '"/><path d="M' + (13 + nb * 21) + ' 17q4 3 7-1" fill="none" stroke="' + TRAIT + '" stroke-width="2" stroke-linecap="round"/>';
    return svg('0 -1 ' + (nb * 21 + 28) + ' 28', s);
  }

  // ---------- les formes à manipuler ----------
  // le tracé d'une forme posée droite, centrée sur le milieu de sa boîte
  function trace(c) {
    var t = G.tailleForme(c), w = t[0] / 2, h = t[1] / 2;
    switch (c.f) {
      case 'rond': case 'ovale': return 'M' + n(-w) + ' 0a' + n(w) + ' ' + n(h) + ' 0 1 0 ' + n(2 * w) + ' 0a' + n(w) + ' ' + n(h) + ' 0 1 0 ' + n(-2 * w) + ' 0Z';
      case 'tri': return 'M0 ' + n(-h) + 'L' + n(w) + ' ' + n(h) + 'L' + n(-w) + ' ' + n(h) + 'Z';
      case 'demi': return 'M' + n(-w) + ' ' + n(h) + 'A' + n(w) + ' ' + n(w) + ' 0 0 1 ' + n(w) + ' ' + n(h) + 'Z';
      case 'equerre': return 'M' + n(-w) + ' ' + n(-h) + 'L' + n(w) + ' ' + n(h) + 'L' + n(-w) + ' ' + n(h) + 'Z';
      default: return 'M' + n(-w) + ' ' + n(-h) + 'H' + n(w) + 'V' + n(h) + 'H' + n(-w) + 'Z';
    }
  }
  function polygone(pts) { return 'M' + pts.map(function (p) { return n(p[0]) + ' ' + n(p[1]); }).join('L') + 'Z'; }
  // une perle : 'forme couleur' ou 'forme couleur p'
  function perle(code) {
    var m = code.split(' '), c = K[m[1]], e = m[2] === 'p' ? 0.58 : 1, d, st = ' fill="' + c + '" stroke="' + fonce(c, 0.68) + '" stroke-width="' + n(5 / e) + '" stroke-linejoin="round"';
    d = m[0] === 'rond' ? '<circle cx="50" cy="50" r="40"' + st + '/>' : m[0] === 'carre' ? '<rect x="12" y="12" width="76" height="76" rx="5"' + st + '/>' :
      m[0] === 'tri' ? '<path d="M50 10 92 86H8Z"' + st + '/>' : '<rect x="6" y="26" width="88" height="48" rx="5"' + st + '/>';
    return svg('0 0 100 100', '<g transform="translate(50 50) scale(' + e + ') translate(-50 -50)">' + d + '<circle cx="50" cy="' + (m[0] === 'tri' ? 58 : 50) + '" r="5" fill="rgba(0,0,0,.28)"/></g>', 'perle');
  }
  var NOMS_PERLE = { rond: ['rond', 'e'], carre: ['carré', ''], tri: ['triangle', ''], rect: ['rectangle', ''] };
  function nomPerle(code) { var m = code.split(' '); return (m[2] === 'p' ? 'petit ' : '') + NOMS_PERLE[m[0]][0] + ' ' + (m[1] === 'violet' ? 'violet' : m[1]); }

  // ---------- les petits détails qui apparaissent quand un dessin est fini (en unités de la planche) ----------
  var L = ' fill="none" stroke="' + TRAIT + '" stroke-width=".1" stroke-linecap="round" stroke-linejoin="round"';
  function rayons(x, y, r1, r2, c) { var s = '', i, a; for (i = 0; i < 8; i++) { a = i * Math.PI / 4; s += 'M' + n(x + r1 * Math.cos(a)) + ' ' + n(y + r1 * Math.sin(a)) + 'L' + n(x + r2 * Math.cos(a)) + ' ' + n(y + r2 * Math.sin(a)); } return '<path d="' + s + '" fill="none" stroke="' + c + '" stroke-width=".16" stroke-linecap="round"/>'; }
  function etoile(x, y, r, c) { var s = [], i, a, q; for (i = 0; i < 10; i++) { a = -Math.PI / 2 + i * Math.PI / 5; q = i % 2 ? r * 0.45 : r; s.push(n(x + q * Math.cos(a)) + ' ' + n(y + q * Math.sin(a))); } return '<path d="M' + s.join('L') + 'Z" fill="' + c + '" stroke="' + fonce(c, 0.7) + '" stroke-width=".06" stroke-linejoin="round"/>'; }
  var DECOR = {
    maison: function () { return rayons(8.6, 1.4, 1.15, 1.6, K.orange) + '<path d="M6.1 4.45v1.3M5.45 5.1h1.3"' + L + '/><circle cx="4.5" cy="6.6" r=".13" fill="' + K.jaune + '"/>' +
      '<path d="M.6 7.62q.25-.7.5 0 .25-.7.5 0 .25-.7.5 0M7.6 7.62q.25-.7.5 0 .25-.7.5 0 .25-.7.5 0" fill="none" stroke="#3fa05a" stroke-width=".14" stroke-linecap="round"/>' +
      '<path d="M3.15 4.5c.5.2 1.2.2 1.7 0" fill="none" stroke="#fff" stroke-width=".09" stroke-linecap="round" opacity=".7"/>'; },
    bateau: function () { return rayons(1.5, 1.4, 1.15, 1.55, K.jaune) + '<path d="M5.35.75 6.5 1.1 5.35 1.5Z" fill="' + K.rouge + '"/><g fill="#fff" stroke="' + TRAIT + '" stroke-width=".08"><circle cx="3.6" cy="5.7" r=".32"/><circle cx="5" cy="5.7" r=".32"/><circle cx="6.4" cy="5.7" r=".32"/></g>' +
      '<path d="M.4 7.6q.6-.6 1.2 0t1.2 0 1.2 0 1.2 0 1.2 0 1.2 0 1.2 0 .8 0" fill="none" stroke="' + K.bleu + '" stroke-width=".2" stroke-linecap="round"/>'; },
    fusee: function () { return etoile(1.4, 1.5, 0.5, K.jaune) + etoile(8.6, 2.6, 0.38, K.jaune) + etoile(8.2, 7.8, 0.3, K.jaune) + etoile(1.6, 8, 0.36, K.jaune) +
      '<path d="M4.55 3.75q.3-.45.75-.3" fill="none" stroke="#fff" stroke-width=".12" stroke-linecap="round"/><path d="M4 5.6h2M4 6.1h2"' + L + ' opacity=".35"/><path d="M5 8.4 4.7 7.2h.6Z" fill="' + K.jaune + '"/>'; },
    chat: function () { return '<g fill="' + TRAIT + '"><ellipse cx="2.95" cy="3.1" rx=".17" ry=".24"/><ellipse cx="4.05" cy="3.1" rx=".17" ry=".24"/><path d="M3.3 3.62h.4l-.2.26Z"/></g>' +
      '<path d="M3.5 3.88q-.25.3-.55.08M3.5 3.88q.25.3.55.08M2.5 3.7l-1 -.15M2.5 3.9l-1 .2M4.5 3.7l1-.15M4.5 3.9l1 .2"' + L + ' stroke-width=".07"/>' +
      '<path d="M2.6 1.75l.3.45M4.4 1.75l-.3.45" stroke="' + K.rose + '" stroke-width=".2" stroke-linecap="round"/><path d="M5.2 4.6q.9.5 1.9 0M5 5.6q1.2.5 2.4 0"' + L + ' opacity=".3"/>'; },
    poisson: function () { return '<circle cx="2.9" cy="3.1" r=".36" fill="#fff" stroke="' + TRAIT + '" stroke-width=".08"/><circle cx="2.82" cy="3.12" r=".15" fill="' + TRAIT + '"/><path d="M2.2 4.2q.5.4 1 .1"' + L + '/>' +
      '<path d="M4.3 2.8q.5.8 0 1.6M5.3 2.8q.5.8 0 1.6M6.2 3q.4.6 0 1.2" fill="none" stroke="#fff" stroke-width=".1" stroke-linecap="round" opacity=".6"/>' +
      '<circle cx="1.75" cy=".55" r=".26" fill="none" stroke="' + K.ciel + '" stroke-width=".1"/><circle cx=".9" cy="2.3" r=".2" fill="none" stroke="' + K.ciel + '" stroke-width=".1"/>'; },
    train: function () { return '<rect x="1.75" y="1.75" width="1.1" height="1" rx=".1" fill="#fff" stroke="' + TRAIT + '" stroke-width=".08"/><path d="M5.2 4.6h1.2"' + L + ' stroke-width=".18"/>' +
      '<g fill="#fff" opacity=".9"><circle cx="4.7" cy="1.5" r=".34"/><circle cx="5.3" cy="1" r=".42"/><circle cx="6.1" cy=".6" r=".5"/></g><path d="M.4 6.62h10.6" stroke="#7d6a58" stroke-width=".16" stroke-linecap="round"/>' +
      '<g fill="#cfd8e2"><circle cx="2.2" cy="5.8" r=".25"/><circle cx="4.3" cy="5.8" r=".25"/><circle cx="7.3" cy="5.8" r=".25"/><circle cx="9.5" cy="5.8" r=".25"/></g><rect x="7.1" y="3.3" width="1" height=".8" rx=".1" fill="#fff" opacity=".8"/><rect x="8.7" y="3.3" width="1" height=".8" rx=".1" fill="#fff" opacity=".8"/>'; },
    sapin: function () { return etoile(5, 0.55, 0.55, K.jaune) + '<g stroke="' + TRAIT + '" stroke-width=".05"><circle cx="4.4" cy="2.3" r=".2" fill="' + K.rouge + '"/><circle cx="5.6" cy="4.3" r=".22" fill="' + K.jaune + '"/><circle cx="4" cy="4.6" r=".2" fill="' + K.bleu + '"/><circle cx="3.4" cy="6.8" r=".22" fill="' + K.rouge + '"/><circle cx="5.2" cy="6.4" r=".22" fill="' + K.rose + '"/><circle cx="6.7" cy="6.9" r=".2" fill="' + K.jaune + '"/></g>' +
      '<path d="M8.2 7.3v1.6M7.4 8.1h1.6M1.8 7.7v1.2" stroke="' + K.jaune + '" stroke-width=".2"/>'; },
    robot: function () { return '<g fill="#fff" stroke="' + TRAIT + '" stroke-width=".08"><circle cx="4.45" cy="1.95" r=".33"/><circle cx="5.55" cy="1.95" r=".33"/></g><g fill="' + TRAIT + '"><circle cx="4.45" cy="1.95" r=".13"/><circle cx="5.55" cy="1.95" r=".13"/></g>' +
      '<path d="M4.5 2.7h1"' + L + '/><path d="M5 4.5v.8M4.6 4.9h.8"' + L + ' stroke-width=".14"/><g fill="' + K.rouge + '"><circle cx="3.9" cy="6" r=".14"/><circle cx="4.4" cy="6" r=".14"/></g>'; }
  };
  function decor(nom) { return DECOR[nom] ? DECOR[nom]() : ''; }

  // ---------- les enseignes des ateliers ----------
  function mini(pts, c, extra) { return '<path d="' + polygone(pts) + '" fill="' + c + '" stroke="' + fonce(c, 0.68) + '" stroke-width="2.5" stroke-linejoin="round"' + (extra || '') + '/>'; }
  var ICONES = {
    chasse: function () { return '<circle cx="30" cy="34" r="20" fill="' + K.rouge + '"/><path d="M66 12 90 52H42Z" fill="' + K.jaune + '"/><rect x="50" y="58" width="34" height="30" fill="' + K.bleu + '"/><circle cx="34" cy="62" r="17" fill="#fff" fill-opacity=".55" stroke="' + TRAIT + '" stroke-width="5"/><path d="M22 76 10 92" stroke="' + TRAIT + '" stroke-width="7" stroke-linecap="round"/>'; },
    trous: function () { return '<rect x="8" y="14" width="84" height="72" rx="8" fill="#c98f52" stroke="#8a5a2e" stroke-width="4"/><circle cx="30" cy="38" r="13" fill="#7a4a22"/><rect x="54" y="25" width="26" height="26" fill="#7a4a22"/><path d="M30 58 44 80H16Z" fill="' + K.jaune + '" stroke="#b58a12" stroke-width="2.5"/><rect x="52" y="62" width="30" height="15" fill="#7a4a22"/>'; },
    dessins: function () { return '<rect x="24" y="48" width="46" height="40" fill="' + K.jaune + '"/><path d="M47 14 80 48H14Z" fill="' + K.rouge + '"/><rect x="34" y="62" width="13" height="26" fill="' + K.brun + '"/><rect x="53" y="58" width="11" height="11" fill="' + K.ciel + '"/><circle cx="84" cy="20" r="9" fill="' + K.orange + '"/>'; },
    mesures: function () { return '<circle cx="36" cy="46" r="30" fill="' + K.rouge + '"/><circle cx="80" cy="68" r="12" fill="' + K.rouge + '"/><path d="M12 30c14 10 34 10 48 0M12 62c14-10 34-10 48 0" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/><path d="M8 90h84" stroke="' + TRAIT + '" stroke-width="4" stroke-linecap="round"/>'; },
    colliers: function () { return '<path d="M6 36q44 56 88 0" fill="none" stroke="' + TRAIT + '" stroke-width="3"/><circle cx="17" cy="48" r="10" fill="' + K.rouge + '"/><rect x="29" y="54" width="18" height="18" fill="' + K.bleu + '" transform="rotate(14 38 63)"/><path d="M50 58 61 78H39Z" fill="' + K.jaune + '"/><rect x="54" y="54" width="18" height="18" fill="' + K.bleu + '" transform="rotate(-14 63 63)"/><circle cx="83" cy="48" r="10" fill="' + K.rouge + '"/>'; },
    tangram1: function () { return mini([[10, 10], [90, 10], [50, 50]], K.rouge) + mini([[10, 10], [50, 50], [10, 90]], K.bleu) + mini([[90, 90], [50, 90], [90, 50]], K.jaune) + mini([[10, 90], [50, 90], [30, 70]], K.vert) + mini([[30, 70], [50, 90], [70, 70], [50, 50]], K.orange) + mini([[50, 50], [70, 70], [70, 30]], K.violet) + mini([[70, 30], [70, 70], [90, 50], [90, 10]], K.rose); },
    tangram2: function () { return mini([[30, 6], [30, 30], [42, 18]], K.vert) + mini([[54, 6], [54, 30], [42, 18]], K.violet) + mini([[42, 18], [54, 30], [42, 42], [30, 30]], K.orange) + mini([[42, 42], [66, 66], [18, 66]], K.rouge) + mini([[18, 66], [66, 66], [42, 90]], K.bleu) + mini([[42, 90], [66, 90], [66, 66]], K.jaune) + mini([[66, 90], [86, 90], [96, 78], [76, 78]], K.rose); },
    tangram3: function () { return mini([[14, 10], [44, 10], [84, 50], [54, 50]], K.rouge) + mini([[54, 50], [84, 50], [44, 90], [14, 90]], K.bleu) + '<path d="M70 14l5 10 11 1-8 8 2 11-10-5-10 5 2-11-8-8 11-1Z" fill="' + K.jaune + '" stroke="#b58a12" stroke-width="2"/>'; },
    polygones: function () { var p = [[50, 10], [90, 40], [75, 88], [25, 88], [10, 40]]; return mini(p, K.turquoise) + p.map(function (q) { return '<circle cx="' + q[0] + '" cy="' + q[1] + '" r="7" fill="#fff" stroke="' + TRAIT + '" stroke-width="3"/>'; }).join(''); },
    aires: function () { var s = '<rect x="10" y="10" width="80" height="80" fill="#fff" stroke="' + TRAIT + '" stroke-width="3"/>', c = [[0, 2], [1, 2], [2, 2], [1, 1], [2, 1], [2, 0], [3, 2]], i; c.forEach(function (q) { s += '<rect x="' + (10 + q[0] * 20) + '" y="' + (10 + q[1] * 20) + '" width="20" height="20" fill="' + K.vert + '"/>'; });
      for (i = 1; i < 4; i++) s += '<path d="M' + (10 + i * 20) + ' 10v80M10 ' + (10 + i * 20) + 'h80" stroke="' + TRAIT + '" stroke-width="1.5" opacity=".5"/>'; return s; },
    geoplan: function () { var s = '<rect x="8" y="8" width="84" height="84" rx="8" fill="#c98f52" stroke="#8a5a2e" stroke-width="4"/>', x, y; s += '<path d="M24 76 76 76 50 24Z" fill="rgba(232,85,61,.35)" stroke="' + K.rouge + '" stroke-width="5" stroke-linejoin="round"/>';
      for (y = 0; y < 3; y++) for (x = 0; x < 3; x++) s += '<circle cx="' + (24 + x * 26) + '" cy="' + (24 + y * 26) + '" r="5" fill="#f4e3c3" stroke="#6b4420" stroke-width="2"/>'; return s; },
    traces: function () { var s = '<rect x="8" y="8" width="84" height="84" rx="6" fill="#fff" stroke="' + TRAIT + '" stroke-width="3"/>', i; for (i = 1; i < 4; i++) s += '<path d="M' + (8 + i * 21) + ' 8v84M8 ' + (8 + i * 21) + 'h84" stroke="#9fc4dc" stroke-width="1.5"/>';
      return s + '<path d="M29 71V50L50 29 71 50V71Z" fill="none" stroke="' + K.bleu + '" stroke-width="5" stroke-linejoin="round"/><path d="M50 8v84" stroke="' + K.rouge + '" stroke-width="2.5" stroke-dasharray="5 4"/>'; },
    pavages: function () { return mini([[10, 10], [50, 10], [50, 30], [30, 30], [30, 50], [10, 50]], K.rouge) + mini([[50, 10], [90, 10], [90, 50], [70, 50], [70, 30], [50, 30]], K.jaune) + mini([[30, 30], [70, 30], [70, 70], [30, 70]], K.bleu) + mini([[10, 50], [30, 50], [30, 70], [50, 70], [50, 90], [10, 90]], K.vert) + mini([[70, 50], [90, 50], [90, 90], [50, 90], [50, 70], [70, 70]], K.violet); },
    libre: function () { return '<path d="M50 8l11 24 26 3-19 18 5 26-23-13-23 13 5-26L14 35l26-3Z" fill="' + K.jaune + '" stroke="#b58a12" stroke-width="3" stroke-linejoin="round"/>'; }
  };
  function icone(id) { return svg('0 0 100 100', ICONES[id] ? ICONES[id]() : ''); }
  // les quatre formes, pour montrer la consigne aux petits
  function modele(f) {
    var c = { rond: K.rouge, carre: K.bleu, triangle: K.jaune, rectangle: K.vert }[f], st = ' fill="' + c + '" stroke="' + fonce(c, 0.68) + '" stroke-width="5" stroke-linejoin="round"';
    return svg('0 0 100 100', f === 'rond' ? '<circle cx="50" cy="50" r="40"' + st + '/>' : f === 'carre' ? '<rect x="12" y="12" width="76" height="76"' + st + '/>' : f === 'triangle' ? '<path d="M50 10 92 86H8Z"' + st + '/>' : '<rect x="6" y="24" width="88" height="52"' + st + '/>');
  }

  window.FORMES_DESSIN = { renard: renard, objet: objet, long: long, trace: trace, polygone: polygone, perle: perle, nomPerle: nomPerle, decor: decor, icone: icone, modele: modele, fonce: fonce, n: n };
})();
