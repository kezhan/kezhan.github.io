// La poste des petits facteurs — « Le chien qui aboie » : pourquoi aboie-t-il chaque matin ? Un moment à vivre, porté par joueurs/autre.js.
// L'histoire vraie (Owney, le chien de la poste) : outils-jeux/sources.md, « Comprendre l'autre ».
(function (A) {
  'use strict';
  var E = '#2c3a5e', S = ' stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
  function r(x, y, l, h, f, a, p) { return '<rect x="' + x + '" y="' + y + '" width="' + l + '" height="' + h + '" rx="' + (a || 0) + '" fill="' + f + '"' + (p === undefined ? S : p) + '/>'; }
  function c(x, y, a, b, f, p) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + f + '"' + (p === undefined ? S : p) + '/>'; }
  function p(d, f, w) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (w === undefined ? S : w) + '/>'; }
  function t(o, dedans) { return '<g transform="' + o + '">' + dedans + '</g>'; }
  // Biscuit, tourné vers la droite, les pattes en (x, y). gueule : aboie, content, calme ; queue : haute ou non
  function chien(x, y, o) {
    o = o || {}; var P = o.poil || '#d99a55', Q = o.taches || '#fff3dc', g = o.g || 'aboie';
    return t('translate(' + x + ' ' + y + ') scale(' + (o.tourne ? -1 : 1) * (o.s || 1) + ' ' + (o.s || 1) + ')', A.trait(o.assis ? 'M-34-12Q-52-10-54-24' : 'M-34-42Q-50-50-48-68', P, 7, E)
      + (o.assis ? p('M-36 0Q-42-34-12-52L14-46Q20-18 14 0Z', P) + A.trait('M10-28V-3', P, 9, E) + A.trait('M-22-6H-6', P, 9, E) : A.trait('M-28-26V-3M-16-24V-3', P, 9, E) + p('M-40-34Q-40-52-20-52H18Q32-50 30-32 26-20 6-20H-26Q-40-20-40-34Z', P) + A.trait('M12-26V-3M24-28V-3', P, 9, E))
      + t(o.assis ? 'translate(-10 -6)' : '', p('M14-46Q8-78 30-82 48-84 52-70L68-66Q74-58 66-52L50-48Q36-36 14-46Z', P) + p('M50-52Q66-52 71-60 72-66 66-67L52-68Z', Q) + c(68, -65, 4.500, 3.600, E, '') + p('M26-80Q10-82 8-58 14-48 24-58Z', '#9a6330')
        + (g === 'aboie' ? p('M50-52L66-44Q58-36 46-44Z', '#e2533b') : g === 'content' ? p('M52-51q6 5 12 0') + p('M56-49q1 10 6 9 4-2 2-10Z', '#f48fb1') : p('M52-51q6 3 12-1')) + c(44, -68, 2.600, 3.200, E, '') + p('M14-46Q26-36 42-43', '', ' stroke="#ea5b52" stroke-width="6" stroke-linecap="round"'))
      + (o.plus || ''));
  }
  function ouaf(x, y, s) { return '<g class="flotte"><text x="' + x + '" y="' + y + '" text-anchor="middle" font-size="' + (s || 26) + '" font-weight="800" fill="#ea5b52" stroke="#fff" stroke-width="5" paint-order="stroke">OUAF !</text></g>'; }
  function maud(x, y, o) {
    o = o || {}; return A.perso({ x: x, y: y, s: o.s || 1.18, peau: '#8a5a3a', cheveux: '#2b1d18', coiffe: 'chignon', haut: '#4a9fe0', bas: '#2f4a8a', humeur: o.h || 'peur', mains: o.m || [[-24, -44], [24, -52]], regard: o.r === undefined ? -1 : o.r, tourne: o.tourne, encre: E,
      dessus: p('M-18-104Q-16-123 0-123T18-104Z', '#2f4a8a') + p('M-19-104Q-30-104-31-99L-14-101Z', '#2f4a8a') + p('M-13-73L18-42', '', ' stroke="#b98548" stroke-width="5"') + r(8, -50, 26, 24, '#d3a368', 4) + p('M8-44l13 9 13-9') });
  }
  function maitresse(x, y, o) { o = o || {}; return A.perso({ x: x, y: y, s: 1.12, peau: '#f3c9a2', cheveux: '#c9c4cf', coiffe: 'long', haut: '#a07bd6', bas: '#6b5a86', humeur: o.h || 'calme', mains: o.m || [[-24, -44], [24, -44]], regard: o.r === undefined ? 1 : o.r, encre: E }); }
  function rue() { return r(0, 0, 400, 300, '#dff0fb', 0, '') + c(330, 46, 40, 14, '#fff', '') + c(300, 38, 24, 14, '#fff', '') + p('M0 196Q90 172 200 190T400 184V300H0Z', '#a9d89a', '') + r(0, 262, 400, 40, '#d8d3cb', 0, '') + p('M0 262H400') + r(14, 96, 118, 128, '#8ec5ec') + p('M2 100L73 40 144 100Z', '#ea5b52') + r(34, 124, 30, 30, '#fff8dc', 3) + p('M49 124v30M34 139h30') + r(86, 150, 32, 74, '#b98548', 3) + c(110, 188, 2, 2, E, ''); }
  function barriere(ouverte) { var h = '', i; for (i = 0; i < 9; i++) h += p('M' + (4 + i * 22) + ' 264V214l8-9 8 9V264Z', '#fff'); h = p('M0 228H206M0 248H206', '', ' stroke="#c4ccda" stroke-width="7"') + h; return h + (ouverte ? '' : r(212, 210, 40, 54, '#fff', 3) + p('M220 212v50M232 212v50M244 212v50', '', ' stroke="#c4ccda" stroke-width="3"')) + r(206, 200, 9, 66, '#b98548', 2) + r(252, 200, 9, 66, '#b98548', 2) + r(256, 172, 34, 24, '#ffc94d', 4) + p('M262 180h20'); }
  function scene(e) {
    if (e === 'place') {   // trois petits dessins : ce que Biscuit a compris
      function cadre(x, dedans) { return t('translate(' + x + ' 62)', r(0, 0, 118, 150, '#fff', 12) + dedans); }
      return r(0, 0, 400, 300, '#ffe9bd', 0, '') + r(0, 246, 400, 60, '#a9d89a', 0, '') + t('translate(26 22) scale(.87)', cadre(12, maud(62, 134, { s: .82, h: 'calme' }) + p('M14 134H104')) + cadre(141, chien(50, 134, { s: .92 }) + '<text x="66" y="40" text-anchor="middle" font-size="24" font-weight="800" fill="#ea5b52">OUAF !</text>' + p('M14 134H104')) + cadre(270, t('translate(72 0)', maud(0, 134, { s: .7, h: 'calme', r: 1 })) + p('M44 60H16M44 84H10M44 108H18', '', ' stroke="#a9bcd8" stroke-width="5"') + p('M14 134H104'))
        + p('M129 138l10 0M134 132l6 6-6 6M258 138l10 0M263 132l6 6-6 6') + '<g font-size="19" font-weight="800" fill="' + E + '" text-anchor="middle"><text x="82" y="50">Il vient.</text><text x="200" y="50">J’aboie.</text><text x="318" y="50">Il part !</text></g>');
    }
    if (e === 'vrai') return r(0, 0, 400, 300, '#e8d9bd', 0, '') + r(0, 220, 400, 80, '#a8835a', 0, '') + p('M0 220H400') + r(30, 34, 76, 70, '#bfd9e8', 3) + p('M68 34v70M30 69h76') + r(300, 40, 70, 90, '#8a6a44', 3) + p('M300 70h70M300 100h70M324 40v90M348 40v90') + p('M150 270Q136 210 176 196T260 194Q312 200 300 270Z', '#d9c39a') + p('M182 196q-10-18 8-20 14 4 10 18Z', '#d9c39a') + r(214, 222, 54, 26, '#fffaf0', 3) + p('M214 222l27 16 27-16') + chien(214, 198, { g: 'calme', assis: 1, poil: '#b98a5a', s: 1.05 });
    if (e === 'apres') return r(0, 0, 400, 300, '#cfe6f2', 0, '') + p('M0 176Q80 130 170 168T400 150V300H0Z', '#b6d3a0', '') + r(-10, 96, 420, 128, '#8f3f38') + r(120, 116, 150, 108, '#4a2c28') + r(24, 116, 60, 46, '#dff0fb', 4) + r(312, 116, 60, 46, '#dff0fb', 4) + r(-10, 88, 420, 14, '#5c2a26', 4) + r(-10, 246, 420, 10, '#7b7f8c', 2) + c(60, 240, 22, 22, '#4b4f5c') + c(130, 240, 22, 22, '#4b4f5c') + c(280, 240, 22, 22, '#4b4f5c') + c(350, 240, 22, 22, '#4b4f5c') + p('M132 224q-4-50 24-52 30 0 28 52Z', '#d9c39a') + chien(212, 222, { g: 'content', poil: '#b98a5a', s: 1.16, plus: [[18, -40], [28, -34], [38, -36], [8, -34], [48, -42]].map(function (m, i) { return c(m[0], m[1], 5.500, 5.500, i % 2 ? '#e9edf3' : '#ffc94d', ' stroke="' + E + '" stroke-width="1.800"'); }).join('') });
    if (e === 'crie') return rue() + barriere() + t('translate(4 0)', chien(150, 262, { s: 1.12 })) + ouaf(166, 128, 34) + ouaf(92, 160, 24) + maud(332, 278, { h: 'ronde', m: [[-20, -100], [24, -44]] }) + A.bulle(318, 86, 108, 40, ['TAIS-TOI !'], [322, 132], false, 18);
    if (e === 'court') return rue() + barriere(true) + chien(236, 280, { s: 1.12 }) + p('M176 236h-26M172 252h-34', '', ' stroke="#a9bcd8" stroke-width="5" stroke-linecap="round"') + ouaf(262, 160, 28) + t('translate(356 282) rotate(9)', maud(0, 0, { r: 1, m: [[-30, -62], [28, -72]] }));
    if (e === 'ami' || e === 'fin') return rue() + barriere(true) + maitresse(196, 278, { h: 'joie', m: [[-24, -44], [24, -44]] }) + p('M224 228Q250 262 262 246', '', ' stroke="#ea5b52" stroke-width="4" fill="none"') + chien(256, 284, { g: 'content', assis: 1, s: 1.05 }) + maud(352, 280, { h: 'joie', m: [[-26, -40], [24, -52]] }) + (e === 'ami' ? A.bulle(310, 76, 158, 44, ['Bonjour, Biscuit !'], [340, 128], false, 17) : '');
    var parle = e === 'demande' || e === 'ouvre' || e === 'ferme';
    return rue() + (parle ? maitresse(62, 262, { h: e === 'ferme' ? 'triste' : 'calme' }) : '') + (parle ? chien(138, 260, { g: 'calme', s: 1.05 }) : chien(146, 262, { s: 1.12 })) + barriere() + (parle ? '' : ouaf(204, 146, 30)) + maud(332, 278, { h: parle ? 'calme' : 'peur' }) + (e === 'ouvre' ? A.bulle(166, 70, 214, 48, ['Tous les matins ! Et quand tu', 'repars, il est très fier.'], [82, 126], false, 15) : e === 'ferme' ? A.bulle(150, 72, 176, 42, ['Il n’est pas méchant…'], [82, 126], false, 16) : '');
  }
  A.jouer({
    cle: 'poste-v1', id: 'chien', titre: 'Le chien qui aboie', de: 'de Biscuit', retour: 'La poste', scene: scene,
    etonne: { s: 'debut', t: 'Chaque matin, Maud apporte le courrier. Chaque matin, Biscuit aboie très fort. Pourtant, elle ne lui a jamais rien fait.' },
    pari: { q: 'À ton avis, pourquoi ?', choix: [['Il est méchant', 'Tu avais parié sur la méchanceté. En fait, il croit faire son travail.'], ['Il garde sa maison', 'Tu avais parié sur la garde. Oui, et il croit même gagner chaque matin !'], ['Il veut une lettre', 'Tu avais parié sur une lettre. En fait, il croit garder sa maison.']] },
    regarde: { s: 'debut', t: 'Regarde bien. Touche les deux loupes.', points: [[158, 214, 'Biscuit reste derrière sa barrière. Il garde sa maison.', 'Biscuit'], [332, 206, 'Maud pose la lettre, puis elle repart. Comme tous les jours.', 'Maud']] },
    demande: { s: 'demande', q: 'Voilà la dame de la maison. Que demande Maud ?', choix: [['Que fait-il quand je repars ?', 'La dame répond : « Il s’arrête, et il rentre très fier. » Tiens, tiens !', 1, 'ouvre'], ['Pourquoi votre chien est-il méchant ?', 'La dame se fâche un peu : « Il n’est pas méchant. » On n’a rien appris.', 0, 'ferme']] },
    place: { s: 'place', bouton: 'Me mettre à sa place', t: 'Dans la tête de Biscuit, peut-être : quelqu’un vient, j’aboie, il part. Pour lui, ça marche à chaque fois !' },
    decide: { s: 'demande', q: 'Que peut faire Maud ?', choix: [
      ['Crier plus fort que lui', 'Biscuit aboie encore plus fort. Maintenant, ils sont deux à faire du bruit.', 0, 'crie'],
      ['Partir en courant', 'Il court derrière elle ! Pour un chien, ce qui court se poursuit. On ne court pas devant un chien.', 0, 'court'],
      ['Demander à être présentée', 'La dame tient Biscuit en laisse. Maud reste, calme, un petit moment, plusieurs matins. Il apprend qu’elle peut rester. Il se tait.', 1, 'ami']] },
    vrai: { s: 'vrai', q: 'En 1888, en Amérique, un chien nommé Owney s’installe dans une poste. Qu’est-ce qui lui plaît tant ?', choix: ['Les timbres', 'Les sacs de courrier', 'La sonnette'], bon: 1, apres: 'apres',
      t: 'Il dort sur les sacs, puis il les suit dans les trains, pendant neuf ans. À chaque gare, on accroche une médaille à son collier. En 1895, il fait même le tour du monde.', doute: 'Pourquoi les sacs ? Sans doute pour leur odeur. Personne n’a pu le lui demander.' },
    fin: 'fin', relie: 'Un chien que tu ne connais pas ? Demande d’abord à son maître, et ne le touche pas sans son accord.'
  });
})(typeof window === 'undefined' ? globalThis.Autre : window.Autre);
