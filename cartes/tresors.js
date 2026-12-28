// Les trésors d'une personne : ses vrais outils et ses vrais papiers. Dans la vraie vie, on ne change pas de nom ; on gagne des outils et on écrit des choses
// (l'auteur, 27/12/2026 : « faire gagner au personnage les outils, différents papiers, et du coup c'est différents pouvoirs »).
// Un trésor par étape de vie (evolutions.js), dans le même ordre ; les faits et leurs sources sont ceux de l'étape. Chacun sert une fois par combat.
//   [dessin, nom, pouvoir, combien, ce que c'est]. Pouvoirs : energie, soin, elan (ajouté à la prochaine frappe), indice (il ne reste que deux réponses), bouclier.
window.Tresors = (function () {
  'use strict';
  const A = window.Album;
  const T = {
    einstein: [['boussole', 'La boussole', 'indice', 0, 'Son aiguille montre toujours le nord.'], ['emc2', 'L’article de 1905', 'energie', 2, 'E = mc² : un peu de matière contient énormément d’énergie.'], ['creux', 'La théorie de 1915', 'bouclier', 400, 'Une étoile courbe l’espace autour d’elle.'], ['medaille', 'La médaille Nobel', 'elan', 500, 'Il l’a reçue pour les grains de lumière.']],
    curie: [['cours', 'Les cours secrets', 'indice', 0, 'Maria apprenait en cachette, à Varsovie.'], ['fiole', 'La fiole de radium', 'energie', 2, 'Le radium brille tout seul dans le noir. Il est dangereux : on ne le savait pas encore.'], ['medailles', 'Les deux prix Nobel', 'elan', 400, 'Un en physique, un en chimie.'], ['voiture', 'La voiture à rayons X', 'soin', 600, 'Elle montrait aux médecins où étaient les éclats.']],
    archimede: [['bain', 'Le bain', 'soin', 300, 'L’eau te pousse vers le haut : c’est la poussée d’Archimède.'], ['levier', 'Le grand levier', 'elan', 400, 'Loin de l’appui, une petite force suffit.'], ['cercle', 'La mesure du cercle', 'bouclier', 400, 'Entre deux polygones de 96 côtés, il a coincé le nombre π.']],
    galilee: [['pente', 'La planche en pente', 'elan', 200, 'La bille avance de 1, puis 3, puis 5, puis 7.'], ['lunette', 'La lunette', 'indice', 0, 'Il y a vu les montagnes de la Lune.'], ['livre', 'Le livre de 1638', 'elan', 500, 'Il y explique comment les objets tombent.']],
    newton: [['pomme', 'La pomme', 'soin', 300, 'Elle tombe. Et la Lune, tombe-t-elle aussi ?'], ['prisme', 'Le prisme', 'indice', 0, 'Il sépare les couleurs cachées dans la lumière.'], ['principia', 'Les Principia', 'elan', 500, 'Une seule loi pour la pomme, la Lune et les planètes.']],
    alkhwarizmi: [['chiffres', 'Les dix chiffres', 'energie', 1, 'De 0 à 9 : ils viennent de l’Inde.'], ['colonnes', 'Le livre des calculs', 'elan', 300, 'Il explique comment additionner en colonnes.'], ['balance', 'Le livre d’algèbre', 'bouclier', 500, 'Ce qu’on fait d’un côté, on le fait de l’autre.']],
    brahmagupta: [['vers', 'Le livre en vers', 'soin', 300, 'Ses mathématiques s’écrivent comme des poèmes.'], ['zero', 'Les règles du zéro', 'bouclier', 600, 'Un nombre moins lui-même, c’est zéro.']],
    stevin: [['bourse', 'Les comptes du marchand', 'energie', 1, 'À Bruges, on compte toute la journée.'], ['dixieme', 'Le livre des dixièmes', 'elan', 400, 'Avec des dixièmes, on calcule comme avec des entiers.']],
    ahmes: [['calame', 'Le roseau et l’encre', 'indice', 0, 'Un scribe écrivait avec un roseau.'], ['papyrus', 'Le papyrus Rhind', 'elan', 400, 'Pour multiplier, on double : 7, 14, 28, 56.']],
    galois: [['livre', 'Les livres des savants', 'indice', 0, 'Il lisait, au lycée, ce que lisaient les savants.'], ['lettre', 'La lettre à un ami', 'elan', 600, 'Ses découvertes, écrites à un ami le 29 mai 1832.']],
    noether: [['cours', 'Les notes de cours', 'indice', 0, 'Elle écoutait, même quand elle n’avait pas le droit de s’inscrire.'], ['papillon', 'Le théorème de 1918', 'bouclier', 500, 'À chaque symétrie, quelque chose qui ne se perd jamais.'], ['anneaux', 'L’article de 1921', 'elan', 500, 'Il cherche les règles que partagent tous les calculs.']],
    tesla: [['bobine', 'La bobine Tesla', 'energie', 2, 'Elle fabrique de petits éclairs.']],
    pharaon: [['pyramide', 'La pyramide', 'bouclier', 500, 'Elle tient debout depuis plus de 4 500 ans.']],
    ninja: [['grappin', 'La corde et le crochet', 'bouclier', 400, 'Pour grimper sans bruit.']]
  };
  // les miens : ils viennent avec les idées que j'ai comprises (evolution.html)
  const MOI = [[1, ['cours', 'Mon cahier', 'indice', 0, 'J’y écris ce que j’ai compris.']], [4, ['loupe', 'Ma loupe', 'elan', 300, 'Pour regarder de tout près.']], [8, ['lunette', 'Ma lunette', 'energie', 2, 'Pour regarder très loin.']], [14, ['livre', 'Mon livre', 'elan', 500, 'C’est moi qui l’écris.']]];

  // ---- les dessins, dans un carré de 64
  const p = (d, f, x) => '<path d="' + d + '" fill="' + (f || 'none') + '" ' + (x || '') + '/>', c = (x, y, r, f, z) => '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '" ' + (z || '') + '/>', t = (x, y, s, m, f) => '<text x="' + x + '" y="' + y + '" font-size="' + s + '" font-weight="800" text-anchor="middle" fill="' + (f || '#4a2f1b') + '">' + m + '</text>', tr = (k, l) => 'stroke="' + k + '" stroke-width="' + (l || 2.5) + '" stroke-linecap="round" stroke-linejoin="round"';
  const papier = x => p('M12 8q20-4 40 0v44q-20 4-40 0z', '#f6e6bf', tr('#b08a4e', 2)) + p('M9 8q0-5 5-5h36q5 0 5 5t-5 4H14q-5 0-5-4zM9 55q0-5 5-5h36q5 0 5 5t-5 5H14q-5 0-5-5z', '#e2c68c', tr('#b08a4e', 2)) + x;
  const livre = (k, x) => p('M12 8q0-4 4-4h34v50H16q-4 0-4 4z', k) + p('M16 54h34v6H16q-4 0-4-3t4-3z', '#fff6dc', tr(k, 2)) + p('M18 4v50', 'none', 'stroke="#fff" stroke-opacity=".35" stroke-width="2"') + x;
  const ruban = (x, k) => p('M' + (x - 7) + ' 4h14l-3 22h-8z', k) + c(x, 40, 15, '#f2bd3a') + c(x, 40, 11, '#ffd96b') + p('M' + x + ' 32l2.500 5.500 6 .5-4.600 4 1.500 6-5.400-3.200-5.400 3.200 1.500-6-4.600-4 6-.5z', '#d59a1b');
  const D = {
    boussole: () => c(32, 33, 27, '#c98d2b') + c(32, 33, 22, '#fffaf0') + p('M32 14v4M32 48v4M13 33h4M47 33h4', 'none', tr('#7a5520', 2.5)) + '<g transform="rotate(32 32 33)">' + p('M32 15l6 18H26z', '#d9402f') + p('M32 51l6-18H26z', '#3b4a72') + '</g>' + c(32, 33, 3, '#fff') + c(32, 4, 3.5, '#c98d2b'),
    emc2: () => papier(t(32, 29, 10.5, 'E=mc²') + p('M20 38h24M20 44h18', 'none', tr('#b08a4e', 2))),
    creux: () => p('M2 22q18 0 24 18 6 12 12 0 6-18 24-18M2 34q14 0 20 14 10 16 20 0 6-14 20-14M14 22q8 14 10 32M50 22q-8 14-10 32', 'none', tr('#6b7fd1', 2.5)) + c(32, 33, 11, '#ffc83d') + c(29, 30, 4, '#ffe79a'),
    medaille: () => ruban(32, '#3b63b8'), medailles: () => '<g transform="translate(-13 -1) scale(.9)">' + ruban(32, '#3b63b8') + '</g><g transform="translate(18 5) scale(.9)">' + ruban(32, '#c8453a') + '</g>',
    cours: () => p('M8 12q12-6 24 2 12-8 24-2v40q-12-6-24 2-12-8-24-2z', '#fffaf0', tr('#3d5a8f', 3)) + p('M32 14v40M14 22q6-2 12 1M14 30q6-2 12 1M14 38q6-2 12 1M38 23q6-3 12-1M38 31q6-3 12-1', 'none', tr('#8ba0c9', 2)),
    fiole: () => c(32, 42, 24, '#9dffb4', 'opacity=".35"') + p('M26 6h12v16l12 26q3 10-7 11H21q-10-1-7-11l12-26z', '#e9f7ff', tr('#4b7a94', 2.5)) + p('M20 38h24l5 11q2 7-6 8H21q-8-1-6-8z', '#4fe08a') + c(27, 47, 3, '#d6ffe2') + c(37, 43, 2.2, '#d6ffe2') + p('M23 6h18', 'none', tr('#9b6a3a', 5)),
    voiture: () => p('M4 20h34v28H4z', '#e8ecf4', tr('#5a6784', 2.5)) + p('M38 28h12l9 10v10H38z', '#5f7fc4', tr('#3b4a72', 2.5)) + p('M42 31h7l5 7H42z', '#d8ecff') + c(16, 50, 6.5, '#2b3350') + c(47, 50, 6.5, '#2b3350') + c(16, 50, 2.5, '#cfd6ea') + c(47, 50, 2.5, '#cfd6ea') + p('M21 26v14M14 33h14', 'none', tr('#d9402f', 5)) + p('M8 14l-3-6M18 13V6M28 14l3-6', 'none', tr('#58c98b', 2.5)),
    bain: () => p('M6 30h52q0 24-18 24H24Q6 54 6 30z', '#f3f5fb', tr('#5a6784', 3)) + p('M10 30q6-6 11 0t11 0 11 0 11 0v6H10z', '#55b5e8') + c(24, 21, 8, '#e8b48a') + p('M16 24q8 12 16 0-1 12-8 12t-8-12z', '#efefef') + p('M50 8q5 7 0 10-5-3 0-10zM42 14q3 5 0 7-3-2 0-7z', '#55b5e8') + p('M16 54l-3 5M48 54l3 5', 'none', tr('#5a6784', 4)),
    levier: () => p('M6 46 58 22', 'none', tr('#9b6a3a', 6)) + p('M22 58l9-19 10 19z', '#5a6784') + c(13, 31, 11, '#8a94ab') + c(10, 28, 3, '#aeb7ca') + p('M54 4v11m-4-4 4 5 4-5', 'none', tr('#d9402f', 3.5)),
    cercle: () => papier(c(32, 30, 14, '#cfe3ff', tr('#3b63b8', 2.5)) + p('M32 14l14 8v16l-14 8-14-8V22z', 'none', tr('#d9402f', 2)) + t(32, 36, 16, 'π', '#26305c')),
    pente: () => p('M4 54h56L4 20z', '#c08a50', tr('#7a4a26', 2.5)) + c(16, 19, 7, '#d9402f') + c(14, 17, 2.2, '#ff9d8c') + p('M27 24l3 3M37 30l4 4M49 37l5 5', 'none', tr('#26305c', 3)),
    lunette: () => p('M8 40 44 16l7 11L15 50z', '#c98d2b', tr('#7a5520', 2.5)) + p('M42 13l8-5 9 14-8 6z', '#8a4b2a', tr('#5b3418', 2.5)) + p('M26 42 18 60M30 40l9 20', 'none', tr('#7a5520', 4)) + p('M10 10l1.500 4 4 1.500-4 1.500L10 21l-1.500-4-4-1.500 4-1.500z', '#ffc83d'),
    livre: () => livre('#a5432e', p('M26 16h18M26 23h18', 'none', tr('#ffd96b', 3)) + c(35, 38, 7, 'none', tr('#ffd96b', 2.5))),
    pomme: () => p('M32 20q-8-7-16-2-9 8-4 24 5 16 14 17 4 0 6-2 2 2 6 2 9-1 14-17 5-16-4-24-8-5-16 2z', '#d9402f') + p('M20 26q-5 6-2 15', 'none', tr('#ff9d8c', 3.5)) + p('M32 20q0-9 5-14', 'none', tr('#6d431f', 4)) + p('M37 13q8-9 17-5-5 10-17 5z', '#58a84c'),
    prisme: () => p('M2 34 24 32', 'none', tr('#f2f2f2', 5)) + p('M2 34 24 32', 'none', tr('#9aa6c4', 1.5)) + ['#d9402f', '#f2902f', '#ffd23f', '#4fae5d', '#3b83d6', '#7a4fc0'].map((k, i) => p('M40 ' + (29 + i * 1.6) + ' 62 ' + (24 + i * 5.5), 'none', 'stroke="' + k + '" stroke-width="5"')).join('') + p('M32 8 52 50H12z', '#d8ecff', 'opacity=".9" ' + tr('#4b7a94', 3)) + p('M32 14 22 42', 'none', tr('#fff', 3)),
    principia: () => livre('#26305c', c(36, 22, 9, 'none', tr('#ffd96b', 2)) + c(36, 22, 3.5, '#ffd96b') + c(45, 22, 2.5, '#d8ecff') + t(35, 45, 10, '1687', '#ffd96b')),
    chiffres: () => papier(t(32, 26, 11, '0 1 2 3') + t(32, 37, 11, '4 5 6') + t(32, 48, 11, '7 8 9')),
    colonnes: () => livre('#2f7d6a', t(36, 20, 13, '27', '#fff') + t(34, 33, 13, '+15', '#fff') + p('M25 37h20', 'none', tr('#ffd96b', 2.5)) + t(36, 50, 13, '42', '#ffd96b')),
    balance: () => livre('#7a4fc0', p('M35 14v28M22 20h26M28 43h14', 'none', tr('#ffd96b', 3)) + p('M17 32l5-12 5 12q-5 5-10 0zM43 32l5-12 5 12q-5 5-10 0z', '#fff')),
    vers: () => papier(p('M20 20q4-4 8 0t8 0 8 0M20 28q4-4 8 0t8 0M20 36q4-4 8 0t8 0 8 0M20 44q4-4 8 0t8 0', 'none', tr('#a5432e', 2.5))),
    zero: () => papier('<ellipse cx="32" cy="31" rx="10" ry="14" fill="none" ' + tr('#d9402f', 6) + '/>'),
    bourse: () => p('M22 14h20q-3 6 0 9 14 10 14 24 0 12-24 12T8 47q0-14 14-24 3-3 0-9z', '#a5672f', tr('#5b3418', 2.5)) + p('M20 23h24', 'none', tr('#ffd96b', 4)) + c(24, 45, 7, '#ffd23f', tr('#c98d2b', 2)) + c(37, 48, 7, '#ffd23f', tr('#c98d2b', 2)) + c(34, 37, 6, '#ffe07a', tr('#c98d2b', 2)),
    dixieme: () => livre('#3b63b8', t(36, 24, 15, '0,1', '#fff') + Array.from({ length: 10 }, (_, i) => '<rect x="' + (23.5 + i * 2.4) + '" y="32" width="1.900" height="12" fill="' + (i ? '#9db7ea' : '#ffd23f') + '"/>').join('')),
    calame: () => p('M12 40h26v14q0 6-6 6H18q-6 0-6-6z', '#3f7f8f', tr('#22495a', 2.5)) + p('M12 40h26', 'none', tr('#1b1b22', 5)) + p('M30 42 54 6l5 4-22 34z', '#d9a85a', tr('#7a5520', 2)) + p('M30 42l7 2-9 6z', '#1b1b22'),
    papyrus: () => papier(t(24, 22, 8.5, '1', '#7a5520') + t(24, 31, 8.5, '2', '#7a5520') + t(24, 40, 8.5, '4', '#7a5520') + t(24, 49, 8.5, '8', '#7a5520') + t(41, 22, 8.5, '7', '#a5432e') + t(41, 31, 8.5, '14', '#a5432e') + t(41, 40, 8.5, '28', '#a5432e') + t(41, 49, 8.5, '56', '#a5432e')),
    lettre: () => p('M4 14h56v38H4z', '#fff3d6', tr('#b08a4e', 2.5)) + p('M4 14l28 22 28-22M4 52l20-22M60 52 40 30', 'none', tr('#b08a4e', 2.5)) + c(32, 37, 8, '#c8302e') + t(32, 41, 11, 'É', '#fff'),
    papillon: () => papier(p('M31 31Q18 12 16 24t15 9Q18 38 22 46t9-13zM33 31Q46 12 48 24T33 33q13 5 9 13t-9-13z', '#7a4fc0') + p('M32 20v28', 'none', tr('#26305c', 3))),
    anneaux: () => papier(c(25, 28, 9, 'none', tr('#d9402f', 3.5)) + c(39, 28, 9, 'none', tr('#3b63b8', 3.5)) + c(32, 39, 9, 'none', tr('#2f7d6a', 3.5))),
    bobine: () => p('M18 60h28l-3-8H21z', '#5b3418') + p('M26 22h12v30H26z', '#c98d2b') + p('M25 26h14M25 31h14M25 36h14M25 41h14M25 46h14', 'none', tr('#8a4b2a', 2.5)) + '<ellipse cx="32" cy="17" rx="16" ry="7" fill="#aeb7ca" stroke="#5a6784" stroke-width="2.5"/>' + p('M14 14 6 9l1 8-6-3M50 14l8-5-1 8 6-3M32 9l-3-5 6 1-1-5', 'none', tr('#7b5bff', 2.8)),
    pyramide: () => p('M32 6 60 54H4z', '#e3b45f') + p('M32 6 60 54H40z', '#b98338') + p('M25 18h12M17 32h20M9 45h29', 'none', tr('#b98338', 2)),
    grappin: () => p('M10 60Q4 40 22 38t16-16', 'none', tr('#c9a46a', 5)) + p('M38 22 46 12M46 12q-13-4-17 7M46 12q12 4 7 17M46 12q6-8 12-5', 'none', tr('#5a6784', 5)),
    loupe: () => p('M40 40 57 57', 'none', tr('#7a4a26', 9)) + c(27, 27, 20, '#d8ecff', tr('#5a6784', 5)) + p('M17 24q3-8 10-9', 'none', tr('#fff', 4))
  };
  const dessin = k => '<svg class="tresor" viewBox="0 0 64 64" aria-hidden="true">' + D[k]() + '</svg>';
  const effet = (p, n) => p === 'energie' ? '+ ' + n + ' énergie' + (n > 1 ? 's' : '') : p === 'soin' ? '+ ' + A.nombre(n) + ' vie' : p === 'elan' ? 'frappe + ' + A.nombre(n) : p === 'bouclier' ? 'coup reçu − ' + A.nombre(n) : 'il ne reste que 2 réponses';
  const objet = l => l && { dessin: l[0], nom: l[1], pouvoir: l[2], combien: l[3], dit: l[4], svg: dessin(l[0]), effet: effet(l[2], l[3]) };
  const tous = id => (id === 'moi' ? MOI.map(x => x[1]) : T[id] || []).map(objet);
  const comprises = () => { const e = A.lire().evo || {}; return Object.keys(e).filter(k => window.Evoluer && Evoluer.savoirs[k]).reduce((s, k) => s + (+e[k] || 0), 0); };
  // ceux que la personne a déjà : autant que d'étapes de sa vie vécues dans l'album
  const combien = id => id === 'moi' ? MOI.filter(x => x[0] <= comprises()).length : window.Evoluer && Evoluer.vie(id) ? Evoluer.ou(id) + 1 : tous(id).length;
  const siens = id => tous(id).slice(0, combien(id));
  // la rangée d'une carte : les trésors gagnés, puis la place des suivants
  const rangee = (id, n) => { const l = tous(id), k = n == null ? combien(id) : n; return l.length ? '<span class="tresors" role="img" aria-label="' + k + ' trésor' + (k > 1 ? 's' : '') + ' sur ' + l.length + '">' + l.map((x, i) => i < k ? x.svg : '<i></i>').join('') + '</span>' : ''; };
  const prochain = () => { const x = MOI.filter(y => y[0] > comprises())[0]; return x ? { nom: x[1][1], reste: x[0] - comprises() } : null; };
  return { effet, tous, siens, rangee, prochain, a: (id, n) => objet((T[id] || [])[n]), ids: Object.keys(T) };
})();
