/* Mon corps, quelle machine ! — les dix missions difficiles (série 9), et leur moteur de calcul.
   jeu.js appelle CorpsGrands(outils) avec ses propres outils : ce fichier ne contient que des dessins, des questions et un pavé de chiffres. */
window.CorpsGrands = function (T) {
'use strict';
var F = T.F, melange = T.melange, ranger = T.ranger, grille = T.grille, maj = T.maj, E = D.ENFANTS, UN = F(0, 0, 1);
function mil(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u202f'); }   // 12 600
function auHasard(t) { return t[Math.floor(Math.random() * t.length)]; }
function trait(d, c, w, plus) { return '<path d="' + d + '" fill="none" stroke="' + c + '" stroke-width="' + w + '" stroke-linecap="round" stroke-linejoin="round"' + (plus || '') + '/>'; }
function etiquette(t, w) { return '<rect class="etiq" x="' + -w / 2 + '" y="-26" width="' + w + '" height="52" rx="26"/><text class="etiq-t" style="font-size:22px" y="7.5">' + t + '</text>'; }
function case_(x, y, w, num, de) {   // la place vide d'une étiquette, son numéro, et le trait qui la relie au dessin
  return (de ? '<path class="trait" d="M' + de[0] + ' ' + de[1] + 'L' + x + ' ' + y + '"/><circle cx="' + de[0] + '" cy="' + de[1] + '" r="7" fill="#3b2a4f"/><rect x="' + (x - w / 2) + '" y="' + (y - 28) + '" width="' + w + '" height="56" rx="28" fill="#fff6e6"/>' : '') +
    '<rect class="trou" x="' + (x - w / 2) + '" y="' + (y - 28) + '" width="' + w + '" height="56" rx="28"/>' + (num ? '<text class="chip" x="' + x + '" y="' + (y + 8) + '" opacity=".55">' + num + '</text>' : '');
}
function etiquettes(liste, w, num, pr) {   // liste : [type, nom, x, y, point du dessin, phrase juste, aide]
  return { cibles: liste.map(function (l, i) { return { type: l[0], x: l[2], y: l[3], r: 58, vide: case_(l[2], l[3], w, num ? i + 1 : 0, l[4]) }; }),
    pieces: liste.map(function (l) { return { type: l[0], nom: l[1], svg: etiquette(l[1], w), pr: pr || 54, ok: l[5], aide: l[6] }; }) };
}

/* ---------- 1. les noms savants des os ---------- */
function mOs() {
  var f = F(300, 28, 1.08), p = function (x, y) { return f(x, y); };
  var r = etiquettes([
    ['clavicule', 'clavicule', 98, 110, p(-33, 151), 'La clavicule relie l’épaule au haut de la poitrine.', 'Cet os fin est couché tout en haut de la poitrine, vers l’épaule.'],
    ['humerus', 'humérus', 98, 240, p(-66, 187), 'L’humérus : le seul os du haut du bras.', 'Cherche l’os unique du haut du bras, entre l’épaule et le coude.'],
    ['radius', 'radius et ulna', 98, 370, p(-85, 243), 'Le radius et l’ulna, aussi appelée cubitus : les deux os de l’avant-bras.', 'Ils sont deux, côte à côte, entre le coude et le poignet.'],
    ['femur', 'fémur', 98, 500, p(-32, 356), 'Le fémur : l’os le plus long du corps.', 'C’est l’os de la cuisse, entre la hanche et le genou.'],
    ['crane', 'crâne', 502, 90, p(30, 40), 'Le crâne : un casque pour le cerveau.', 'Il protège le cerveau : regarde tout en haut.'],
    ['cotes', 'côtes', 502, 220, p(42, 196), 'Les côtes : douze paires autour du cœur et des poumons.', 'Elles forment une cage autour du cœur et des poumons.'],
    ['bassin', 'bassin', 502, 350, p(36, 300), 'Le bassin relie la colonne vertébrale aux jambes.', 'Les deux jambes s’y accrochent.'],
    ['tibia', 'tibia et fibula', 502, 480, p(34, 436), 'Le tibia et la fibula, aussi appelée péroné : entre le genou et la cheville.', 'Ils sont deux, côte à côte, entre le genou et la cheville.']
  ], 184, false, 66);
  r.cibles.forEach(function (c) { c.vide = c.vide.replace('class="trait"', 'class="trait clair"').replace('r="7" fill="#3b2a4f"', 'r="9" fill="#ffc54a" stroke="#2f3270" stroke-width="3"'); });
  ranger(r.pieces, grille([708, 897], [90, 230, 370, 510]));
  return { type: 'glisse', cibles: r.cibles, pieces: r.pieces, pause: 2600,
    decor: T.radio(300) + D.g(f.tr, D.silhouette('#5661bd', { grand: true }) + T.squelette(['crane', 'colonne', 'cotes', 'bassin', 'humerus', 'avantbras', 'femur', 'tibia', 'clavicule', 'main', 'pied'])) + T.plateau(608, 12, 388, 576),
    consigne: 'Voici huit noms d’os, comme sur une vraie radiographie. Relie chaque nom à son os.', picto: D.svg(D.OBJ.osCroises()) };
}

/* ---------- 2. les muscles du bras ---------- */
function mMuscles() {
  var biceps = 'M236 306C300 196 468 190 552 272 470 312 330 326 236 306z', triceps = 'M232 366C300 462 480 474 572 410 480 396 330 378 232 366z', peau = '#f3c9a2';
  function z(id, nom, ca, role, forme, cs, r) { return { id: id, nom: nom, ca: ca, role: role, forme: forme, cs: cs, r: r }; }
  var zones = [
    z('humerus', 'l’humérus', 'c’est l’humérus', 'l’os du haut du bras', trait('M210 338L570 360', '#000', 40), [[400, 348]], 30),
    z('biceps', 'le biceps', 'c’est le biceps', 'il plie le bras', '<path d="' + biceps + '"/>', [[395, 255]], 54),
    z('triceps', 'le triceps', 'c’est le triceps', 'il tend le bras', '<path d="' + triceps + '"/>', [[410, 420]], 46),
    z('avant', 'le radius et l’ulna', 'ce sont le radius et l’ulna', 'les deux os de l’avant-bras', trait('M650 290L734 150', '#000', 62), [[694, 216]], 44),
    z('coude', 'le coude', 'c’est le coude', 'l’articulation du bras', '<circle cx="604" cy="368" r="38"/>', [[604, 368]], 38),
    z('tendon', 'le tendon', 'c’est un tendon', 'la corde qui attache le muscle à l’os', trait('M566 274L626 288', '#000', 42), [[592, 279]], 28)
  ];
  var Q = { biceps: 'Pour plier le bras, un muscle se raccourcit et gonfle. Lequel ?', triceps: 'Pour tendre le bras, quel muscle tire à son tour ?', humerus: 'Quel os va de l’épaule au coude ?', avant: 'Touche les deux os qui tournent pour retourner la main.',
    coude: 'Où se trouve l’articulation, comme la charnière d’une porte ?', tendon: 'Qu’est-ce qui attache le biceps à l’os, comme une corde ?' };
  return { type: 'touche', f: UN, zones: zones, cadre: [36, 100, 860, 450],
    decor: T.rond(460, 310, 285) + trait('M150 350L604 364', peau, 212) + '<ellipse cx="400" cy="268" rx="190" ry="84" fill="' + peau + '"/>' + trait('M604 364L742 130', peau, 128) + '<circle cx="604" cy="372" r="98" fill="' + peau + '"/>' + trait('M742 130L770 82', peau, 104) + trait('M760 84L816 60M768 96L826 92M764 108L818 122', peau, 34) +
      '<g class="muscle m-triceps">' + trait('M560 410L622 398M240 368L186 360', '#fff3df', 18) + '<path d="' + triceps + '" fill="#d9525a"/>' + trait('M290 388C370 428 460 436 530 414M300 404C370 440 440 446 500 432', '#f08a8c', 5) + '</g>' +
      D.os(206, 338, 574, 358, 26) + D.os(624, 344, 722, 178, 16) + D.os(656, 356, 752, 196, 16) +
      '<g class="muscle m-biceps">' + trait('M546 270L640 292M240 306L190 312', '#fff3df', 20) + '<path d="' + biceps + '" fill="#e8636a"/>' + trait('M282 290C340 226 460 222 516 268M300 300C360 256 440 250 494 280', '#f59a9b', 5) + '</g>',
    etapes: melange(zones).map(function (o) { return { z: o.id, dit: Q[o.id], ok: maj(o.nom) + ' : ' + o.role + '.' }; }),
    surOk: function (et) { var m = T.$('.m-' + et.z); if (m) { m.classList.remove('gonfle'); void m.getBoundingClientRect(); m.classList.add('gonfle'); } } };
}

/* ---------- 3. le réflexe ---------- */
function mReflexe(e) {
  var r = etiquettes([
    ['a', 'La peau sent la brûlure', 440, 66, null, 'D’abord, la peau sent la chaleur.', 'Tout commence là où ça brûle : à la main.'],
    ['b', 'Un nerf porte l’alerte', 440, 182, null, 'L’alerte file dans un nerf, vers le dos.', 'L’alerte part de la peau, avant toute décision.'],
    ['c', 'La moelle épinière répond', 440, 298, null, 'La moelle épinière, dans le dos, répond sans attendre le cerveau.', 'Elle reçoit l’alerte, puis elle donne un ordre.'],
    ['d', 'Un nerf porte l’ordre', 440, 414, null, 'L’ordre repart vers le bras, par un autre nerf.', 'L’ordre vient après la réponse de la moelle épinière.'],
    ['e', 'Le muscle retire la main', 440, 530, null, 'Le muscle se contracte : la main est sauvée !', 'C’est la fin de l’histoire : le bras bouge.']
  ], 296, false, 56);
  r.cibles.forEach(function (c, i) { c.vide = case_(c.x, c.y, 296) + '<circle cx="256" cy="' + c.y + '" r="24" fill="#19b6a4"/><text class="chip" style="fill:#fff" x="256" y="' + (c.y + 8) + '">' + (i + 1) + '</text>' + (i ? trait('M256 ' + (c.y - 82) + 'v46m-9-10l9 10l9-10', '#19b6a4', 5) : ''); });
  ranger(r.pieces, [66, 182, 298, 414, 530].map(function (y) { return [800, y]; }));
  return { type: 'glisse', cibles: r.cibles, pieces: r.pieces, pause: 2600,
    decor: T.tapis(110, 96) + D.g('translate(104,150) scale(.86)', D.enfant(e)) + '<g transform="translate(180,430)">' + trait('M-34-6h-26', '#3b2a4f', 12) + '<path d="M-36-16h72v26a20 20 0 0 1-20 20h-32a20 20 0 0 1-20-20z" fill="#7d8796"/><rect x="-42" y="-24" width="84" height="12" rx="6" fill="#5a6472"/>' + trait('M-16-36q-8-10 0-20t0-20M12-36q-8-10 0-20t0-20', '#ff8f5a', 5) + '</g>' +
      '<g transform="translate(110,70)"><path d="M-66-32h132a20 20 0 0 1 20 20v24a20 20 0 0 1-20 20h-56l-14 26-8-26h-54a20 20 0 0 1-20-20v-24a20 20 0 0 1 20-20z" fill="#fff"/><text class="chip" y="9">Aïe, chaud !</text></g>' + T.plateau(620, 12, 368, 576),
    consigne: e.nom + ' touche une casserole brûlante et retire sa main avant même d’y penser. Remets les étapes dans l’ordre.', picto: D.svg(D.SENS.main()) };
}

/* ---------- 4. l'œil en coupe ---------- */
function mOeil() {
  function z(id, nom, ca, role, forme, cs, r) { return { id: id, nom: nom, ca: ca, role: role, forme: forme, cs: cs, r: r }; }
  var arc = 'M614 118A196 196 0 0 1 614 482';
  var zones = [
    z('cornee', 'la cornée', 'c’est la cornée', 'la vitre transparente de l’œil', trait('M366 176Q244 300 366 424', '#000', 44), [[305, 300]], 26),
    z('retine', 'la rétine', 'c’est la rétine', 'l’écran au fond de l’œil', trait(arc, '#000', 44), [[709, 200], [709, 400]], 28),
    z('nerf', 'le nerf optique', 'c’est le nerf optique', 'le câble qui va au cerveau', trait('M750 372L900 414', '#000', 60), [[830, 394]], 38),
    z('iris', 'l’iris', 'c’est l’iris', 'l’anneau coloré', trait('M384 178L398 238M398 362L384 422', '#000', 42), [[391, 206], [391, 394]], 30),
    z('pupille', 'la pupille', 'c’est la pupille', 'le trou qui laisse entrer la lumière', '<rect x="366" y="258" width="48" height="84" rx="16"/>', [[392, 300]], 26),
    z('cristallin', 'le cristallin', 'c’est le cristallin', 'la lentille qui rend l’image nette', '<ellipse cx="462" cy="300" rx="42" ry="92"/>', [[464, 300]], 38)
  ];
  var Q = { cornee: 'Quelle vitre transparente et bombée protège l’avant de l’œil ?', iris: 'Quel anneau donne sa couleur à l’œil, et se resserre en pleine lumière ?', pupille: 'Par quel trou la lumière entre-t‑elle ?', cristallin: 'Quelle lentille change de forme pour voir net, de près ou de loin ?',
    retine: 'Sur quel écran l’image se dessine-t‑elle, à l’envers ?', nerf: 'Par quel câble l’image part-elle vers le cerveau ?' };
  return { type: 'touche', f: UN, zones: zones, cadre: [8, 70, 930, 460],
    decor: '<path d="M366 176A213.700 213.700 0 1 1 366 424z" fill="#fff" stroke="#e8d9cf" stroke-width="10"/><circle cx="540" cy="300" r="190" fill="#eef8fb"/><path d="M366 176Q244 300 366 424L404 404V196z" fill="#dff3fb"/>' + trait('M750 372L900 414', '#e9bd4e', 50) + trait('M756 366L900 406M752 382L896 424', '#f7dc8d', 6) +
      trait(arc, '#f0925c', 20) + trait('M366 176Q244 300 366 424', '#8fd0ea', 16) + trait('M384 178L398 238M398 362L384 422', '#6a8f3c', 26) + trait('M384 184L395 232M395 368L384 416', '#93b95c', 8) +
      '<ellipse cx="462" cy="300" rx="34" ry="84" fill="#bfe3f5" stroke="#7fb9d8" stroke-width="5"/>' + trait('M446 252q-8 44 0 84', '#fff', 7, ' opacity=".8"') +
      '<g class="rayon">' + trait('M110 236L462 300L716 346M110 364L462 300L716 254', '#ffb52e', 6, ' stroke-dasharray="4 14"') + '</g>' + D.g('translate(90,300) scale(1.55)', D.OBJ.fleur()) + D.g('translate(690,300) rotate(180) scale(.95)', D.OBJ.fleur()) + '',
    etapes: melange(zones).map(function (o) { return { z: o.id, dit: Q[o.id], ok: maj(o.nom) + ' : ' + o.role + '.' }; }) };
}

/* ---------- 5. les dents ---------- */
function mDents() {
  var LARG = [['molaire', 72], ['molaire', 72], ['molaire', 72], ['premolaire', 54], ['premolaire', 54], ['canine', 46], ['incisive', 40], ['incisive', 40]], tous = LARG.concat(LARG.slice().reverse());
  var pts = [], L = 0, i, a, q, cx = 285, cy = 92, rx = 188, ry = 410;
  for (i = 0; i <= 600; i++) { a = Math.PI * i / 600; q = [cx - rx * Math.cos(a), cy + ry * Math.sin(a), 0]; if (i) L += T.dist(q[0], q[1], pts[i - 1][0], pts[i - 1][1]); q[2] = L; pts.push(q); }
  var somme = tous.reduce(function (s, d) { return s + d[1]; }, 0), k = L / somme, ici = 0, cs = { molaire: [], premolaire: [], canine: [], incisive: [] }, formes = { molaire: '', premolaire: '', canine: '', incisive: '' }, dents = '';
  tous.forEach(function (d) {
    var m = (ici + d[1] / 2) * k, j = 0; ici += d[1]; while (j < 599 && pts[j][2] < m) j++;
    var p = pts[j], o = pts[Math.max(0, j - 3)], n = pts[Math.min(600, j + 3)], ang = Math.atan2(n[1] - o[1], n[0] - o[0]) * 180 / Math.PI, w = d[1] * k - 5, h = { molaire: 66, premolaire: 56, canine: 48, incisive: 34 }[d[0]], g = '<g transform="translate(' + p[0].toFixed(1) + ',' + p[1].toFixed(1) + ') rotate(' + ang.toFixed(1) + ')">';
    dents += g + '<rect x="' + -w / 2 + '" y="' + -h / 2 + '" width="' + w + '" height="' + h + '" rx="' + (d[0] === 'incisive' ? 10 : d[0] === 'canine' ? 20 : 17) + '" fill="#fffdf6" stroke="#d8c9b4" stroke-width="3"/>' +
      (d[0] === 'molaire' ? trait('M-14 0h28M0-15v30M-14-12l6 6M14-12l-6 6M-14 12l6-6M14 12l-6-6', '#cdbba2', 4) : d[0] === 'premolaire' ? trait('M-10 0h20', '#cdbba2', 4) + '<circle cy="-13" r="3" fill="#cdbba2"/><circle cy="13" r="3" fill="#cdbba2"/>' : d[0] === 'canine' ? '<path d="M0-9l8 9-8 9-8-9z" fill="#e2d3bd"/>' : trait('M-10 0h20', '#e2d3bd', 4)) + '</g>';
    formes[d[0]] += g + '<rect x="' + -(w + 5) / 2 + '" y="' + -(h + 26) / 2 + '" width="' + (w + 5) + '" height="' + (h + 26) + '"/></g>'; cs[d[0]].push([p[0], p[1]]);
  });
  var racine = 'M660 250C640 120 720 110 770 140 820 110 900 120 880 250 880 300 870 330 860 380 850 470 830 520 815 520 795 520 800 420 770 400 740 420 745 520 725 520 710 520 690 470 680 380 670 330 660 300 660 250z',
    email = 'M660 250C640 120 720 110 770 140 820 110 900 120 880 250L878 290 846 272C856 190 826 172 770 194 714 172 684 190 694 272L662 290z', pulpe = 'M730 276C730 240 750 234 770 250 790 234 810 240 810 276 812 330 820 420 818 490 800 440 800 366 770 360 740 366 740 440 722 490 720 420 728 330 730 276z';
  function z(id, nom, ca, role, forme, c, r) { return { id: id, nom: nom, ca: ca, role: role, forme: forme, cs: c, r: r }; }
  var zones = [
    z('incisive', 'les incisives', 'ce sont les incisives', 'elles coupent', formes.incisive, cs.incisive, 26), z('canine', 'les canines', 'ce sont les canines', 'elles déchirent', formes.canine, cs.canine, 34),
    z('premolaire', 'les prémolaires', 'ce sont les prémolaires', 'elles écrasent', formes.premolaire, cs.premolaire, 34), z('molaire', 'les molaires', 'ce sont les molaires', 'elles broient', formes.molaire, cs.molaire, 40),
    z('dentine', 'la dentine', 'c’est la dentine', 'l’ivoire, sous l’émail', '<path d="' + racine + '"/>', [[706, 330]], 22), z('email', 'l’émail', 'c’est l’émail', 'la matière la plus dure du corps', '<path d="' + email + '"/>', [[770, 164]], 28), z('pulpe', 'la pulpe', 'c’est la pulpe', 'des nerfs et du sang', '<path d="' + pulpe + '"/>', [[770, 300]], 36)
  ];
  var bas = T.debout() ? 'translate(-485,500)' : '';   // écran debout : la dent coupée passe sous la mâchoire
  if (bas) zones.slice(4).forEach(function (o) { o.forme = '<g transform="' + bas + '">' + o.forme + '</g>'; o.cs = o.cs.map(function (c) { return [c[0] - 485, c[1] + 500]; }); });
  var Q = { incisive: 'Quelles dents coupent la nourriture, comme des ciseaux ?', canine: 'Quelles dents pointues déchirent la viande ? Il y en a deux sur cette mâchoire.', premolaire: 'Quelles dents d’adulte sont juste derrière les canines ?', molaire: 'Quelles grosses dents du fond broient les aliments ?',
    email: 'Dans la dent coupée en deux, où est la couche la plus dure du corps ?', dentine: 'Quelle couche jaune se trouve sous l’émail et forme les racines ?', pulpe: 'Une carie fait mal quand elle arrive près des nerfs. Où sont-ils ?' };
  var arc = 'M97 92' + pts.filter(function (p, n) { return n && n % 20 === 0; }).map(function (p) { return 'L' + p[0].toFixed(0) + ' ' + p[1].toFixed(0); }).join('');
  return { type: 'touche', f: UN, zones: zones, cadre: [0, 10, 570, 1072],
    decor: '<path d="' + arc + 'z" fill="#c9545f"/><path d="M285 240c70 0 96 60 92 130-4 60-40 90-92 90s-88-30-92-90c-4-70 22-130 92-130z" fill="#ef8d93"/>' + trait('M285 270v130', '#d9707a', 6) + trait(arc, '#f7a5ab', 96) + dents +
      '<g transform="' + bas + '"><rect x="596" y="352" width="348" height="226" rx="34" fill="#f7a5ab"/><rect x="610" y="420" width="320" height="146" rx="26" fill="#f6e3c4"/><path d="' + racine + '" fill="#f7dc9c" stroke="#d8b978" stroke-width="4"/><path d="' + email + '" fill="#fff" stroke="#bcd4e2" stroke-width="4"/><path d="' + pulpe + '" fill="#e8636a"/>' + trait('M770 280v66M752 380l-20 80M788 380l20 80', '#ffd84a', 5) + '<text class="chip petit fort" x="770" y="80">Une dent coupée en deux</text></g>' +
      '<text class="chip petit fort" x="285" y="42">Mâchoire d’adulte, vue de dessus</text>',
    etapes: melange(zones).map(function (o) { return { z: o.id, dit: Q[o.id], ok: maj(o.nom) + ' : ' + o.role + '.' }; }) };
}

/* ---------- 6. le trajet du sang ---------- */
function mCirculation(e) {
  var B = '#5b86dd', R = '#e8525a';
  var r = etiquettes([
    ['od', 'oreillette droite', 112, 250, [325, 250], 'L’oreillette droite reçoit le sang bleu, celui qui revient du corps.', 'Le côté droit du cœur est à gauche du dessin, comme sur quelqu’un qui te fait face. Une oreillette est en haut.'],
    ['vd', 'ventricule droit', 112, 390, [325, 372], 'Le ventricule droit envoie le sang vers les poumons.', 'Le côté droit du cœur est à gauche du dessin. Un ventricule est en bas : c’est lui qui pousse.'],
    ['poumons', 'poumons', 660, 60, [446, 76], 'Dans les poumons, le sang prend de l’oxygène.', 'Le sang vient y chercher l’oxygène de l’air.'],
    ['og', 'oreillette gauche', 660, 220, [445, 250], 'L’oreillette gauche reçoit le sang plein d’oxygène.', 'Le côté gauche du cœur est à droite du dessin, en rouge. Une oreillette est en haut.'],
    ['vg', 'ventricule gauche', 660, 372, [445, 372], 'Le ventricule gauche est le plus fort : il pousse le sang dans tout le corps.', 'Le côté gauche du cœur est à droite du dessin, en rouge. Un ventricule est en bas : c’est lui qui pousse.'],
    ['corps', 'tout le corps', 660, 548, [420, 548], 'Tout le corps utilise l’oxygène. Puis le sang revient : c’est un tour complet !', 'Muscles, cerveau, organes : ils reçoivent tous du sang rouge.']
  ], 200, true);
  ranger(r.pieces, [62, 157, 252, 347, 442, 537].map(function (y) { return [882, y]; }));
  var veine = 'M340 510H266Q240 510 240 484V276Q240 250 266 250H300', artP = 'M372 352V130', veineP = 'M446 112V214', aorte = 'M470 344H508Q534 344 534 370V484Q534 510 508 510H430';
  function tuyau(d, c) { return trait(d, '#fff', 32) + trait(d, c, 24) + trait(d, '#fff', 4, ' class="flux"'); }
  return { type: 'glisse', cibles: r.cibles, pieces: r.pieces, pause: 3000,
    decor: D.g('translate(385,86) scale(1.75)', D.O.poumons()) + tuyau(veine, B) + tuyau(aorte, R) +
      '<path d="M385 440C280 400 268 200 340 196 366 194 385 206 385 214 385 206 404 194 430 196 502 200 490 400 385 440z" fill="#c43f4b"/>' +
      '<path d="M296 226q0-14 14-14h54q14 0 14 14v58h-82z" fill="' + B + '"/><path d="M296 294h82v106q-70-28-82-106z" fill="#4a72c6"/><path d="M392 226q0-14 14-14h54q14 0 14 14v58h-82z" fill="' + R + '"/><path d="M392 294h82q-12 78-82 106z" fill="#cf3d47"/>' + trait('M322 280v18M448 280v18', '#fff', 5) +
      tuyau(veineP, R) + tuyau(artP, B) + '<circle cx="385" cy="512" r="56" fill="#fff"/><svg x="337" y="462" width="96" height="100" viewBox="-50 -50 100 100">' + D.OBJ.miniEnfant(e) + '</svg>' + T.plateau(774, 12, 216, 576),
    consigne: 'Suis le sang depuis le numéro 1. En bleu, il a donné son oxygène ; en rouge, il en est plein. Nomme les six étapes.', picto: D.svg(D.O.coeur()) };
}

/* ---------- 7. le sang au microscope ---------- */
function mSang() {
  var places = melange([[420, 112], [560, 104], [318, 204], [462, 222], [600, 206], [716, 236], [272, 326], [402, 340], [548, 336], [690, 356], [350, 446], [484, 466], [624, 464]]);
  var kinds = ['rouge', 'rouge', 'rouge', 'rouge', 'rouge', 'rouge', 'blanc', 'blanc', 'plaquette', 'plaquette', 'microbe', 'plasma', 'plasma'], cs = {}, h = '', formes = {};
  kinds.forEach(function (k, i) {
    var p = places[i], t = 'translate(' + p[0] + ',' + p[1] + ') rotate(' + Math.round(Math.random() * 60 - 30) + ')'; (cs[k] = cs[k] || []).push(p);
    formes[k] = (formes[k] || '') + '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="' + (k === 'blanc' ? 54 : 46) + '"/>';
    if (k === 'rouge') h += D.g(t, '<ellipse rx="44" ry="38" fill="#e8525a"/><ellipse rx="23" ry="17" fill="#c93f49"/>' + trait('M-30-14q10-14 26-16', '#ff9a9a', 6));
    if (k === 'blanc') h += D.g(t, '<path d="M-2-52c20-6 32 8 40 18s16 24 8 38-10 34-30 40-34 12-48-2-26-24-22-44 4-28 20-38 18-8 32-12z" fill="#fff" stroke="#c9bfe6" stroke-width="4"/><path d="M-18-16c10-14 24-6 22 6 16-4 22 14 8 22-10 6-14-2-20 4s-22 0-18-12 0-10 8-20z" fill="#9a6fe0"/>');
    if (k === 'plaquette') h += D.g(t, [[-18, -8], [12, -20], [2, 8], [24, 12], [-14, 24]].map(function (q) { return '<path transform="translate(' + q + ')" d="M-10-3l7-7 11 2 3 9-8 8-11-2z" fill="#f2b84b" stroke="#c98a1a" stroke-width="2.5"/>'; }).join(''));
    if (k === 'microbe') h += D.g(t, trait('M0-34V34M-34 0H34M-24-24L24 24M24-24L-24 24', '#4d9a3b', 6) + '<circle r="23" fill="#7cc35a"/><circle cx="-8" cy="-4" r="4" fill="#3b2a4f"/><circle cx="8" cy="-4" r="4" fill="#3b2a4f"/>' + trait('M-8 9q8-7 16 0', '#3b2a4f', 3));
  });
  function z(id, nom, ca, role, r) { return { id: id, nom: nom, ca: ca, role: role, forme: formes[id], cs: cs[id], r: r }; }
  var zones = [z('plasma', 'le plasma', 'c’est le plasma', 'le liquide qui porte tout', 44), z('rouge', 'un globule rouge', 'c’est un globule rouge', 'il transporte l’oxygène', 48), z('blanc', 'un globule blanc', 'c’est un globule blanc', 'il attaque les microbes', 56), z('plaquette', 'les plaquettes', 'ce sont des plaquettes', 'elles bouchent les coupures', 44), z('microbe', 'le microbe', 'c’est un microbe', 'un intrus à chasser', 40)];
  zones[0].forme = '<circle cx="500" cy="300" r="280"/>';
  var Q = { rouge: 'Qui transporte l’oxygène, et donne sa couleur au sang ?', blanc: 'Qui défend le corps en avalant les microbes ?', plaquette: 'Tu t’es coupé le doigt. Qui bouche le trou et forme la croûte ?', plasma: 'Quel liquide jaune pâle porte tout le reste ? Touche-le, entre les cellules.', microbe: 'Un seul ne devrait pas être là. Trouve l’intrus !' };
  return { type: 'touche', f: UN, zones: zones, cadre: [196, 0, 640, 612],
    decor: trait('M706 506L800 590', '#3b2a4f', 44) + '<circle cx="500" cy="300" r="288" fill="#fdeebd" stroke="#3b2a4f" stroke-width="14"/><circle cx="500" cy="300" r="276" fill="none" stroke="#fff" stroke-width="6" opacity=".7"/>' + h,
    etapes: melange(zones).map(function (o) { return { z: o.id, dit: Q[o.id], ok: maj(o.nom) + ' : ' + o.role + '.' }; }) };
}

/* ---------- 8. les grands systèmes ---------- */
var ICI = {
  trachee: function () { var a = '', y; for (y = -38; y < 6; y += 10) a += trait('M-11 ' + y + 'h22', '#fff', 5); return trait('M0-40V10M0 8L-22 36M0 8L22 36', '#7cc0dc', 26) + trait('M0-40V10M0 8L-22 36M0 8L22 36', '#a8dcef', 19) + a; },
  diaphragme: function () { return '<path d="M-44 24C-40-16-22-28-2-20 20-30 40-14 44 24 30 8 14 4 0 8S-30 10-44 24z" fill="#d9525a"/>' + trait('M-30 6C-22-8-14-12-4-10M10-10C22-12 30-2 34 8', '#f59a9b', 4) + trait('M0-42v12m-7-6l7 7 7-7', '#3b2a4f', 4); },
  artere: function () { return trait('M-38 26C-14 20-8-6 8-14S30-34 34-40M4-10C16 0 22 14 36 18', '#b8323c', 24) + trait('M-38 26C-14 20-8-6 8-14S30-34 34-40M4-10C16 0 22 14 36 18', '#e8525a', 16); },
  veine: function () { return trait('M-38-26C-14-20-8 6 8 14S30 34 34 40M4 10C16 0 22-14 36-18', '#3f66b8', 24) + trait('M-38-26C-14-20-8 6 8 14S30 34 34 40M4 10C16 0 22-14 36-18', '#6f9af0', 16); },
  foie: function () { return '<path d="M-44 4C-46-26-20-32 4-28 26-26 44-20 44-10 40 2 18 6 6 16-6 30-40 40-44 4z" fill="#a5483f"/><path d="M-34-4C-32-18-18-22-4-20" fill="none" stroke="#cf7a6c" stroke-width="5" stroke-linecap="round"/><path d="M4 14c10-2 14 6 10 14s-12 6-12-2z" fill="#8fbf4a"/>'; },
  moelle: function () { var b = '', y; for (y = -36; y <= 30; y += 16) b += '<rect x="-20" y="' + y + '" width="40" height="11" rx="5" fill="#fffaf0" stroke="#bfae98" stroke-width="3"/>'; return b + trait('M0-46V44', '#f2c12e', 10) + trait('M0-22L26-14M0-6L-26 2M0 10L26 18M0 26L-26 34', '#f2c12e', 4); },
  nerf: function () { return trait('M-40 30C-20 24-16-4 0-8S26-26 40-32M0-8C12 2 18 16 36 20M-18 14C-14 24-6 32 6 38', '#d79e10', 11) + trait('M-40 30C-20 24-16-4 0-8S26-26 40-32M0-8C12 2 18 16 36 20M-18 14C-14 24-6 32 6 38', '#ffd84a', 6); }
};
var ORGANES = { poumons: ['les poumons', 'air'], trachee: ['la trachée', 'air'], diaphragme: ['le diaphragme', 'air'], coeur: ['le cœur', 'sang'], artere: ['l’artère', 'sang'], veine: ['la veine', 'sang'],
  estomac: ['l’estomac', 'repas'], intestins: ['les intestins', 'repas'], foie: ['le foie', 'repas'], cerveau: ['le cerveau', 'ordre'], moelle: ['la moelle épinière', 'ordre'], nerf: ['le nerf', 'ordre'] };
var ROLES = { poumons: 'Ils font passer l’oxygène de l’air dans le sang.', trachee: 'Ce tuyau conduit l’air de la gorge aux poumons.', diaphragme: 'Ce muscle, sous les poumons, descend pour faire entrer l’air.', coeur: 'Cette pompe pousse le sang partout.', artere: 'Elle emporte le sang loin du cœur.', veine: 'Elle ramène le sang vers le cœur.',
  estomac: 'Il brasse les aliments et en fait une bouillie.', intestins: 'Les nutriments y passent dans le sang.', foie: 'Il fabrique la bile, qui aide à digérer les graisses.', cerveau: 'Il pense, décide et envoie les ordres.', moelle: 'Ce gros câble de nerfs descend dans le dos.', nerf: 'Il porte les messages, comme un fil électrique.' };
function mSystemes() {
  var fam = [['air', 'Respirer', '#6fb7ff'], ['sang', 'Faire circuler', '#ff7f86'], ['repas', 'Digérer', '#ffb45a'], ['ordre', 'Commander', '#ffd23f']], q4 = T.quatre();
  var choix = fam.reduce(function (l, f) { return l.concat(melange(Object.keys(ORGANES).filter(function (k) { return ORGANES[k][1] === f[0]; })).slice(0, 2)); }, []);
  return { type: 'glisse', noms: true, pause: 2400, cadre: q4.cadre,
    decor: fam.map(function (x, i) { return '<g transform="translate(' + q4.xs[i] + ',' + q4.ys[i] + ')"><rect x="-112" y="-128" width="224" height="232" rx="34" fill="#fff" stroke="' + x[2] + '" stroke-width="8"/><path d="M-112-70v-24a34 34 0 0 1 34-34h156a34 34 0 0 1 34 34v24z" fill="' + x[2] + '"/><text class="chip" y="-90">' + x[1] + '</text></g>'; }).join('') + q4.plateau,
    cibles: fam.map(function (x, i) { return { type: x[0], x: q4.xs[i], y: q4.ys[i] + 22, r: 108, cap: 2, places: [[q4.xs[i] - 52, q4.ys[i] + 28], [q4.xs[i] + 52, q4.ys[i] + 28]], ef: .98 }; }),
    pieces: ranger(choix.map(function (n) { var o = ORGANES[n]; return { type: o[1], nom: o[0], svg: (ICI[n] || D.O[n])(), e: 1.15, ok: maj(o[0]) + '. ' + ROLES[n], aide: maj(o[0]) + ' ? ' + ROLES[n], ny: 72, bh: 60 }; }), q4.places),
    consigne: 'Le corps est une équipe de quatre systèmes. À quoi sert chaque organe ? Range-le avec les siens.', picto: D.svg(ICI.moelle()) };
}

/* ---------- 9 et 10. des problèmes tirés au hasard, et un pavé de chiffres ----------
   problème : { type, q (la question), rep, unite, icone, donnees [[valeur, ce que c'est]…], aides [deux indices], expl } */
var PB = {
  pouls: function () { var s = auHasard([10, 15, 20]), k = 60 / s, n = auHasard({ 10: [12, 13, 14, 15], 15: [18, 19, 21, 22], 20: [24, 26, 27, 31] }[s]), e = auHasard(E);
    return { q: 'En ' + s + ' secondes, ' + e.nom + ' compte ' + n + ' battements à son poignet. Combien de battements en une minute ?', rep: n * k, unite: 'battements', icone: D.O.coeur(true), donnees: [[s + ' s', 'temps compté'], [n, 'battements comptés'], ['1 min', '= 60 secondes']],
      aides: ['Dans une minute, combien de fois y a-t‑il ' + s + ' secondes ?', '60 secondes, c’est ' + k + ' fois ' + s + ' secondes. Calcule ' + k + ' × ' + n + '.'], expl: k + ' × ' + n + ' = ' + n * k + ' battements par minute.' }; },
  souffle: function () { var n = auHasard([14, 16, 18, 22]), m = auHasard([2, 3, 5]);
    return { q: 'Au repos, un adulte respire ' + n + ' fois par minute, avec un demi-litre d’air à chaque fois. Combien de litres en ' + m + ' minutes ?', rep: n * m / 2, unite: 'litres', icone: D.O.poumons(), donnees: [[n + ' fois', 'par minute'], ['0,5 L', 'à chaque souffle'], [m + ' min', 'durée']],
      aides: ['Commence par une seule minute : ' + n + ' demi-litres, cela fait combien de litres ?', 'En une minute : ' + n / 2 + ' litres. Calcule ' + n / 2 + ' × ' + m + '.'], expl: n + ' demi-litres = ' + n / 2 + ' litres, et ' + n / 2 + ' × ' + m + ' = ' + n * m / 2 + ' litres.' }; },
  debit: function () { var c = auHasard([[60, 50], [80, 50], [60, 100], [70, 100], [80, 100], [70, 200], [80, 150]]), v = c[0] * c[1] / 1000;
    return { q: 'Le cœur envoie ' + c[0] + ' mL de sang à chaque battement. Combien de litres envoie-t‑il en ' + c[1] + ' battements ?', rep: v, unite: 'litres', icone: D.O.coeur(true), donnees: [[c[0] + ' mL', 'à chaque battement'], [c[1], 'battements'], ['1 L', '= 1 000 mL']],
      aides: ['Calcule d’abord en millilitres : ' + c[0] + ' × ' + c[1] + '.', c[0] * c[1] / 1000 + ' 000 mL : combien de fois 1 000 mL ?'], expl: c[0] + ' × ' + c[1] + ' = ' + v + ' 000 mL, donc ' + v + ' litres.' }; },
  heure: function () { var n = auHasard([60, 70, 80, 90]), h = auHasard([1, 2]);
    return { q: 'Un cœur bat ' + n + ' fois par minute. Combien de fois bat-il en ' + (h === 1 ? 'une heure ?' : 'deux heures ?'), rep: n * 60 * h, unite: 'battements', icone: D.O.coeur(true), donnees: [[n + ' fois', 'par minute'], [h + ' h', 'durée'], ['1 h', '= 60 minutes']],
      aides: ['Une heure, c’est 60 minutes.' + (h > 1 ? ' Et deux heures ?' : ''), 'Calcule ' + n + ' × ' + 60 * h + '.'], expl: n + ' × ' + 60 * h + ' = ' + mil(n * 60 * h) + ' battements.' }; },
  eau: function () { var n = auHasard([30, 35, 40, 45, 50, 60]);
    return { q: 'Environ 60 % du corps est fait d’eau. Combien de kilos d’eau y a-t‑il dans une personne de ' + n + ' kg ?', rep: n * 6 / 10, unite: 'kg', icone: D.OBJ.eau(), donnees: [[n + ' kg', 'la personne'], ['60 %', 'd’eau']],
      aides: ['60 %, c’est 6 fois 10 %. Combien font 10 % de ' + n + ' ?', '10 % de ' + n + ', c’est ' + String(n / 10).replace('.', ',') + '. Multiplie par 6.'], expl: '6 × ' + String(n / 10).replace('.', ',') + ' = ' + n * 6 / 10 + ' kg d’eau.' }; },
  sucre: function () { var n = auHasard([1, 2, 3, 4]);
    return { q: 'Une canette de soda contient 35 g de sucre. Un morceau pèse 5 g. Combien de morceaux dans ' + (n === 1 ? 'une canette ?' : n + ' canettes ?'), rep: 7 * n, unite: 'morceaux', icone: D.OBJ.soda(), donnees: [['35 g', 'dans une canette'], ['5 g', 'un morceau'], [n, n > 1 ? 'canettes' : 'canette']],
      aides: ['Combien de fois 5 g dans 35 g ?', 'Une canette contient 35 ÷ 5 = 7 morceaux. Il y a ' + n + (n > 1 ? ' canettes.' : ' canette.')], expl: '35 ÷ 5 = 7' + (n > 1 ? ', et 7 × ' + n + ' = ' + 7 * n : '') + ' morceaux.' }; },
  sommeil: function () { var a = auHasard([[20, 30], [21, 0], [20, 15], [20, 45], [21, 15]]), b = auHasard([[6, 45], [7, 0], [7, 15], [6, 30]]), t = b[0] * 60 + b[1] + 1440 - a[0] * 60 - a[1], e = auHasard(E), f = function (x) { return x[0] + ' h' + (x[1] ? ' ' + x[1] : ''); }, h = Math.floor(t / 60), m = t % 60;
    return { q: e.nom + ' s’endort à ' + f(a) + ' et se réveille à ' + f(b) + '. Combien de minutes dure sa nuit ?', rep: t, unite: 'minutes', icone: D.OBJ.lune(), donnees: [[f(a), 'au coucher'], [f(b), 'au réveil'], ['1 h', '= 60 minutes']],
      aides: ['Va d’abord jusqu’à minuit, puis de minuit au réveil.', 'La nuit dure ' + h + ' h' + (m ? ' ' + m + ' min' : '') + '. Transforme les heures : ' + h + ' × 60' + (m ? ', puis ajoute ' + m : '') + '.'], expl: h + ' × 60' + (m ? ' + ' + m : '') + ' = ' + t + ' minutes.' }; },
  oeil: function () { var n = auHasard([10, 12, 15]), h = auHasard([10, 12, 14]);
    return { q: 'Tes yeux clignent environ ' + n + ' fois par minute. Combien de clignements pendant une journée de ' + h + ' heures éveillé ?', rep: n * 60 * h, unite: 'clignements', icone: D.SENS.oeil(), donnees: [[n + ' fois', 'par minute'], [h + ' h', 'sans dormir'], ['1 h', '= 60 minutes']],
      aides: ['Combien de clignements en une heure ? Calcule ' + n + ' × 60.', 'En une heure : ' + n * 60 + '. Multiplie par ' + h + '.'], expl: n + ' × 60 = ' + n * 60 + ', et ' + n * 60 + ' × ' + h + ' = ' + mil(n * 60 * h) + ' clignements.' }; }
};
PB.cheveux = function () { var a = auHasard([6, 8, 10, 12]), g = auHasard([14, 18, 22, 26, 30]), e = auHasard(E);
  return { q: 'Les cheveux poussent d’environ 1 cm par mois. Ceux de ' + e.nom + ' mesurent ' + a + ' cm. Dans combien de mois mesureront-ils ' + (a + g) + ' cm ?', rep: g, unite: 'mois', icone: D.OBJ.miniTete(e), donnees: [[a + ' cm', 'aujourd’hui'], [(a + g) + ' cm', 'plus tard'], ['1 cm', 'par mois']],
    aides: ['Combien de centimètres doivent-ils encore pousser ?', 'Il manque ' + (a + g) + ' − ' + a + ' centimètres, à 1 cm par mois.'], expl: (a + g) + ' − ' + a + ' = ' + g + ' cm, donc ' + g + ' mois.' }; };
function couper(t, n) { var l = [''], i = 0; t.split(' ').forEach(function (m) { if (l[i] && (l[i] + ' ' + m).length > n) l[++i] = ''; l[i] += (l[i] ? ' ' : '') + m; }); return l; }
function moteurCalcul(m, fin) {
  var liste = m.types.map(function (t) { var p = PB[t](); p.type = t; return p; }), i = 0, err = 0, saisie = '', bloque = false, P;
  var NOMS = ['7', '8', '9', '4', '5', '6', '1', '2', '3', 'eff', '0', 'ok'], pos = {}, bas = T.debout(), dx = bas ? -506 : 0, dy = bas ? 536 : 0;   // écran debout : la question est déjà dans la consigne, le pavé passe sous les nombres
  var touches = NOMS.map(function (n, j) { var x = 700 + (j % 3) * 118, y = 176 + Math.floor(j / 3) * 114; pos[n] = [x + dx, y + dy];
    return '<g class="tch t-' + n + '" data-t="' + n + '" transform="translate(' + x + ',' + y + ')"><g><rect x="-54" y="-51" width="108" height="102" rx="26"/>' + (n === 'eff' ? trait('M22-16H-10L-26 0-10 16H22zM-2-6L12 6M12-6L-2 6', '#fff', 5) : '<text y="14">' + (n === 'ok' ? 'OK' : n) + '</text>') + '</g></g>'; }).join('');
  T.monter('<rect class="plateau" x="14" y="' + (bas ? 236 : 10) + '" width="596" height="' + (bas ? 304 : 580) + '" rx="40"/><g id="g-pb"></g><g transform="translate(' + dx + ',' + dy + ')"><rect class="ecran-calc" x="646" y="14" width="344" height="92" rx="28"/><text id="saisie" x="800" y="78"></text><text id="unite" x="818" y="70"></text>' + touches + '</g>', [0, 228, 624, 902]);
  T.etapes(liste.length);
  function ecrire() { var s = T.$('#saisie'), u = T.$('#unite'), t = saisie.replace(/\B(?=(\d{3})+$)/g, ' ') || '?'; s.textContent = t; s.classList.toggle('vide', !saisie); u.textContent = P.unite; }
  function demander() {
    P = liste[i]; err = 0; saisie = ''; bloque = false;
    var l = couper(window.Langues && Langues.t ? Langues.t(P.q) : P.q, 44), y0 = 62;      // traduite entière, puis coupée en lignes
    T.$('#g-pb').innerHTML = (bas ? [] : l).map(function (t, j) { return '<text class="pb-q" translate="no" x="312" y="' + (y0 + j * 34) + '">' + t + '</text>'; }).join('') +
      D.g('translate(152,392) scale(2.1)', P.icone) + P.donnees.map(function (d, j) { var y = 392 + (j - (P.donnees.length - 1) / 2) * 100; return '<g transform="translate(436,' + y + ')"><rect x="-146" y="-43" width="292" height="86" rx="24" fill="#fff"/><text class="pb-v" y="-2">' + d[0] + '</text><text class="pb-n" y="27">' + d[1] + '</text></g>'; }).join('');
    ecrire(); T.consigne(P.q, D.svg(P.icone));
  }
  function taper(t) {
    if (bloque) return;
    if (t === 'eff') { saisie = saisie.slice(0, -1); T.sons.prend(); ecrire(); return; }
    if (t !== 'ok') { if (saisie.length < 6) saisie = saisie === '0' ? t : saisie + t; T.sons.prend(); ecrire(); return; }
    if (!saisie) return;
    if (+saisie === P.rep) {
      bloque = true; T.sons.pose(); T.etincelles(818 + dx, 60 + dy, 12); T.etapeFaite(i); T.dire('Oui ! ' + P.expl); T.montrer('Oui ! ' + P.expl); i++;
      T.apres(3000, i < liste.length ? demander : fin);
    } else {
      err++; T.sons.oups(); saisie = ''; ecrire(); var a = err === 1 ? P.aides[0] : err === 2 ? P.aides[1] : 'Regarde : ' + P.expl + ' Écris la réponse.';
      T.dire(a); T.montrer(a);
    }
  }
  T.scene.onpointerdown = function (ev) { var g = ev.target.closest('.tch'); if (!g) return; g.classList.remove('bas'); void g.getBoundingClientRect(); g.classList.add('bas'); taper(g.dataset.t); };
  function clavier(ev) { if (ev.target.closest && ev.target.closest('button, a') && ev.key === 'Enter') return; if (/^\d$/.test(ev.key)) taper(ev.key); else if (ev.key === 'Backspace') taper('eff'); else if (ev.key === 'Enter') taper('ok'); }
  document.addEventListener('keydown', clavier); T.adieu(function () { document.removeEventListener('keydown', clavier); });
  T.sonde(function () { return { type: 'calcul', bloque: bloque, reste: liste.length - i, rep: P.rep, probleme: P.type, touches: pos }; });
  demander();
}

var k = function (c, s) { return D.g('scale(' + (s || 1) + ')', c); };
return {
  PB: PB, moteurCalcul: moteurCalcul, titres: ['Os, muscles et nerfs', 'Le sang et les grands systèmes'],
  missions: [
    { e: 1, titre: 'Les noms savants des os', icone: D.OBJ.osCroises(), savoir: 'Tes os sont vivants : un os cassé fabrique de l’os neuf et se répare tout seul en quelques semaines.', creer: mOs },
    { e: 3, titre: 'Les muscles du bras', icone: k('<path d="M-42 14C-26-34 26-36 42 6 16 24-20 26-42 14z" fill="#e8636a"/>' + trait('M-28 6C-14-16 14-18 28 2M-18 10C-6-4 10-4 20 8', '#f59a9b', 4)), savoir: 'Un muscle sait tirer, jamais pousser. C’est pour cela que les muscles travaillent par deux.', creer: mMuscles },
    { e: 0, titre: 'Plus vite que la pensée', icone: ICI.nerf(), savoir: 'Dans un réflexe, la moelle épinière répond toute seule. Le cerveau n’est prévenu qu’ensuite : c’est là que tu as mal !', creer: function () { return mReflexe(E[0]); } },
    { e: 2, titre: 'L’œil coupé en deux', icone: k(D.SENS.oeil()), savoir: 'Sur la rétine, l’image est à l’envers. C’est ton cerveau qui la remet à l’endroit !', creer: mOeil },
    { e: 1, titre: 'À chaque dent son travail', icone: k('<path d="M-30-14C-34-42-8-40 0-30 8-40 34-42 30-14 28 6 24 40 14 40 6 40 8 14 0 12-8 14-6 40-14 40-24 40-28 6-30-14z" fill="#fff" stroke="#bcd4e2" stroke-width="4"/>'), savoir: 'On a 20 dents de lait, puis jusqu’à 32 dents d’adulte. Celles-là ne repoussent pas : brosse-les bien !', creer: mDents },
    { e: 2, titre: 'Le grand tour du sang', icone: k(D.O.coeur(), .95), savoir: 'Au repos, le sang fait le tour complet du corps en une minute environ.', creer: function () { return mCirculation(E[2]); } },
    { e: 3, titre: 'Le sang au microscope', icone: k('<circle cx="-14" cy="-10" r="24" fill="#e8525a"/><circle cx="-14" cy="-10" r="11" fill="#c93f49"/><circle cx="20" cy="18" r="22" fill="#fff" stroke="#c9bfe6" stroke-width="4"/><circle cx="20" cy="18" r="9" fill="#9a6fe0"/>'), savoir: 'Une seule goutte de sang contient des millions de globules rouges.', creer: mSang },
    { e: 0, titre: 'Quatre équipes d’organes', icone: ICI.moelle(), savoir: 'Aucun système ne travaille seul : sans le sang, ni l’air ni les repas n’arriveraient jusqu’aux muscles.', creer: mSystemes },
    { e: 2, titre: 'Le cœur et le souffle en calculs', icone: k(D.O.coeur(true), .9), savoir: 'Ton cœur bat environ cent mille fois par jour.', creer: function () { return { type: 'calcul', types: ['pouls', auHasard(['souffle', 'debit']), 'heure'] }; } },
    { e: 1, titre: 'Mon corps en chiffres', icone: k(D.OBJ.lune()), savoir: 'Un enfant de ton âge a besoin de 9 à 11 heures de sommeil par nuit.', creer: function () { return { type: 'calcul', types: [auHasard(['sucre', 'cheveux']), 'eau', auHasard(['sommeil', 'oeil'])] }; } }
  ]
};
};
