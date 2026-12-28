// Le chemin de l'école — les missions. Règles françaises (Code de la route, Sécurité routière) :
//  · piéton : trottoir, passage piéton obligatoire s'il y en a un à moins de 50 m, bonhomme vert, regarder gauche-droite-gauche ;
//  · en voiture : à l'arrière jusqu'à 10 ans, dans un siège adapté, ceinture attachée ; on descend côté trottoir ;
//  · panneaux : rond bordé de rouge = interdiction, triangle = danger, rond bleu = obligation, carré bleu = indication ;
//  · vélo : casque obligatoire avant 12 ans, sonnette, freins, feux et catadioptres, bras tendu avant de tourner,
//    trottoir permis avant 8 ans (au pas), ni écouteurs ni téléphone ;
//  · urgences : 15 SAMU, 18 pompiers, 112 partout en Europe (17 police).
(function () {
'use strict';
var D = Dessins, I = D.IMG, Mo = Monde, C = Mo.C, Z = Mo.Z, PI = Math.PI;
function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }

/* ───── les personnages ───── */
function noa(x, y) { return { x: x, y: y, ech: 1.35, manteau: '#f5b93a', pantalon: '#3b4a6b', peau: '#f6d3b3', cheveux: '#6b4423', bonnet: '#3d8fd1', sac: '#e2533b', halo: 'rgba(255,255,255,.95)', dx: 1, dy: 0, ph: 0 }; }
function papa(x, y) { return { x: x, y: y, ech: 1.6, manteau: '#4fa866', pantalon: '#5a4634', peau: '#e9b98f', cheveux: '#3a2a20', dx: 1, dy: 0, ph: 0 }; }
function duo(M, nx, ny, px, py, lies) {
  var n = M.noa = noa(nx, ny), p = M.papa = papa(px, py); M.lies = !!lies; Mo.acteurs.push(p, n);
  Mo.dessus.push(function (g) {
    if (!M.lies) return; var s = p.x >= n.x ? 1 : -1;
    g.strokeStyle = '#3d8f55'; g.lineWidth = 3; g.lineCap = 'round'; g.beginPath(); g.moveTo(p.x - s * 8, p.y - 19); g.lineTo((p.x + n.x) / 2, (p.y + n.y) / 2 - 13); g.stroke();
    g.strokeStyle = '#e0a52c'; g.beginPath(); g.moveTo(n.x + s * 6.5, n.y - 15); g.lineTo((p.x + n.x) / 2, (p.y + n.y) / 2 - 13); g.stroke(); g.lineCap = 'butt';
    g.fillStyle = '#f6d3b3'; Mo.disque(g, (p.x + n.x) / 2, (p.y + n.y) / 2 - 13, 2.6);
  });
}
function ensemble(M, pn, pp, vit) { return Promise.all([M.marche(M.noa, pn, vit), M.marche(M.papa, pp, vit)]); }
function face(a, dx, dy) { a.dx = dx; a.dy = dy; }
async function donnerMain(M, phrase) {
  M.dire(phrase);
  await M.cibles([{ x: M.papa.x, y: M.papa.y - 20, r: 24, ok: true, nom: 'Papa' }]);
  M.lies = true; M.sons.oui();
}
// à 7 ans, Noa n'est jamais seul sur la route : Papa marche à côté de lui (le plan)…
function accompagner(M, n, dx, dy) {
  var p = papa(n.x + dx, n.y + dy); p.ech = n.ech * 1.2; Mo.acteurs.push(p);
  M.suivre(function () { p.x = n.x + dx; p.y = n.y + dy; p.dx = n.dx; p.dy = n.dy; p.ph = n.ph; p.bouge = n.bouge; return Mo.acteurs.indexOf(p) < 0; }).catch(function () {});
  return p;
}
// … ou roule juste derrière lui, dans sa trace, à « ecart » de distance ; les voitures le voient lui aussi (o.vu)
function escorte(M, v, ecart) {
  var p = { genre: 'velo', x: v.x - Math.cos(v.a) * ecart, y: v.y - Math.sin(v.a) * ecart, a: v.a, coul: '#3d8fd1', habit: '#4fa866', casque: '#f4f7fa', sansDecalage: true, ech: 1.8, phares: false, bras: 0 };
  var trace = [[p.x, p.y], [v.x, v.y]], o = { p: p, vu: { x: p.x, y: p.y, r: 9 } }; Mo.acteurs.push(p);
  M.suivre(function () {
    var f = trace[trace.length - 1]; if (Math.hypot(v.x - f[0], v.y - f[1]) > 1) trace.push([v.x, v.y]);
    var x = v.x, y = v.y, reste = ecart, k = trace.length - 1;
    for (; k >= 0; k--) { var d = Math.hypot(trace[k][0] - x, trace[k][1] - y); if (d >= reste) { x += (trace[k][0] - x) * reste / d; y += (trace[k][1] - y) * reste / d; break; } reste -= d; x = trace[k][0]; y = trace[k][1]; }
    if (k > 1) trace.splice(0, k - 1);
    var ex = x - p.x, ey = y - p.y; if (Math.hypot(ex, ey) > .05) { var da = Math.atan2(ey, ex) - p.a; p.a += Math.atan2(Math.sin(da), Math.cos(da)) * .3; }
    p.x = x; p.y = y; o.vu.x = x; o.vu.y = y; p.bras = v.bras; return false;
  }).catch(function () {});
  return o;
}
function sauter(M, a, duree) { var t = 0; return M.suivre(function (dt) { t += dt; a.saut = Math.abs(Math.sin(t * 9)) * 7; if (t > (duree || 1.2)) { a.saut = 0; return true; } }); }
// le feu piéton montré en grand, tenu à jour
function grandFeu(M, z) {
  var vu = null, fini = false; M.hud(D.feuPieton(Mo.bonhomme(z)));
  M.suivre(function () { if (fini) return true; var v = Mo.bonhomme(z); if (v !== vu) { vu = v; M.hud(D.feuPieton(v)); } }, true).catch(function () {});
  return function () { fini = true; M.hud(''); };
}
async function passerAuFeu(M, z, rouge) {
  for (;;) { await M.bouton({ img: I.marche, label: 'Traverser' }); if (Mo.bonhomme(z)) break; await M.erreur(rouge); }
  z.joueur = true;
}
async function passerSansFeu(M, z) {
  z.att++;
  for (;;) { await M.bouton({ img: I.marche, label: 'Traverser' }); if (Mo.zebraDegage(z, 130)) break; await M.erreur(M.quatre ? 'Attends ! Une voiture arrive encore. On traverse quand elle est arrêtée.' : 'Attends ! Un véhicule roule encore vers le passage. On s’engage quand il est arrêté ou que la route est libre.'); }
  z.att--; z.joueur = true;
}

/* ══════════════════════════ 4 ans ══════════════════════════ */

var QUATRE = [
{ id: 'trottoir', titre: 'La main et le trottoir', img: I.main, bravo: 'Bien marché !', regle: 'On donne la main, on marche sur le trottoir, du côté des maisons.',
  jouer: async function (M) {
    duo(M, 616, 1034, 640, 1020);
    await M.cadre({ x: 500, y: 900, w: 560, h: 220 });
    await donnerMain(M, 'Noa part à l’école avec Papa. Touche Papa pour lui donner la main.');
    M.dire('Où marche-t-on ? Touche le bon endroit.');
    await M.cibles([{ x: 700, y: 1026, r: 20, ok: true, nom: 'Le trottoir' }, { x: 860, y: 980, r: 26, nom: 'La route', non: 'Stop ! Ici, c’est la route : les voitures roulent ici. Nous, on marche sur le trottoir.' }]);
    M.sons.oui(); M.dire('De quel côté marche Noa : près des maisons, ou près de la route ?');
    await M.choix([{ img: I.maisons, texte: 'Près des maisons', ok: true }, { img: I.bordRoute, texte: 'Près de la route', non: 'Près de la route, c’est la place de Papa. Noa marche du côté des maisons, loin des voitures.' }]);
    M.dire('En route ! Appuie sur le bouton rouge pour s’arrêter avant le bord du trottoir.');
    await ensemble(M, [[900, 1034]], [[912, 1020]], 44);
    var presse = false; M.bouton({ img: I.stopMain, label: 'Stop', classe: 'rouge' }).then(function () { presse = true; }, function () {});
    var n = M.noa, p = M.papa; n.bouge = p.bouge = true;
    await M.suivre(function (dt) { n.x += 14 * dt; p.x = n.x + 12; n.ph += dt * 8; p.ph = n.ph; return presse || n.x >= 984; });
    n.bouge = p.bouge = false; M.retirerBoutons();
    if (presse) { M.sons.oui(); M.dire('Bravo ! On s’arrête toujours avant le bord du trottoir.'); }
    else { M.fautes++; M.sons.stop(); M.dire('Papa dit stop ! On s’arrête toujours avant le bord du trottoir.'); }
    await M.attendre(M.quatre ? 3 : 2);
  } },

{ id: 'bonhomme', titre: 'Le bonhomme vert', img: I.bonhomme, bravo: 'Bien traversé !', regle: 'Bonhomme rouge : j’attends. Bonhomme vert : je regarde si les voitures sont arrêtées, puis je traverse avec un grand, sans courir.',
  jouer: async function (M) {
    var z = C[1][1].zeb.S; duo(M, 984, 1034, 996, 1020, true);
    await M.cadre({ x: 890, y: 930, w: 310, h: 170 });
    M.dire('Regarde les deux bonshommes. Lequel dit : on peut traverser ?');
    await M.choix([{ img: D.bonhommeSeul(false), label: 'Le bonhomme rouge', non: 'Le bonhomme rouge dit : stop ! On attend sur le trottoir.' }, { img: D.bonhommeSeul(true), label: 'Le bonhomme vert', ok: true }]);
    M.sons.oui(); var fin = grandFeu(M, z);
    M.dire('Attends le bonhomme vert. Regarde bien, puis appuie.');
    await passerAuFeu(M, z, 'Le bonhomme est rouge. On attend sur le trottoir, sans bouger.');
    M.dire('On traverse en marchant, sans courir.');
    await ensemble(M, [[1092, 1034]], [[1104, 1020]], 40); z.joueur = false; fin(); M.sons.oui();
    M.cadre({ x: 1040, y: 900, w: 380, h: 200 });
    await ensemble(M, [[1290, 1034]], [[1302, 1020]], 46);
  } },

{ id: 'gdg', titre: 'Gauche, droite, gauche', img: I.yeux, bravo: 'Noa est à l’école !', regle: 'Je traverse toujours avec un grand. Avant, on regarde à gauche, à droite, et encore à gauche.',
  jouer: async function (M) {
    var z = Z.ecole; duo(M, 1240, 1034, 1252, 1020, true);
    await M.cadre({ x: 1120, y: 880, w: 440, h: 190 });
    M.dire('L’école est en face. Où traverse-t-on ? Touche le bon endroit.');
    await M.cibles([{ x: 1340, y: 980, r: 30, ok: true, nom: 'Le passage piéton' }, { x: 1200, y: 980, r: 26, nom: 'La route, sans passage', non: 'Pas ici ! On traverse sur le passage piéton, là où il y a les bandes blanches.' }]);
    await ensemble(M, [[1348, 1034], [1348, 1022]], [[1334, 1020], [1334, 1022]], 44); face(M.noa, 0, -1); face(M.papa, 0, -1);
    M.dire('On s’arrête. Regarde à gauche, à droite, puis encore à gauche. Touche les flèches.');
    await M.regarder(M.noa, 980);
    M.dire('Les voitures sont arrêtées ? Alors appuie pour traverser.');
    await passerSansFeu(M, z);
    M.dire('On traverse en marchant, bien droit.');
    await ensemble(M, [[1348, 938]], [[1334, 938]], 40); z.joueur = false; M.sons.oui();
    await ensemble(M, [[1344, 918]], [[1328, 922]], 36);
    await sauter(M, M.noa);
  } },

{ id: 'voiture', titre: 'En voiture', img: I.ceinture, bravo: 'Bien attaché !', regle: 'En voiture, je m’assois à l’arrière, dans mon siège, et j’attache ma ceinture.',
  jouer: async function (M) {
    await M.cadre({ x: 440, y: 860, w: 500, h: 300 });
    M.dire('Noa va chez Mamie en voiture. Où s’assoit Noa ? Touche sa place.');
    var auto = '<path d="M70 44Q70 14 120 14t50 30V300q0 22-50 22T70 300Z" fill="#e2533b"/><path d="M80 96q40-16 80 0l-6 34H86Z" fill="#bfe3f2"/><path d="M86 268h68l6 22q-40 12-80 0Z" fill="#bfe3f2"/><rect x="82" y="134" width="76" height="130" rx="10" fill="#b53c28"/>';
    var siege = function (x, y, c) { return '<rect x="' + (x - 15) + '" y="' + (y - 16) + '" width="30" height="34" rx="9" fill="' + c + '"/><rect x="' + (x - 15) + '" y="' + (y + 8) + '" width="30" height="10" rx="5" fill="rgba(0,0,0,.18)"/>'; };
    var s = M.scene('<svg class="schema" viewBox="30 62 180 240" style="max-height:54vh;width:auto" role="group" aria-label="La voiture vue de dessus">' + auto + siege(101, 160, '#5a6378') + siege(139, 160, '#5a6378') + siege(101, 226, '#5a6378') + siege(139, 226, '#f5a623') +
      '<circle cx="101" cy="146" r="9" fill="none" stroke="#23304a" stroke-width="4"/><path d="M130 240l9-18 9 18Z" fill="#fff" opacity=".8"/>' +
      '<g class="zone" data-k="volant" tabindex="0" role="button" aria-label="La place du volant"><rect x="64" y="136" width="55" height="56" fill="transparent"/><circle class="puce" cx="101" cy="164" r="17"/></g><g class="zone" data-k="avant" tabindex="0" role="button" aria-label="La place à l’avant"><rect x="121" y="136" width="55" height="56" fill="transparent"/><circle class="puce" cx="139" cy="164" r="17"/></g><g class="zone" data-k="rehausseur" tabindex="0" role="button" aria-label="Le siège enfant à l’arrière"><rect x="112" y="202" width="55" height="58" fill="transparent"/><circle class="puce" cx="139" cy="230" r="17"/></g></svg>');
    for (;;) { var el = await M.clicScene(); if (el.dataset.k === 'rehausseur') break; await M.erreur(el.dataset.k === 'volant' ? 'C’est la place du conducteur, avec le volant. Les enfants ne conduisent pas !' : 'Devant, c’est pour les grands. Jusqu’à 10 ans, on s’assoit à l’arrière, dans son siège.'); }
    M.sons.oui();
    M.dire('Attache la ceinture : tire la boucle jusqu’au carré rouge. Clic !');
    s = M.scene('<svg class="schema" id="ceinture" viewBox="0 0 300 300" style="max-height:56vh;width:auto" aria-label="Noa dans son siège"><rect x="54" y="20" width="192" height="262" rx="34" fill="#8e9ab3"/><rect x="70" y="34" width="160" height="190" rx="26" fill="#a9b3c8"/><rect x="62" y="222" width="176" height="50" rx="18" fill="#f5a623"/>' +
      '<rect x="104" y="128" width="92" height="112" rx="32" fill="#f5b93a"/><circle cx="150" cy="94" r="35" fill="#f6d3b3"/><path d="M114 90q2-36 36-36t36 36q-36-12-72 0Z" fill="#3d8fd1"/><circle cx="150" cy="50" r="9" fill="#fff"/><circle cx="138" cy="100" r="4" fill="#23304a"/><circle cx="162" cy="100" r="4" fill="#23304a"/><path d="M140 112q10 9 20 0" fill="none" stroke="#23304a" stroke-width="3.5" stroke-linecap="round"/>' +
      '<rect x="206" y="220" width="34" height="34" rx="7" fill="#d2232a" stroke="#fff" stroke-width="3"/><rect x="216" y="226" width="14" height="8" rx="2" fill="#7a1318"/>' +
      '<path id="sangle" d="" fill="none" stroke="#3b4458" stroke-width="13" stroke-linecap="round" stroke-linejoin="round"/><g id="boucle" style="cursor:grab"><circle r="34" fill="rgba(255,210,63,.35)" class="puce" style="stroke:none"/><rect x="-15" y="-12" width="30" height="24" rx="6" fill="#c9ced8" stroke="#23304a" stroke-width="3"/><rect x="-7" y="-5" width="14" height="10" rx="2" fill="#23304a"/></g></svg>');
    await M.suivre(function () { return true; });
    await new Promise(function (res, rej) {
      var svg = document.getElementById('ceinture'), b = document.getElementById('boucle'), sg = document.getElementById('sangle'), pos = { x: 84, y: 150 }, tient = false, fini = false;
      function poser() { b.setAttribute('transform', 'translate(' + pos.x + ' ' + pos.y + ')'); sg.setAttribute('d', 'M72 52L' + pos.x + ' ' + pos.y + 'L70 244'); }
      function lieu(e) { var r = svg.getBoundingClientRect(); return { x: (e.clientX - r.left) / r.width * 300, y: (e.clientY - r.top) / r.height * 300 }; }
      function clic() { if (fini) return; fini = true; pos = { x: 223, y: 237 }; poser(); b.querySelector('.puce').style.display = 'none'; M.sons.clicCeinture(); res(); }
      poser();
      svg.addEventListener('pointerdown', function (e) { var p = lieu(e); if (fini) return; if (Math.hypot(p.x - pos.x, p.y - pos.y) < 60) { tient = true; try { svg.setPointerCapture(e.pointerId); } catch (x) { /* rien */ } } else if (Math.hypot(p.x - 223, p.y - 237) < 40) clic(); });
      svg.addEventListener('pointermove', function (e) { if (!tient || fini) return; var p = lieu(e); pos.x = Math.max(60, Math.min(250, p.x)); pos.y = Math.max(40, Math.min(270, p.y)); poser(); if (Math.hypot(pos.x - 223, pos.y - 237) < 26) clic(); });
      svg.addEventListener('pointerup', function () { tient = false; if (!fini && Math.hypot(pos.x - 223, pos.y - 237) < 44) clic(); });
      svg.addEventListener('pointercancel', function () { tient = false; });
      M.suivre(function () { return fini; }, true).catch(rej);
    });
    M.dire('Clic ! Un grand vérifie toujours la ceinture. On peut rouler.'); await M.attendre(2.4);
    M.dire('On est arrivés. De quel côté descend Noa ? Touche la bonne porte.');
    M.scene('<svg class="schema" viewBox="0 0 420 300" style="max-height:52vh;width:auto" aria-label="La voiture garée le long du trottoir"><rect width="420" height="300" fill="#727a8b"/><rect x="280" width="140" height="300" fill="#ece2cd"/><rect x="276" width="6" height="300" fill="#b9ad93"/><path d="M130 0v300" stroke="#f6f2e6" stroke-width="4" stroke-dasharray="26 22"/>' +
      '<g transform="translate(84 -10) scale(.9)"><path d="M70 44Q70 14 120 14t50 30V300q0 22-50 22T70 300Z" fill="#e2533b"/><path d="M80 96q40-16 80 0l-6 34H86Z" fill="#bfe3f2"/><path d="M86 268h68l6 22q-40 12-80 0Z" fill="#bfe3f2"/><rect x="82" y="134" width="76" height="130" rx="10" fill="#b53c28"/></g>' +
      '<g transform="translate(40 150)"><rect x="-22" y="-44" width="44" height="88" rx="14" fill="#3d8fd1"/><rect x="-16" y="-20" width="32" height="40" rx="8" fill="#34435e"/></g><path d="M40 212v34M28 234l12 14 12-14" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/>' +
      '<circle cx="330" cy="70" r="20" fill="#6dbb5f"/><rect x="326" y="84" width="8" height="14" fill="#8a5a34"/><circle cx="350" cy="250" r="20" fill="#6dbb5f"/>' +
      '<g class="zone" data-k="route" tabindex="0" role="button" aria-label="La porte côté route"><circle cx="132" cy="200" r="34" fill="transparent"/><circle class="puce" cx="132" cy="200" r="20"/></g><g class="zone" data-k="trottoir" tabindex="0" role="button" aria-label="La porte côté trottoir"><circle cx="262" cy="200" r="34" fill="transparent"/><circle class="puce" cx="262" cy="200" r="20"/></g></svg>');
    for (;;) { var e2 = await M.clicScene(); if (e2.dataset.k === 'trottoir') break; await M.erreur('Pas de ce côté : c’est la route, une voiture peut passer. On descend toujours du côté du trottoir.'); }
    M.sons.oui(); M.finScene();
  } },

{ id: 'bruits', titre: 'Qui fait ce bruit ?', img: I.oreille, bravo: 'Quelles oreilles !', regle: 'Dans la rue, j’écoute : un bruit de moteur, une sonnette, une sirène… quelqu’un arrive !',
  jouer: async function (M) {
    await M.cadre({ x: 560, y: 300, w: 900, h: 560 });
    var ids = melange(Object.keys(D.VEHICULES)), tours = ids.slice(0, 5), ONO = { voiture: 'Vroum ! Tut tut !', bus: 'Brrrr… Pschiiit !', velo: 'Dring dring !', pompiers: 'Pin-pon ! Pin-pon !', moto: 'Vrrrr ! Vrrrr !', benne: 'Bip ! Bip ! Bip !' };
    for (var t = 0; t < tours.length; t++) {
      var bon = tours[t], autres = melange(ids.filter(function (k) { return k !== bon; })).slice(0, 2), trois = melange([bon].concat(autres));
      M.dire(t ? 'Et ce bruit-là ? Qui le fait ?' : 'Écoute bien. Qui fait ce bruit ? Touche le bon véhicule.');
      var s = M.scene('<div class="pips">' + tours.map(function (_, k) { return '<i class="' + (k < t ? 'on' : k === t ? 'la' : '') + '"></i>'; }).join('') + '</div><button type="button" class="ecoute" aria-label="Réécouter le bruit">' + I.ecoute + '</button><p class="fait" style="min-height:1.3em;margin:-6px auto 10px">' + ONO[bon] + '</p><div class="rangee">' +
        trois.map(function (k) { return '<button type="button" class="carte attente" data-k="' + k + '" aria-label="' + D.VEHICULES[k].nom + '">' + D.vehicule(k) + '</button>'; }).join('') + '</div>');
      var ec = s.querySelector('.ecoute'), joue = function () { if (!ec.isConnected) return; M.sons[bon](); ec.classList.add('joue'); setTimeout(function () { ec.classList.remove('joue'); }, 1800); };
      // on écoute d'abord : les trois images ne répondent qu'une fois le bruit parti
      ec.addEventListener('click', joue); await M.attendre(M.quatre ? 2.6 : .5); joue();
      Array.prototype.forEach.call(s.querySelectorAll('.attente'), function (c) { c.classList.remove('attente'); });
      for (;;) { var el = await M.clicScene(); if (el.dataset.k === bon) { el.classList.add('bon'); break; }
        el.classList.add('non'); var faux = D.VEHICULES[el.dataset.k].nom;
        await M.erreur('Non, ça, c’est ' + faux + '. ' + faux.charAt(0).toUpperCase() + faux.slice(1) + ' fait : ' + ONO[el.dataset.k] + ' Écoute encore le bruit.');
        el.classList.remove('non'); el.classList.add('pris'); setTimeout(joue, M.quatre ? 2600 : 300); }
      M.sons.oui(); M.dire('Oui ! C’est ' + D.VEHICULES[bon].nom + '. ' + D.VEHICULES[bon].bruit); await M.attendre(M.quatre ? 3.4 : 1.8);
    }
    M.finScene();
  } },

{ id: 'ballon', titre: 'Le ballon', img: I.ballon, bravo: 'Bien joué !', regle: 'Je joue loin de la route. Si mon ballon part sur la route, je m’arrête et j’appelle un grand.',
  jouer: async function (M) {
    var z = Z.ecole; duo(M, 1340, 1082, 1362, 1076, true);
    await M.cadre({ x: 1130, y: 930, w: 420, h: 300 });
    M.dire('Noa veut jouer au ballon. Où peut-on jouer ? Touche le bon endroit.');
    await M.cibles([{ x: 1225, y: 1150, r: 40, ok: true, nom: 'La pelouse du parc' }, { x: 1230, y: 1026, r: 22, nom: 'Le trottoir', non: 'Pas ici ! Le trottoir est tout près de la route. Si le ballon roule, c’est dangereux.' }, { x: 1470, y: 980, r: 26, nom: 'La route', non: 'Jamais sur la route ! La route, c’est pour les voitures.' }]);
    M.lies = false; M.sons.oui(); M.dire('Dans le parc, loin de la route, on peut jouer !');
    await ensemble(M, [[1222, 1166]], [[1300, 1238]], 50); face(M.papa, 0, 1);
    var b = { x: 1240, y: 1164, h: 0, dessin: function (g, o) { g.fillStyle = 'rgba(30,40,60,.25)'; Mo.ovale(g, o.x + 1, o.y + 1, 5, 2.4); g.fillStyle = '#fff'; Mo.disque(g, o.x, o.y - 5 - o.h, 5.4); g.fillStyle = '#e2533b'; Mo.disque(g, o.x - 1, o.y - 6 - o.h, 2.4); g.strokeStyle = '#23304a'; g.lineWidth = .8; g.beginPath(); g.arc(o.x, o.y - 5 - o.h, 5.4, 0, 7); g.stroke(); } };
    Mo.acteurs.push(b); var t = 0;
    await M.suivre(function (dt) { t += dt; b.x = 1250 + Math.sin(t * 2.4) * 22; b.h = Math.abs(Math.sin(t * 4.8)) * 12; M.noa.saut = b.x < 1238 ? 4 : 0; face(M.noa, 1, 0); return t > 3.2; });
    b.h = 0; M.noa.saut = 0; M.dire('Oh ! Le ballon roule…');
    await M.marche(b, [[1300, 1112], [1338, 1062], [1341, 1030]], 70);
    // le ballon ne part sur la route que devant des voitures qui ont le temps de s'arrêter AVANT le passage :
    // s'il faut attendre trop longtemps un creux, celles qui sont encore loin s'arrêtent (elles repartiront quand Papa sera revenu)
    var patience = 0, retenus = [];
    await M.suivre(function (dt) {
      patience += dt; var l = Mo.approche(1342, 996, 300);
      if (patience > 2.5) l.forEach(function (q) { if (q.d > 120 && !q.v.halte) { q.v.halte = true; retenus.push(q.v); } });
      return !l.some(function (q) { return q.d < 200 && !(q.v.halte && q.v.v < 2); });
    });
    Mo.corps.push({ x: 1342, y: 998, r: 13 });
    await M.marche(b, [[1342, 998]], 40);
    Mo.etat.fige = true; M.sons.stop();
    M.dire('Le ballon est sur la route ! Noa court le chercher, ou s’arrête et appelle Papa ?');
    await M.choix([{ img: I.cours, texte: 'Courir le chercher', non: 'Stop ! On ne court jamais sur la route, même pour son ballon. Une voiture peut arriver.' }, { img: I.appelle, texte: 'S’arrêter et appeler Papa', ok: true }]);
    Mo.etat.fige = false; M.sons.oui(); M.dire('Papa arrive. Lui, il regarde bien avant d’y aller.');
    await M.marche(M.papa, [[1341, 1060], [1341, 1030]], 60); z.att++;
    await M.jusqua(function () { return Mo.zebraDegage(z, 130); }); z.att--; z.joueur = true;
    await M.marche(M.papa, [[1336, 1004]], 40); Mo.corps.length = 0;
    var suit = true; M.suivre(function () { b.x = M.papa.x + 8; b.y = M.papa.y + 1; b.h = 10; return !suit; }).catch(function () {});
    await M.marche(M.papa, [[1341, 1034], [1330, 1080]], 46); z.joueur = false; suit = false; b.h = 0; retenus.forEach(function (v) { v.halte = false; });
    await M.marche(M.noa, [[1300, 1100]], 60); await sauter(M, M.noa, .9);
  } },

{ id: 'boulangerie', titre: 'À la boulangerie', img: I.pain, bravo: 'Miam, du bon pain !', regle: 'Devant un garage, je m’arrête si une voiture sort. Au feu, j’attends le bonhomme vert.',
  jouer: async function (M) {
    var z = C[1][0].zeb.E, R = C[1][1].sor.N; duo(M, 1290, 928, 1304, 942);
    await M.cadre({ x: 1050, y: 640, w: 320, h: 330 });
    await donnerMain(M, 'On va à la boulangerie. Touche Papa pour lui donner la main.');
    M.dire('En route, sur le trottoir.');
    var auto = { genre: 'voiture', x: 1152, y: 701, a: PI, coul: '#8e6bbf', style: 0, phares: false };
    Mo.acteurs.push(auto);
    await ensemble(M, [[1092, 928], [1092, 752]], [[1104, 942], [1079, 942], [1079, 762]], 50);
    await M.suivre(function (dt) { auto.x -= 22 * dt; return auto.x <= 1128; });
    M.sons.voiture(); Mo.etat.fige = true;
    M.dire('Attention ! Une voiture sort du garage. On s’arrête, ou on passe vite devant ?');
    await M.choix([{ img: I.stopMain, texte: 'On s’arrête', ok: true }, { img: I.cours, texte: 'On passe vite devant', non: 'Stop ! Le conducteur ne nous a peut-être pas vus. On s’arrête et on laisse passer la voiture.' }]);
    Mo.etat.fige = false; M.sons.oui(); M.dire('On laisse passer la voiture.');
    var obst = { x: 1056, y: 701, r: 14 };
    await M.jusqua(function () { return R.vehs.every(function (v) { return v.y < 640 || v.y > 880; }); });
    Mo.corps.push(obst); var t = 0;
    await M.suivre(function (dt) { t = Math.min(1, t + dt / 1.7); auto.x = 1128 - 72 * t; auto.y = 701 - 26 * t * t; auto.a = PI + PI / 2 * t * t; return t >= 1; });
    Mo.acteurs.splice(Mo.acteurs.indexOf(auto), 1); Mo.corps.length = 0;
    Mo.naitre('voiture', R, R.y0 - 675, { coul: '#8e6bbf', v: 20, style: 0 });
    await ensemble(M, [[1092, 478]], [[1079, 478]], 50); face(M.noa, 0, -1); face(M.papa, 0, -1);
    await M.cadre({ x: 950, y: 330, w: 340, h: 190 });
    var fin = grandFeu(M, z);
    M.dire('Voici le feu. Attends le bonhomme vert. Regarde bien, puis appuie.');
    await passerAuFeu(M, z, 'Le bonhomme est rouge. On attend sur le trottoir.');
    M.dire('On traverse la grande avenue en marchant.');
    await ensemble(M, [[1092, 362]], [[1079, 362]], 40); z.joueur = false; fin(); M.sons.oui();
    await M.cadre({ x: 1060, y: 250, w: 330, h: 170 });
    await ensemble(M, [[1255, 356], [1255, 344]], [[1240, 368], [1238, 352]], 50);
    await sauter(M, M.noa, .9);
  } },

{ id: 'ami', titre: 'Chez Sacha', img: I.maison, bravo: 'Bonjour Sacha !', regle: 'Je donne la main, je traverse sur le passage piéton, je regarde à gauche, à droite, à gauche.',
  jouer: async function (M) {
    var z = Z.sacha; duo(M, 616, 1034, 630, 1020);
    var sacha = { x: 776, y: 916, ech: 1.3, manteau: '#8e6bbf', pantalon: '#2f6b6b', peau: '#c98f62', cheveux: '#1f1b24', dx: 0, dy: 1, ph: 0 }; Mo.acteurs.push(sacha);
    await M.cadre({ x: 530, y: 860, w: 380, h: 210 });
    await donnerMain(M, 'Sacha habite en face. Touche Papa pour lui donner la main.');
    M.dire('Où traverse-t-on ? Touche le bon endroit.');
    await M.cibles([{ x: 760, y: 980, r: 30, ok: true, nom: 'Le passage piéton' }, { x: 640, y: 980, r: 26, nom: 'La route, sans passage', non: 'Pas ici ! Il y a un passage piéton tout près : c’est là qu’on traverse.' }]);
    await ensemble(M, [[768, 1034], [768, 1022]], [[754, 1020], [754, 1022]], 46); face(M.noa, 0, -1); face(M.papa, 0, -1);
    M.dire('Avant de traverser, regarde à gauche, à droite, puis encore à gauche.');
    await M.regarder(M.noa, 980);
    M.dire('Quand les voitures sont arrêtées, appuie pour traverser.');
    await passerSansFeu(M, z);
    M.dire('On traverse en marchant.'); sauter(M, sacha, 2.4).catch(function () {});
    await ensemble(M, [[768, 938]], [[754, 938]], 40); z.joueur = false; M.sons.oui();
    await ensemble(M, [[762, 920]], [[746, 924]], 36);
    await Promise.all([sauter(M, M.noa), sauter(M, sacha)]);
  } }
];

/* ══════════════════════════ 7 ans ══════════════════════════ */

function tracer(routes, depart, arrivee) {
  return function (g) {
    routes.forEach(function (r) {
      g.lineJoin = 'round'; g.lineCap = 'round'; g.beginPath(); r.p.forEach(function (p, k) { if (k) g.lineTo(p[0] + r.dec, p[1] + r.dec); else g.moveTo(p[0] + r.dec, p[1] + r.dec); });
      g.strokeStyle = '#fff'; g.lineWidth = 15; g.stroke(); g.strokeStyle = r.c; g.lineWidth = 9; g.stroke();
    });
    routes.forEach(function (r) { var b = r.b; g.fillStyle = '#fff'; Mo.disque(g, b[0], b[1], 25); g.fillStyle = r.c; Mo.disque(g, b[0], b[1], 21); g.fillStyle = '#fff'; g.font = '800 28px ' + Mo.POLICE; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(r.l, b[0], b[1] + 2); });
    [[depart, '#23304a', 'Départ'], [arrivee, '#2fae54', 'Arrivée']].forEach(function (q) { var p = q[0]; g.fillStyle = '#fff'; Mo.rr(g, p[0] - 44, p[1] - 15, 88, 30, 15); g.fill(); g.fillStyle = q[1]; Mo.rr(g, p[0] - 41, p[1] - 12, 82, 24, 12); g.fill(); g.fillStyle = '#fff'; g.font = '800 16px ' + Mo.POLICE; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(q[2], p[0], p[1] + 1); });
  };
}
async function questionPlan(M, cadre, phrase, routes, depart, arrivee, bravo) {
  var f = tracer(routes, [depart[0], depart[1] + 34], [arrivee[0], arrivee[1] - 40]); Mo.dessus.push(f);
  await M.cadre(cadre); M.dire(phrase);
  var bonne = await M.choix(routes.map(function (r) { return { texte: 'Chemin ' + r.l, classe: r.cl + ' sansImage', ok: r.ok, non: r.non }; }), { classe: 'lettres' });
  Mo.dessus.splice(Mo.dessus.indexOf(f), 1); var r = routes.filter(function (x) { return x.ok; })[0];
  var g = tracer([r], [depart[0], depart[1] + 34], [arrivee[0], arrivee[1] - 40]); Mo.dessus.push(g);
  var n = noa(depart[0], depart[1]); n.ech = 2.2; Mo.acteurs.push(n); var avec = accompagner(M, n, -24, -3);
  M.dire(bravo); await M.marche(n, r.p.concat([arrivee]), 230); await sauter(M, n, .8);
  await M.info(bravo); Mo.dessus.splice(Mo.dessus.indexOf(g), 1); Mo.acteurs.splice(Mo.acteurs.indexOf(n), 1); Mo.acteurs.splice(Mo.acteurs.indexOf(avec), 1); return bonne;
}
function vision(auto, obstacle, cible) {     // ce que voit le conducteur : la zone cachée derrière un véhicule garé
  return function (g) {
    var ox = auto.x + 10, oy = auto.y - 3, a = [obstacle.x + obstacle.L / 2, obstacle.y - obstacle.l / 2], b = [obstacle.x - obstacle.L / 2, obstacle.y + obstacle.l / 2], k = 9;
    g.fillStyle = 'rgba(255,226,110,.3)'; g.beginPath(); g.moveTo(ox, oy); g.lineTo(ox + 520, oy - 150); g.lineTo(ox + 520, oy + 190); g.fill();
    g.fillStyle = 'rgba(190,40,40,.5)'; g.beginPath(); g.moveTo(a[0], a[1]); g.lineTo(a[0] + (a[0] - ox) * k, a[1] + (a[1] - oy) * k); g.lineTo(b[0] + (b[0] - ox) * k, b[1] + (b[1] - oy) * k); g.lineTo(b[0], b[1]); g.fill();
    g.strokeStyle = 'rgba(255,255,255,.8)'; g.lineWidth = 1.6; g.setLineDash([6, 5]); g.beginPath(); g.moveTo(ox, oy); g.lineTo(cible.x, cible.y - 14); g.stroke(); g.setLineDash([]);
  };
}

var SEPT = [
{ id: 'plan', titre: 'Le trajet le plus sûr', img: I.plan, bravo: 'Bon itinéraire !', regle: 'Le chemin le plus court n’est pas toujours le plus sûr : je choisis celui qui traverse sur des passages piétons, si possible avec des feux.',
  jouer: async function (M) {
    await questionPlan(M, { x: 540, y: 290, w: 800, h: 800, zmax: 1.2 }, 'Noa va avec Papa de la maison à la boulangerie. Quel chemin est le plus sûr ?', [
      { l: 'A', c: '#e2533b', cl: 'rouge', dec: -5, b: [850, 900], p: [[616, 1030], [690, 1026], [730, 934], [994, 934], [994, 480], [1086, 480], [1215, 480], [1250, 360]], non: 'Le chemin A est le plus court, mais il traverse deux fois hors des passages piétons, dont la grande avenue. Le plus court n’est pas le plus sûr.' },
      { l: 'B', c: '#2f6fd1', cl: 'bleu', dec: 5, ok: true, b: [1130, 700], p: [[616, 1030], [994, 1026], [1086, 1026], [1086, 934], [1086, 480], [1086, 360], [1255, 360]] },
      { l: 'C', c: '#f08a4b', cl: 'orange', dec: 0, b: [690, 420], p: [[616, 1030], [760, 1026], [760, 934], [988, 934], [988, 486], [800, 486], [800, 360], [994, 360], [1086, 354], [1255, 354]], non: 'Le chemin C traverse l’avenue à l’arrêt de bus, sans passage piéton. Un bus arrêté cache les voitures… et il te cache aussi.' }
    ], [616, 1030], [1255, 346], 'Le chemin B : trois traversées, toutes sur un passage piéton avec un feu.');
    await questionPlan(M, { x: 1280, y: 850, w: 1010, h: 290, zmax: 1.5 }, 'Maintenant, du parc à la médiathèque. Quel chemin choisis-tu ?', [
      { l: 'A', c: '#2f6fd1', cl: 'bleu', dec: -4, ok: true, b: [1900, 934], p: [[1340, 1052], [1340, 1026], [1340, 934], [1594, 934], [1686, 934], [2206, 934]] },
      { l: 'B', c: '#e2533b', cl: 'rouge', dec: 4, b: [1960, 1040], p: [[1340, 1052], [1346, 1026], [1594, 1026], [1686, 1026], [1720, 1050], [2206, 1050], [2206, 934]], non: 'Le chemin B finit par traverser la rue là où il n’y a pas de passage piéton, alors qu’un autre chemin n’utilise que des passages.' },
      { l: 'C', c: '#f08a4b', cl: 'orange', dec: 0, b: [1500, 1026], p: [[1340, 1052], [1352, 1030], [1594, 1030], [1686, 938], [2206, 938]], non: 'Le chemin C coupe le carrefour en diagonale. C’est très dangereux : les voitures peuvent arriver de quatre côtés, et la traversée est bien plus longue.' }
    ], [1340, 1052], [2206, 916], 'Le chemin A : deux traversées, toutes les deux sur un passage piéton.');
  } },

{ id: 'sansfeu', titre: 'Traverser sans feu', img: I.sansFeu, bravo: 'Belle traversée !', regle: 'Sans feu : je choisis un endroit où je vois loin, je regarde à gauche, à droite, à gauche, et je traverse tout droit quand la route est libre. À mon âge, je le fais avec un adulte.',
  jouer: async function (M) {
    var E = C[2][1].sor.E, O = C[2][1].ent.O, x = 2230; duo(M, 2096, 1042, 2112, 1037, true); var n = M.noa;
    var t = 1; M.suivre(function (dt) { t -= dt; if (t > 0) return; t = 2.2 + Math.random() * 3.4; var r = Math.random() < .5 ? E : O, v = Mo.injecter(r, Math.random() < .2 ? 'fourgon' : 'voiture'); if (v) v.script = false; }).catch(function () {});
    await M.cadre({ x: 1790, y: 880, w: 600, h: 210 });
    M.dire('Noa sort du gymnase avec Papa et va à la médiathèque, en face. Le passage piéton le plus proche est à plus de 50 mètres. Ont-ils le droit de traverser ici ?');
    await M.choix([{ texte: 'Oui, en choisissant bien l’endroit', classe: 'sansImage', ok: true }, { texte: 'Non, c’est toujours interdit', classe: 'sansImage', non: 'Quand un passage piéton se trouve à moins de 50 mètres, tu dois l’utiliser. Ici il est plus loin : tu peux traverser, avec beaucoup de prudence.' }]);
    M.dire('Où traverser ? Touche l’endroit où Noa verra le mieux… et sera le mieux vu.');
    await M.cibles([{ x: 1922, y: 1026, r: 20, lettre: 'A', nom: 'Entre deux véhicules garés', non: 'Entre deux véhicules garés, tu ne vois pas la route, et les conducteurs ne te voient pas.' },
      { x: 2076, y: 1026, r: 20, lettre: 'B', nom: 'Juste devant la dernière voiture garée', non: 'Trop près de la voiture garée : elle cache encore un côté de la route. Éloigne-toi pour voir loin des deux côtés.' },
      { x: x, y: 1026, r: 20, lettre: 'C', ok: true, nom: 'Là où la vue est dégagée' }]);
    await ensemble(M, [[x, 1040], [x, 1018]], [[x - 15, 1037], [x - 15, 1016]], 60); face(n, 0, -1); face(M.papa, 0, -1);
    M.dire('Au bord du trottoir, regarde à gauche, à droite, puis encore à gauche.');
    await M.regarder(n, 980);
    M.dire('Comment traverse-t-on ?');
    await M.choix([{ texte: 'Tout droit, en marchant', classe: 'sansImage', ok: true }, { texte: 'En biais, c’est plus court', classe: 'sansImage', non: 'En biais, tu restes plus longtemps sur la chaussée. On traverse tout droit, au plus court.' }, { texte: 'En courant très vite', classe: 'sansImage', non: 'En courant, tu peux tomber et tu regardes moins bien. On traverse en marchant d’un bon pas.' }]);
    M.dire('Ici, sans passage piéton, ne compte pas sur les voitures pour s’arrêter. Appuie quand la route est libre des deux côtés.');
    for (;;) {
      await M.bouton({ img: I.marche, label: 'Je traverse' });
      var danger = null; Mo.vehs.forEach(function (v) { var c = Math.cos(v.a); if (Math.abs(v.y - 980) > 34) return;
        if (c > .7) { var d = x - (v.x + v.L / 2); if (d > -50 && d < Math.max(70, v.v * 2.5) + 30) danger = 'gauche'; }
        else if (c < -.7) { var d2 = (v.x - v.L / 2) - x; if (d2 > -50 && d2 < Math.max(70, v.v * 3.4) + 30) danger = danger || 'droite'; } });
      if (!danger) break;
      await M.erreur('Stop ! Un véhicule arrive de ' + danger + ', il est trop près. Il te faut le temps de traverser sans courir : attends qu’il soit passé.');
    }
    var c0 = { x: n.x, y: n.y, r: 7 }; Mo.corps.push(c0); M.suivre(function () { c0.x = n.x; c0.y = n.y; }).catch(function () {});
    await ensemble(M, [[x, 940]], [[x - 15, 938]], 38); Mo.corps.length = 0; M.sons.oui();
    await ensemble(M, [[2212, 934], [2212, 916]], [[2197, 932], [2197, 914]], 50); await sauter(M, n, .8);
  } },

{ id: 'garees', titre: 'Entre deux voitures', img: I.garees, bravo: 'Tu as l’œil !', regle: 'Entre deux véhicules garés, je ne vois rien et personne ne me voit. Je cherche un endroit dégagé.',
  jouer: async function (M) {
    var van = { x: 1864, y: 1024, L: 58, l: 24 }; duo(M, 1922, 1034, 1940, 1038, true); var n = M.noa; face(n, 0, -1); face(M.papa, 0, -1);
    await M.cadre({ x: 1680, y: 910, w: 420, h: 170 });
    Mo.etat.fige = true;
    Mo.vehs.filter(function (v) { return v.x > 1560 && v.x < 2140 && Math.abs(v.y - 980) < 34; }).forEach(Mo.retirer);
    var auto = { genre: 'voiture', x: 1716, y: 996, a: 0, coul: '#3d8fd1', style: 0 }; Mo.acteurs.push(auto);
    M.dire('Le temps est arrêté. Noa attend avec Papa entre la camionnette et la voiture rouge. Une voiture bleue arrive. Son conducteur voit-il Noa ?');
    await M.choix([{ texte: 'Oui, il le voit', classe: 'sansImage', non: 'Non ! La camionnette est plus haute que Noa, et même que Papa : elle les cache complètement.' }, { texte: 'Non, il ne le voit pas', classe: 'sansImage', ok: true }]);
    var f = vision(auto, van, n); Mo.calques.push(f);
    await M.info('En jaune, ce que voit le conducteur. En rouge, ce que la camionnette lui cache : Noa et Papa sont en plein dedans.', 'Exact !');
    M.dire('Et Noa : voit-il arriver la voiture bleue ?');
    await M.choix([{ texte: 'Oui', classe: 'sansImage', non: 'Non : la camionnette lui cache la route. C’est le double danger : on ne voit pas, et on n’est pas vu.' }, { texte: 'Non', classe: 'sansImage', ok: true }]);
    M.dire('Double danger : on ne voit pas, et on n’est pas vu. Que vaut-il mieux faire ?');
    await M.choix([{ texte: 'Traverser très vite', classe: 'sansImage', non: 'Courir ne te rend pas visible : le conducteur te découvrirait au dernier moment.' }, { texte: 'Aller là où rien ne cache la route', classe: 'sansImage', ok: true }, { texte: 'Passer derrière la camionnette', classe: 'sansImage', non: 'Derrière, elle te cache tout autant… et elle peut reculer.' }]);
    M.dire('Et s’il n’y a vraiment aucun autre endroit ? Où s’arrêter pour regarder ?');
    await M.cibles([{ x: 1922, y: 1037, r: 12, lettre: 'A', nom: 'Entre les véhicules, sur le trottoir', non: 'D’ici, tu ne vois que la camionnette. Il faut avancer un peu, mais pas jusqu’à la voie.' },
      { x: 1922, y: 1010, r: 12, lettre: 'B', ok: true, nom: 'Au ras des véhicules garés' }, { x: 1922, y: 983, r: 12, lettre: 'C', nom: 'Sur la voie', non: 'Trop loin ! Là, tu es déjà sur la voie où roulent les voitures.' }]);
    n.x = 1922; n.y = 1013; M.papa.x = 1938; M.papa.y = 1014;
    await M.info('Tu avances jusqu’au ras des véhicules garés, sans dépasser. Tu t’arrêtes, tu regardes : maintenant tu vois la route, et le conducteur te voit.', 'C’est ça !');
    Mo.etat.fige = false; Mo.calques.length = 0;
    M.dire('Noa laisse passer la voiture, puis regarde encore à gauche, à droite, à gauche.');
    await M.suivre(function (dt) { auto.x += 78 * dt; return auto.x > 2460; });
  } },

{ id: 'formes', tol: 3, titre: 'Formes et couleurs', img: I.formes, bravo: 'Champion des formes !', regle: 'Rond rouge ou bordé de rouge : interdiction. Triangle : danger. Rond bleu : obligation. Carré bleu : indication.',
  jouer: async function (M) {
    await M.cadre({ x: 560, y: 300, w: 900, h: 560 });
    var fam = ['interdiction', 'danger', 'obligation', 'indication'], lot = [];
    fam.forEach(function (f) { lot = lot.concat(melange(Object.keys(D.P).filter(function (k) { return D.P[k].f === f; })).slice(0, 2)); }); lot = melange(lot);
    for (var t = 0; t < lot.length; t++) {
      var id = lot[t], p = D.P[id];
      M.dire(t ? 'Et celui-ci : dans quelle famille le ranges-tu ?' : 'La forme et la couleur d’un panneau disent déjà beaucoup. Dans quelle famille ranges-tu celui-ci ?');
      M.scene('<div class="pips">' + lot.map(function (_, k) { return '<i class="' + (k < t ? 'on' : k === t ? 'la' : '') + '"></i>'; }).join('') + '</div><div class="grosPanneau"><div>' + D.panneau(id) + '<div class="poteau"></div></div></div><div class="rangee familles">' +
        fam.map(function (f) { return '<button type="button" class="carte" data-k="' + f + '">' + D.svg('0 0 100 100', D.FAMILLES[f].dessin) + D.FAMILLES[f].nom + '</button>'; }).join('') + '</div><p class="fait"></p>');
      for (;;) { var el = await M.clicScene(); if (el.dataset.k === p.f) { el.classList.add('bon'); break; } el.classList.add('non'); await M.erreur('Regarde bien sa forme et sa couleur. ' + D.FAMILLES[p.f].phrase); el.classList.remove('non'); }
      M.sons.oui(); document.querySelector('#scene .fait').innerHTML = '<b>' + p.nom + '.</b> ' + p.sens; await M.attendre(2.6);
    }
    M.scene('<h3>Deux panneaux ont une forme rien qu’à eux</h3><div class="grosPanneau"><div>' + D.panneau('stop') + '<div class="poteau"></div></div><div>' + D.panneau('cedez') + '<div class="poteau"></div></div></div><p class="fait">Le <b>STOP</b> est le seul panneau à huit côtés, et le <b>cédez le passage</b> le seul triangle pointe en bas : on les reconnaît même de dos ou couverts de neige.</p>');
    M.dire('Deux panneaux très importants ne ressemblent à aucun autre.');
    await M.bouton({ texte: 'J’ai compris', classe: 'vert sansImage' });
    M.finScene();
  } },

{ id: 'panneaux', tol: 4, titre: 'Douze panneaux', img: I.panneaux, bravo: 'Expert des panneaux !', regle: 'Je lis un panneau en deux temps : d’abord sa forme et sa couleur, ensuite son dessin.',
  jouer: async function (M) {
    await M.cadre({ x: 560, y: 300, w: 900, h: 560 });
    var Q = [['stop', 'cedez', 'sensInterdit'], ['cedez', 'stop', 'dangerAutre'], ['sensInterdit', 'interditTous', 'stop'], ['trente', 'interditTous', 'sensUnique'], ['interditPietons', 'cheminPietons', 'dangerPassage'], ['interditVelos', 'pisteObligatoire', 'dangerVelos'],
      ['dangerEnfants', 'cheminPietons', 'interditPietons'], ['dangerPassage', 'passage', 'interditPietons'], ['dangerFeux', 'stop', 'dangerAutre'], ['pisteObligatoire', 'interditVelos', 'pisteConseillee'], ['cheminPietons', 'dangerEnfants', 'interditPietons'], ['passage', 'dangerPassage', 'cheminPietons']];
    var NOMS = { dangerPassage: 'Danger : un passage piéton arrive', passage: 'Ici, un passage pour piétons', cheminPietons: 'Chemin obligatoire pour les piétons', dangerEnfants: 'Danger : des enfants peuvent traverser', interditTous: 'Interdit à tous les véhicules', dangerVelos: 'Danger : des vélos peuvent arriver', dangerFeux: 'Danger : des feux arrivent', dangerAutre: 'Danger (sans précision)' };
    Q = melange(Q);
    for (var t = 0; t < Q.length; t++) {
      var id = Q[t][0], p = D.P[id];
      M.dire(t ? 'Et celui-ci, que veut-il dire ?' : 'Que veut dire ce panneau ?');
      M.scene('<div class="pips">' + Q.map(function (_, k) { return '<i class="' + (k < t ? 'on' : k === t ? 'la' : '') + '"></i>'; }).join('') + '</div><div class="grosPanneau"><div>' + D.panneau(id) + '<div class="poteau"></div></div></div><div class="reponses">' +
        melange(Q[t]).map(function (k) { return '<button type="button" class="carte" data-k="' + k + '">' + (NOMS[k] || D.P[k].nom) + '</button>'; }).join('') + '</div><p class="fait"></p>');
      for (;;) { var el = await M.clicScene(); if (el.dataset.k === id) { el.classList.add('bon'); break; } el.classList.add('non');
        await M.erreur('Pas tout à fait. ' + (p.f === 'special' ? 'Ce panneau a une forme rien qu’à lui.' : D.FAMILLES[p.f].phrase) + ' Regarde ensuite le dessin.'); el.classList.remove('non'); el.disabled = true; }
      M.sons.oui(); document.querySelector('#scene .fait').textContent = p.sens; await M.attendre(2.4);
    }
    M.finScene();
  } },

{ id: 'equipement', titre: 'Le vélo bien équipé', img: I.casque, bravo: 'Vélo prêt à rouler !', regle: 'Casque attaché, freins, sonnette, lumières et catadioptres : mon vélo et moi, on est prêts.',
  jouer: async function (M) {
    await M.cadre({ x: 560, y: 300, w: 900, h: 560 });
    var OBJ = [['casque', 'Casque', 'Le casque est obligatoire à vélo pour les enfants de moins de 12 ans. Bien attaché, il protège ta tête si tu tombes.'], ['sonnette', 'Sonnette', 'Une sonnette qu’on entend de loin est obligatoire : elle prévient les piétons.'],
      ['feuAvant', 'Feu avant', 'Un feu blanc ou jaune à l’avant : obligatoire la nuit, ou le jour quand on voit mal.'], ['ecouteurs', 'Écouteurs', null, 'Interdit ! À vélo, pas d’écouteurs ni de casque audio : il faut entendre ce qui arrive.'],
      ['feuArriere', 'Feu arrière', 'Un feu rouge à l’arrière, pour être vu de ceux qui te suivent.'], ['freins', 'Deux freins', 'Deux freins qui marchent bien : un pour la roue avant, un pour la roue arrière.'],
      ['telephone', 'Téléphone en main', null, 'Interdit ! On ne tient pas de téléphone en roulant : les deux mains restent sur le guidon.'], ['catadioptres', 'Catadioptres', 'Les catadioptres renvoient la lumière des phares : rouge à l’arrière, blanc à l’avant, orange sur les roues et les pédales.'],
      ['gilet', 'Gilet réfléchissant', 'Le gilet rétro-réfléchissant est obligatoire hors agglomération, la nuit ou quand on voit mal. En ville aussi, c’est une très bonne idée.'], ['tongs', 'Tongs', null, 'Ce n’est pas interdit, mais des tongs glissent des pédales. Pour bien pédaler et bien freiner, mets des chaussures fermées.']];
    var bons = OBJ.filter(function (o) { return o[2]; }).length, trouves = 0;
    M.dire('Avant de partir à vélo, que faut-il ? Touche tout ce qui sert à rouler en sécurité.');
    var s = M.scene('<div class="tenue equipe" style="gap:8px"><svg viewBox="0 0 200 116" style="width:min(260px,40vw)">' + D.VEHICULES.velo.d + '</svg><p class="fait" style="flex:1;min-width:220px;text-align:left">Il y a <b>' + bons + '</b> bonnes réponses à trouver… et des pièges.</p></div><div class="objets">' +
      melange(OBJ).map(function (o) { return '<button type="button" class="carte" data-k="' + o[0] + '">' + I['o_' + o[0]] + o[1] + '</button>'; }).join('') + '</div>');
    while (trouves < bons) {
      var el = await M.clicScene(), o = OBJ.filter(function (q) { return q[0] === el.dataset.k; })[0];
      if (o[2]) { el.classList.add('bon', 'pris'); trouves++; M.sons.oui(); s.querySelector('.fait').innerHTML = o[2] + ' <b>(' + trouves + ' / ' + bons + ')</b>'; }
      else { el.classList.add('non'); await M.erreur(o[3]); el.classList.remove('non'); el.classList.add('pris'); }
    }
    await M.attendre(3); M.finScene();
  } },

{ id: 'velo', titre: 'À vélo dans le quartier', img: I.velo, bravo: 'Quel cycliste !', regle: 'À vélo, je roule à droite sur la piste cyclable, je respecte feux et stops, et je tends le bras avant de tourner. Sur la route, je roule avec un adulte.',
  jouer: async function (M) {
    var v = { genre: 'velo', x: 560, y: 478, a: 0, coul: '#e2533b', habit: '#f5b93a', casque: '#3d8fd1', sansDecalage: true, ech: 1.5, phares: false, bras: 0 }; Mo.acteurs.push(v); var grand = escorte(M, v, 48);
    Mo.calques.push(function (g) { g.strokeStyle = 'rgba(255,255,255,.95)'; g.lineWidth = 2.5; g.beginPath(); g.ellipse(v.x, v.y + 2, 24, 13, 0, 0, 7); g.stroke(); });
    var co = { x: v.x, y: v.y, r: 8 };
    function rouler(points, vit) { var k = 0; return M.suivre(function (dt) { var p = points[k], dx = p[0] - v.x, dy = p[1] - v.y, d = Math.hypot(dx, dy), pas = (vit || 64) * dt, a = Math.atan2(dy, dx), da = Math.atan2(Math.sin(a - v.a), Math.cos(a - v.a)); if (d > 1) v.a += da * Math.min(1, dt * 7); co.x = v.x; co.y = v.y; if (d <= pas) { v.x = p[0]; v.y = p[1]; k++; return k >= points.length; } v.x += dx / d * pas; v.y += dy / d * pas; }); }
    // un carrefour reste réservé jusqu'à ce que Papa, derrière, soit passé lui aussi
    function quandPasse(test, faire) { M.jusqua(test).then(faire, function () {}); }
    await M.cadre({ x: 480, y: 340, w: 600, h: 190 });
    M.dire('Noa part à vélo, casque attaché. Papa roule juste derrière lui. Ils vont vers la droite de l’écran. Où Noa doit-il rouler ?');
    await M.cibles([{ x: 700, y: 457.5, r: 14, lettre: 'A', ok: true, nom: 'La bande cyclable de droite' }, { x: 800, y: 420, r: 14, lettre: 'B', nom: 'Le milieu de la chaussée', non: 'Au milieu de la chaussée, les voitures te frôlent des deux côtés. Quand il y a une piste ou une bande cyclable, c’est ta place.' },
      { x: 900, y: 382.5, r: 14, lettre: 'C', nom: 'La bande cyclable d’en face', non: 'Cette bande est pour ceux qui roulent dans l’autre sens. À vélo, on roule à droite, dans le sens de la circulation.' }]);
    await M.info('Sur la bande cyclable, à droite. À savoir : avant 8 ans, tu as aussi le droit de rouler sur le trottoir, au pas, sans gêner les piétons. Et sur la route, un enfant roule avec un adulte.');
    M.dire('En selle ! Le feu de l’avenue approche…');
    await rouler([[600, 457.5], [860, 457.5]]);
    var c = C[1][0]; c.phase = 1; c.t = .4; c.etat = 'oh';
    await rouler([[964, 457.5]], 50);
    M.dire('Le feu est rouge. Que fait Noa ?');
    await M.choix([{ texte: 'Il s’arrête au feu', classe: 'sansImage', ok: true }, { texte: 'Il passe : il est à vélo', classe: 'sansImage', non: 'À vélo aussi, le feu rouge veut dire stop. Les cyclistes respectent les feux, comme les voitures.' }, { texte: 'Il passe par le trottoir', classe: 'sansImage', non: 'Monter sur le trottoir pour éviter le feu, c’est griller le feu… et gêner les piétons.' }]);
    M.dire('Noa attend le feu vert, un pied à terre.'); await M.attendre(1.5); c.phase = 5; c.t = 0; c.etat = 'r';
    await M.jusqua(function () { return c.etat === 'h' && !c.zeb.O.n && !c.zeb.E.n; }); c.reserve = true;
    await M.attendre(.5);
    M.cadre({ x: 1040, y: 340, w: 660, h: 200 });
    await rouler([[1110, 457.5]]); quandPasse(function () { return grand.p.x > 1100; }, function () { c.reserve = false; });
    await rouler([[1540, 457.5]], 78);
    M.dire('Noa va tourner à droite, dans la rue. Quel geste fait-il AVANT de tourner ?');
    await M.choix([{ img: I.brasG, texte: 'Bras gauche tendu', non: 'Le bras gauche annonce qu’on tourne à gauche. Pour tourner à droite, c’est le bras droit.' }, { img: I.brasD, texte: 'Bras droit tendu', ok: true }, { img: I.deuxMains, texte: 'Aucun geste', non: 'Sans geste, personne ne sait où tu vas. Ton bras tendu, c’est ton clignotant.' }]);
    v.bras = 1; var c2 = C[2][0];
    await rouler([[1586, 457.5]], 44); await M.jusqua(function () { return !c2.zeb.S.n && !c2.zeb.O.n; }); c2.reserve = true;
    await M.attendre(.4); Mo.corps.push(co, grand.vu);
    await rouler([[1606, 462], [1616, 480], [1618, 520]], 44); v.bras = 0; quandPasse(function () { return grand.p.y > 500; }, function () { c2.reserve = false; });
    M.cadre({ x: 1440, y: 620, w: 480, h: 460 });
    // Noa suit les véhicules qui le précèdent : il ne se faufile pas jusqu'au stop
    function file(but, vit) { return M.suivre(function (dt) { var lim = but; Mo.vehs.forEach(function (x) { if (Math.abs(x.x - 1618) < 14 && Math.sin(x.a) > .7 && x.y > v.y && x.y - x.L / 2 - 26 < lim) lim = x.y - x.L / 2 - 26; });
      v.a += Math.atan2(Math.sin(Math.PI / 2 - v.a), Math.cos(Math.PI / 2 - v.a)) * Math.min(1, dt * 7); if (v.y < lim) v.y = Math.min(lim, v.y + vit * dt); co.x = v.x; co.y = v.y; return v.y >= but - .5; }); }
    await file(890, 64);
    var c3 = C[2][1]; M.hud(D.panneau('stop'));
    M.dire('Un panneau STOP. Que fait Noa ?');
    await file(912, 30);
    await M.choix([{ texte: 'Il s’arrête, pied à terre, et regarde', classe: 'sansImage', ok: true }, { texte: 'Il ralentit et passe si c’est libre', classe: 'sansImage', non: 'Au STOP, on s’arrête toujours complètement, même si la route semble vide. Ralentir ne suffit pas.' }]);
    M.hud('');
    M.dire('Noa veut tourner à gauche. Que fait-il avant ?');
    await M.choix([{ img: I.brasD, texte: 'Il tend le bras droit', non: 'Le bras droit annonce qu’on tourne à droite. Ici, Noa tourne à gauche.' }, { img: I.brasG, texte: 'Il regarde derrière lui, puis tend le bras gauche', ok: true }, { img: I.deuxMains, texte: 'Il tourne d’un coup', non: 'Tourner à gauche sans regarder derrière ni prévenir, c’est couper la route à ceux qui arrivent.' }]);
    v.bras = -1; M.dire('Bras gauche tendu… Noa attend que la rue soit libre des deux côtés.');
    // la rue est prioritaire : on attend un vrai créneau ; s'il tarde trop, la circulation s'espace un peu plus loin
    var patience = 0, retenus = [];
    await M.suivre(function (dt) { patience += dt; var roule = function (q) { return q.v.v > 3 && (q.cote === 'gauche' || q.cote === 'droite'); }, engage = function (x) { return x.engage; };
      if (patience > 7) [996, 964].forEach(function (y) { Mo.approche(1640, y, 620).forEach(function (q) { if (q.d > 170 && !q.v.halte && roule(q)) { q.v.halte = true; retenus.push(q.v); } }); });
      return !Mo.approche(1640, 996, 230).some(roule) && !Mo.approche(1640, 964, 230).some(roule) && !c3.zeb.N.n && !c3.zeb.E.n && !c3.croix.some(function (q) { return q.vehs.length; }) && !Object.keys(c3.ent).some(function (k) { return c3.ent[k].vehs.some(engage); }); });
    c3.reserve = true; await rouler([[1622, 960], [1650, 996], [1700, 1002]], 50); v.bras = 0; quandPasse(function () { return grand.p.x > 1690; }, function () { c3.reserve = false; retenus.forEach(function (x) { x.halte = false; }); });
    M.cadre({ x: 1600, y: 880, w: 600, h: 220 });
    await rouler([[2104, 1002]], 70);
    await rouler([[2130, 1024], [2142, 1040], [2170, 1044]], 40); Mo.corps.length = 0;
  } },

{ id: 'angles', titre: 'Les angles morts', img: I.camion, bravo: 'Bien placé !', regle: 'Autour d’un camion ou d’un bus, il y a des zones que le conducteur ne voit pas. Je reste derrière, à distance, jamais sur le côté.',
  jouer: async function (M) {
    await M.cadre({ x: 560, y: 300, w: 900, h: 560 });
    var zones = '<g class="morts" fill="rgba(210,35,42,.42)" stroke="#d2232a" stroke-width="2" stroke-dasharray="7 5"><path d="M432 138h46v84h-46Z"/><path d="M478 222 462 300H190l40-78Z"/><path d="M232 138 180 96h130l40 42Z"/><path d="M208 142h-70v76h70Z"/></g>';
    var camion = '<rect x="212" y="146" width="150" height="68" rx="6" fill="#f4f2ec" stroke="#c9ced8" stroke-width="3"/><rect x="366" y="150" width="62" height="60" rx="10" fill="#e2533b"/><rect x="398" y="156" width="20" height="48" rx="5" fill="#34435e"/><path d="M400 150l10-12M400 210l10 12" stroke="#23304a" stroke-width="4" stroke-linecap="round"/><circle cx="388" cy="166" r="7" fill="#f6d3b3"/>';
    function schema(avecZones, spots) {
      return '<svg class="schema" viewBox="0 0 640 360" style="max-height:44vh" aria-label="Un camion vu de dessus, arrêté sur la route"><rect width="640" height="360" fill="#ece2cd"/><rect y="86" width="640" height="190" fill="#727a8b"/><path d="M0 132h640" stroke="#f6f2e6" stroke-width="3" stroke-dasharray="22 18"/><rect y="232" width="640" height="38" fill="rgba(126,205,160,.5)"/>' + (avecZones ? zones : '') + camion +
        '<path d="M470 180h60M514 166l16 14-16 14" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/>' + (spots || '') + '</svg>';
    }
    function spot(k, x, y, l) { return '<g class="zone" data-k="' + k + '" tabindex="0" role="button" aria-label="Place ' + l + '"><circle cx="' + x + '" cy="' + y + '" r="42" fill="transparent"/><circle class="puce" cx="' + x + '" cy="' + y + '" r="24"/><text x="' + x + '" y="' + (y + 9) + '" text-anchor="middle" font-size="26" fill="#23304a">' + l + '</text></g>'; }
    M.dire('Un camion attend au feu. Noa arrive à vélo sur la bande cyclable. Où se place-t-il pour attendre ?');
    M.scene(schema(false, spot('cote', 374, 250, 'A') + spot('devant', 462, 250, 'B') + spot('derriere', 96, 250, 'C') + spot('gauche', 260, 112, 'D')) + '<p class="fait">Le conducteur est assis très haut, à gauche de sa cabine.</p>');
    var NON = { cote: 'À droite du camion, tout près de la cabine, c’est le plus grand angle mort : le conducteur ne te voit pas du tout. S’il tourne à droite, tu es sur son chemin.', devant: 'Juste devant la cabine, le conducteur est trop haut pour te voir. Et quand il démarre, tu es devant ses roues.', gauche: 'Le long du camion, à gauche aussi, il y a une zone que les rétroviseurs ne montrent pas.' };
    for (;;) { var el = await M.clicScene(); if (el.dataset.k === 'derriere') break; await M.erreur(NON[el.dataset.k]); }
    M.sons.oui();
    M.scene(schema(true, '') + '<p class="fait">En rouge : les <b>angles morts</b>. Devant, sur les côtés (surtout à droite) et juste derrière, le conducteur ne voit rien. Astuce : si tu ne vois pas son visage dans son rétroviseur, il ne te voit pas.</p>');
    M.dire('Derrière, à distance : c’est la bonne place. Regarde tout ce que le conducteur ne voit pas !');
    await M.bouton({ texte: 'J’ai vu', classe: 'vert sansImage' });
    M.dire('Le camion met son clignotant à droite. Noa, derrière lui, veut aller tout droit. Que fait-il ?');
    await M.choix([{ texte: 'Il le double par la droite, vite', classe: 'sansImage', non: 'Surtout pas ! En tournant, le camion se rabat et son arrière balaie tout le côté droit, là où tu serais invisible.' }, { texte: 'Il attend derrière que le camion ait tourné', classe: 'sansImage', ok: true }]);
    M.dire('Dernière question. Noa descend du bus avec Papa. Ils doivent traverser la rue. Que font-ils ?');
    M.scene('<svg class="schema" viewBox="0 0 640 300" style="max-height:38vh" aria-label="Un bus arrêté, une voiture cachée derrière lui"><rect width="640" height="300" fill="#727a8b"/><rect y="220" width="640" height="80" fill="#ece2cd"/><path d="M0 110h640" stroke="#f6f2e6" stroke-width="3" stroke-dasharray="22 18"/>' +
      '<rect x="210" y="130" width="230" height="80" rx="12" fill="#2f9e8f"/><rect x="220" y="138" width="200" height="64" rx="8" fill="#f7f5ee"/><rect x="424" y="138" width="10" height="64" rx="4" fill="#34435e"/>' +
      '<rect x="40" y="30" width="90" height="48" rx="14" fill="#e2533b"/><rect x="92" y="36" width="20" height="36" rx="6" fill="#34435e"/><path d="M150 54h44M180 42l14 12-14 12" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/>' +
      '<path d="M130 54 640 54 640 0 400 0Z" fill="rgba(255,226,110,.0)"/><circle cx="470" cy="248" r="13" fill="#f6d3b3"/><rect x="458" y="258" width="24" height="26" rx="10" fill="#f5b93a"/><circle cx="506" cy="238" r="15" fill="#e9b98f"/><path d="M491 236a15 15 0 0 1 30 0q-15-7-30 0Z" fill="#3a2a20"/><rect x="491" y="250" width="30" height="38" rx="12" fill="#4fa866"/><path d="M481 268h11" stroke="#f6d3b3" stroke-width="7" stroke-linecap="round"/></svg><p class="fait">La voiture rouge arrive. Le bus la cache : de là où ils sont, Noa et Papa ne peuvent pas la voir.</p>');
    await M.choix([{ texte: 'Ils traversent devant le bus', classe: 'sansImage', non: 'Devant le bus, tu es dans l’angle mort du chauffeur, et le bus te cache les voitures qui le doublent.' }, { texte: 'Ils traversent juste derrière le bus', classe: 'sansImage', non: 'Derrière le bus, tu ne vois pas les voitures qui arrivent, et elles ne te voient pas.' }, { texte: 'Ils attendent que le bus soit parti', classe: 'sansImage', ok: true }]);
    M.finScene();
  } },

{ id: 'nuit', titre: 'Être vu la nuit', img: I.lune, bravo: 'Tu brilles !', regle: 'La nuit, voir ne suffit pas : il faut être vu. Vêtements clairs, bandes réfléchissantes, gilet et lumière.',
  jouer: async function (M) {
    var n = M.noa = noa(2230, 1020); n.manteau = '#2b3140'; n.bonnet = '#23283a'; n.sac = '#3b3550'; n.pantalon = '#23283a'; n.halo = null; face(n, 0, -1); Mo.acteurs.push(n);
    await M.cadre({ x: 1960, y: 890, w: 520, h: 190 });
    M.dire('La nuit tombe sur le quartier…'); Mo.etat.nuitCible = 1; await M.attendre(2.6);
    M.dire('Noa attend au bord de la rue. Le vois-tu ? Habillé en sombre, il est presque invisible.');
    await M.bouton({ texte: 'Je le cherche…', classe: 'sansImage' });
    var OBJ = [['gilet', 'Gilet réfléchissant', 1], ['sombre', 'Manteau noir', 0, 'Un manteau sombre se confond avec la nuit : les conducteurs te voient au dernier moment.'], ['brassard', 'Brassards réfléchissants', 1], ['clair', 'Vêtements clairs', 1], ['capuche', 'Capuche sombre', 0, 'Une capuche sombre te cache… et t’empêche de voir et d’entendre sur les côtés.'], ['lampe', 'Petite lampe', 1]];
    M.dire('Aide Noa à être vu. Choisis trois choses qui le rendent visible.');
    var s = M.scene('<div class="tenue"><span id="portrait">' + D.noa({ manteau: '#2b3140' }) + '</span><div class="objets">' + melange(OBJ).map(function (o) { return '<button type="button" class="carte" data-k="' + o[0] + '">' + I['o_' + o[0]] + o[1] + '</button>'; }).join('') + '</div></div>', 'basse'), pris = 0;
    await M.cadre({ x: 1960, y: 890, w: 520, h: 190 }, .6);
    while (pris < 3) {
      var el = await M.clicScene(), o = OBJ.filter(function (q) { return q[0] === el.dataset.k; })[0];
      if (!o[2]) { el.classList.add('non'); await M.erreur(o[3]); el.classList.remove('non'); el.classList.add('pris'); continue; }
      el.classList.add('bon', 'pris'); pris++; M.sons.oui();
      if (o[0] === 'gilet') n.gilet = true; if (o[0] === 'brassard') n.bandes = true; if (o[0] === 'clair') { n.manteau = '#f4f1ea'; n.pantalon = '#cfd6e4'; n.bonnet = '#f5b93a'; }
      Mo.lueurs.length = 0; Mo.lueurs.push({ x: n.x, y: n.y - 14, r: 22 + pris * 11, f: .55 + pris * .14 });
      document.getElementById('portrait').innerHTML = D.noa({ manteau: n.gilet ? '#e8f227' : n.manteau, plus: (n.gilet ? '<path d="M26 112h68M24 122h72" stroke="#dfe6ea" stroke-width="5"/>' : '') + (n.bandes ? '<rect x="22" y="100" width="12" height="8" fill="#f4f7fa"/><rect x="86" y="100" width="12" height="8" fill="#f4f7fa"/>' : '') });
    }
    M.finScene(); M.dire('Regarde Noa maintenant : les phares le font briller de loin.'); await M.attendre(2.6);
    M.scene('<svg class="schema" viewBox="0 0 640 170" aria-label="À quelle distance un conducteur voit un piéton la nuit"><rect width="640" height="170" rx="14" fill="#1d2a5c"/><rect y="92" width="640" height="46" fill="#3a4258"/><path d="M0 115h640" stroke="#8e9ab3" stroke-width="2" stroke-dasharray="14 12"/><path d="M92 104 600 60V150L92 126Z" fill="rgba(255,243,168,.16)"/><path d="M92 104 230 92v46L92 126Z" fill="rgba(255,243,168,.4)"/>' +
      '<rect x="22" y="96" width="70" height="38" rx="12" fill="#e2533b"/><rect x="62" y="101" width="16" height="28" rx="5" fill="#34435e"/>' +
      '<g transform="translate(206 86)"><circle r="7" cy="-8" fill="#4a5068"/><rect x="-7" y="0" width="14" height="20" rx="6" fill="#2b3140"/></g><text x="206" y="50" text-anchor="middle" font-size="22" fill="#fff">30 m</text><text x="206" y="162" text-anchor="middle" font-size="15" fill="#c9ced8">en sombre</text><path d="M206 56v16" stroke="#fff" stroke-width="2"/>' +
      '<g transform="translate(570 86)"><circle r="7" cy="-8" fill="#f6d3b3"/><rect x="-7" y="0" width="14" height="20" rx="6" fill="#e8f227"/><path d="M-7 8h14M-7 14h14" stroke="#fff" stroke-width="2"/></g><text x="570" y="50" text-anchor="middle" font-size="22" fill="#ffe28a">150 m</text><text x="558" y="162" text-anchor="middle" font-size="15" fill="#ffe28a">avec du réfléchissant</text><path d="M570 56v16" stroke="#ffe28a" stroke-width="2"/></svg>' +
      '<p class="fait">La nuit, un piéton en sombre n’est vu qu’à 30 mètres environ. Avec des bandes réfléchissantes, il est vu à plus de 150 mètres.</p>', 'basse');
    M.dire('Une voiture qui roule à 50 km/h a besoin d’environ 30 mètres pour s’arrêter. Si le conducteur ne voit Noa qu’à 30 mètres…');
    await M.choix([{ texte: 'Il a largement le temps', classe: 'sansImage', non: 'Non : il lui faut presque toute cette distance rien que pour s’arrêter. C’est beaucoup trop juste.' }, { texte: 'C’est trop juste pour s’arrêter', classe: 'sansImage', ok: true }, { texte: 'Il klaxonne et tout va bien', classe: 'sansImage', non: 'Un klaxon n’arrête pas une voiture. Il faut que le conducteur te voie de loin.' }]);
    M.finScene(); Mo.etat.nuitCible = 0; await M.attendre(1.2);
  } },

{ id: 'urgence', tol: 3, titre: 'En cas d’accident', img: I.telephone, bravo: 'Tu sais donner l’alerte !', regle: 'Protéger, alerter, secourir. Le 15 pour le SAMU, le 18 pour les pompiers, le 112 partout en Europe.',
  jouer: async function (M) {
    await M.cadre({ x: 560, y: 300, w: 900, h: 560 });
    var ET = [['p', 'Je me mets à l’abri, loin des voitures, et je ne cours pas sur la route.', 'D’abord, protéger : toi le premier. On ne peut aider personne si on se met en danger.'], ['a', 'Je préviens un adulte, ou j’appelle les secours.', 'Ensuite, alerter : un adulte tout près, ou les secours au téléphone.'], ['s', 'Je reste près du blessé, je lui parle, sans le déplacer.', 'Enfin, secourir : rester là, parler, rassurer. On ne déplace pas un blessé.']];
    M.dire('Un cycliste est tombé dans la rue et ne se relève pas. Que fais-tu, dans l’ordre ? Touche d’abord la première chose à faire.');
    var s = M.scene('<div class="ordre">' + melange(ET).map(function (e) { return '<button type="button" class="carte" data-k="' + e[0] + '"><span class="rang">?</span><span>' + e[1] + '</span></button>'; }).join('') + '</div><p class="fait"></p>'), k = 0;
    while (k < 3) {
      var el = await M.clicScene();
      if (el.dataset.k === ET[k][0]) { el.classList.add('bon', 'pris'); el.querySelector('.rang').textContent = k + 1; s.querySelector('.fait').textContent = ET[k][2]; M.sons.oui(); k++; }
      else { el.classList.add('non'); await M.erreur(ET[k][2]); el.classList.remove('non'); }
    }
    await M.attendre(2.4);
    var APPELS = [['15', 'Le cycliste a très mal et ne peut plus bouger. Compose le numéro du SAMU, les médecins des urgences.', 'le SAMU'], ['18', 'De la fumée sort d’une voiture accidentée. Compose le numéro des pompiers.', 'les pompiers'], ['112', 'Tu es en vacances en Espagne et tu vois un accident. Compose le numéro d’urgence qui marche partout en Europe.', 'le numéro d’urgence européen']];
    for (var q = 0; q < APPELS.length; q++) {
      M.dire(APPELS[q][1]);
      s = M.scene('<div class="telephone"><div><div class="ecranTel" aria-live="polite"></div><div class="clavier">' + [1, 2, 3, 4, 5, 6, 7, 8, 9].map(function (c) { return '<button type="button" data-c="' + c + '">' + c + '</button>'; }).join('') + '<button type="button" class="efface" data-c="x" aria-label="Effacer">←</button><button type="button" data-c="0">0</button><button type="button" class="appel" data-c="ok" aria-label="Appeler">' + '<svg viewBox="0 0 24 24" width="30" height="30" aria-hidden="true"><path d="M6 3h4l2 5-3 2q2 4 5 5l2-3 5 2v4q-9 3-15-6T6 3Z" fill="#fff"/></svg></button></div></div>' +
        '<div class="numeros">' + (q ? '<span><b>15</b>SAMU : les médecins des urgences</span>' : '') + (q > 1 ? '<span><b>18</b>Les pompiers</span>' : '') + '<span style="font-weight:500">Ces numéros sont gratuits. On n’appelle que pour une vraie urgence.</span></div></div>');
      for (;;) {
        var num = await new Promise(function (res, rej) { var ec = s.querySelector('.ecranTel'), n = '';
          function f(e) { var b = e.target.closest('[data-c]'); if (!b) return; var c = b.dataset.c; if (c === 'ok') { if (!n) return; s.removeEventListener('click', f); res(n); return; } if (c === 'x') n = n.slice(0, -1); else if (n.length < 4) { n += c; M.sons.tonalite(+c); } ec.textContent = n; }
          s.addEventListener('click', f); M.suivre(function () { return false; }, true).catch(function (e) { s.removeEventListener('click', f); rej(e); }); });
        if (num === APPELS[q][0]) break;
        if (['15', '17', '18', '112'].indexOf(num) >= 0) await M.info('Le ' + num + ' est bien un numéro d’urgence' + (num === '17' ? ' : celui de la police' : num === '112' ? ', et il marche partout' : '') + '. Mais on cherche ici ' + APPELS[q][2] + '.', 'Presque !');
        else await M.erreur('Le ' + num + ' n’est pas un numéro d’urgence. Rappelle-toi : le 15 pour le SAMU, le 18 pour les pompiers, le 112 partout en Europe.');
        s.querySelector('.ecranTel').textContent = '';
      }
      M.sons.sonnerie(); s.querySelector('.ecranTel').textContent = APPELS[q][0] + ' ✓'; M.dire('Oui ! Le ' + APPELS[q][0] + ', c’est ' + APPELS[q][2] + '.'); await M.attendre(2.2);
    }
    var DIT = [['ou', 'Où je suis : la ville, la rue', 1], ['quoi', 'Ce qui s’est passé', 1], ['midi', 'Ce que j’ai mangé à midi', 0, 'Ce n’est pas utile aux secours. Dis seulement ce qui les aide à venir vite et à bien se préparer.'], ['combien', 'Combien il y a de blessés, et s’ils parlent', 1], ['raccroche', 'Je raccroche vite pour ne pas déranger', 0, 'Surtout pas ! On ne raccroche jamais le premier : on attend que les secours disent qu’on peut raccrocher.']];
    M.dire('Les secours décrochent. Que leur dis-tu ? Touche les trois bonnes réponses.');
    s = M.scene('<div class="ordre">' + melange(DIT).map(function (e) { return '<button type="button" class="carte" data-k="' + e[0] + '"><span class="rang">✓</span><span>' + e[1] + '</span></button>'; }).join('') + '</div>'); k = 0;
    while (k < 3) {
      var e3 = await M.clicScene(), o = DIT.filter(function (x) { return x[0] === e3.dataset.k; })[0];
      if (o[2]) { e3.classList.add('bon', 'pris'); M.sons.oui(); k++; } else { e3.classList.add('non'); await M.erreur(o[3]); e3.classList.remove('non'); e3.classList.add('pris'); }
    }
    await M.attendre(1.4); M.finScene();
  } }
];

Jeu.demarrer({ 4: QUATRE, 7: SEPT, 9: Grands.missions(I) });
})();
