/* « Le marché » de la petite boutique : un échange de cartes, un voisin qui s'installe, des citrons rares. Les règles sont dans marche-regles.js, les dessins dans marche-dessins.js ; boutique.js prête ses outils (o).
 * On demande toujours avant de montrer. Un pari et un avis ne donnent ni tort ni point ; seul un compte se vérifie. Le jeu ne dit jamais quelle façon de faire est la bonne. */
window.EcransMarche = function (o) {
  'use strict';
  var M = window.Marche, D = window.DessinsMarche, I = window.DessinsBoutique, B = window.Boutique, eu = B.eu, $ = o.$, el = o.el, met = o.met, dit = o.dit, son = o.son, typo = o.typo, s1 = o.s1;
  function X() { return o.x(); }
  function N() { return M.MARCHES[o.niv()]; }
  function fort(t, f) { var b = o.bouton('b fort', typo(t), function () { son.clic(); f(); }); b.id = 'ok'; return b; }
  // des réponses côte à côte, ou l'une sous l'autre si elles sont longues : [texte, valeur]
  function choix(l, f, cl) { var d = el('div', cl || 'choix3'); l.forEach(function (q) { var b = o.bouton('b', typo(q[0]), function () { f(q[1], b, q[0]); }); b.dataset.v = q[1]; d.appendChild(b); }); return d; }

  /* ---------- l'ensemble : des acheteurs, des vendeurs, et entre eux le prix ---------- */
  var ENSEMBLE = [['acheteurs', 'Clients', 'Les clients. Chacun a une limite : au-dessus, il garde son argent.'], ['leprix', 'Prix', 'Le prix. Il est entre les deux.'], ['vendeurs', 'Vendeurs', 'Les vendeurs. Chacun a des verres à vendre, et écrit son prix.']];
  function ensemble(toucher) {
    var d = el('div', 'ensemble marche4');
    ENSEMBLE.forEach(function (q, i) { var h = '<span class="rond2 ' + q[0] + '">' + I.ico(q[0]) + '</span><b>' + q[1] + '</b>', b = toucher ? o.bouton('part', h, function () { son.clic(); o.$$('.part', d).forEach(function (p) { p.classList.toggle('vue', p === b); }); dit(q[2]); }, q[1]) : el('div', 'part', h); met(d, i ? el('i', 'signe', '<svg viewBox="0 0 40 24" aria-hidden="true"><path d="M4 12H36M12 4L4 12L12 20M28 4L36 12L28 20" fill="none" stroke="#2b2140" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/></svg>') : null, b); });
    return d;
  }

  /* ---------- la rue à deux stands ---------- */
  var VOISIN = { perso: 'panda', couleur: '#4a8fd9', tenue: { tete: 'casquette' } };
  function etat(prix, reste) { var x = X(), J = window.Joueurs, a = J && J.actif && J.actif(), v = J && J.dessin ? J.dessin(a && a.perso === VOISIN.perso ? { perso: 'lion', couleur: VOISIN.couleur, tenue: VOISIN.tenue } : VOISIN, '', true) : I.client(5); if (!x.vendeur) x.vendeur = I.vendeur(); return [0, 1].map(function (i) { return { prix: eu(prix[i]), verres: x.k, reste: reste[i], vendeur: i ? v : x.vendeur }; }); }
  function planter() {
    var x = X(), n = N().limites.length; $('scene').className = 'rue marche2'; D.choisir(innerHeight - 330 > 1.15 * innerWidth);      // 330 : ce que prennent, au plus, le titre, la phrase et les boutons
    $('scene').innerHTML = D.scene(etat(x.prix, [x.k, x.k]), N().limites.map(court)); o.cadrer([62, D.bas(n)]);
  }
  function court(l) { return eu(l); }
  function placer(a, p) { a.style.transform = 'translate(' + p[0].toFixed(1) + 'px,' + p[1] + 'px)'; }
  function etals(prix, reste) { var g = $('mqEtals'); if (g) g.innerHTML = D.etals(etat(prix, reste)); }
  function matin() { var n = N().limites.length; o.$$('.ach').forEach(function (a, i) { a.setAttribute('class', 'ach'); placer(a, D.chezSoi(n, i)); }); etals(X().prix, [X().k, X().k]); }
  // une journée : chacun marche, un par un, vers le stand qu'il a choisi ; puis f()
  function courir(f) {
    var x = X(), n = N().limites.length, d = M.journee(o.niv(), x.prix, x.k), reste = [x.k, x.k], rang = [0, 0], i = 0, A; x.ph = 'courir'; x.d = d; dit('C’est ouvert ! Toi, ' + eu(d.prix[0]) + '. Lui, ' + eu(d.prix[1]) + '.'); x.jours = (x.jours || []).concat([d.prix]); matin(); A = o.$$('.ach');
    function va() { var q = d.gens[i], a = A[i]; i++; if (typeof q.ou === 'number') { reste[q.ou]--; a.classList.add('servi'); placer(a, D.enFile(n, q.ou, rang[q.ou]++, x.k)); etals(d.prix, reste); } else a.classList.add(q.ou); }
    function fini() { while (i < n) va(); x.ph = 'soir'; o.vider(); f(d); }
    met(o.vider(), o.bouton('b', 'Voir le soir', function () { o.arreter(); fini(); }));
    (function un() { if (i >= n) return o.plusTard(fini, 700); var q = d.gens[i]; va(); if (typeof q.ou === 'number') son.piece(); else son.pose(); o.plusTard(un, n > 6 ? 300 : 480); })();
  }
  // ce que chacun a gagné : verres vendus × prix
  function tableau(d) { return o.bandeau([['toi', 'Toi : ' + d.vendus[0] + ' × ' + eu(d.prix[0]), eu(d.vendus[0] * d.prix[0])], ['lui', 'Lui : ' + d.vendus[1] + ' × ' + eu(d.prix[1]), eu(d.vendus[1] * d.prix[1])]]); }
  function legende() { return el('p', 'signes3', '<span><i class="croix3">×</i>trop cher pour lui</span><span><i class="vide3">' + I.verre + '</i>plus de verre à son prix</span>'); }
  function recette(d) { var v = d.vendus[0], r = d.reste[0]; return !v ? 'Rien vendu aujourd’hui.' : (r ? s1(v, 'verre') + (v > 1 ? ' vendus' : ' vendu') : 'Tout vendu') + ' : ' + eu(v * d.prix[0]) + ' pour toi.'; }
  function raison(d) {
    var p = d.prix, t = recette(d), encore = d.gens.filter(function (g) { return typeof g.ou === 'string' && g.lim >= p[0]; }).length;
    if (d.reste[0]) t += ' Il t’en reste ' + d.reste[0] + ' : ' + (p[0] > p[1] ? 'le voisin est moins cher.' : 'trop cher pour les autres.'); else if (encore) t += ' ' + (encore > 1 ? encore + ' personnes en voulaient' : '1 personne en voulait') + ' encore.'; return t;
  }
  function change(i, d) {      // ce que fait un stand le soir, et pourquoi
    var v = M.envie(o.niv(), d, i), p = eu(M.suivant(o.niv(), d, i)), r = s1(d.reste[i], 'verre');
    return (i ? 'Au tour du voisin. ' : 'La règle : ') + (v < 0 ? (i ? 'Il lui reste ' : 'Il te reste ') + r + ' : ' + (i ? 'il baisse à ' : 'tu baisses à ') + p + '.' : 'Tout vendu, et on en voulait encore : ' + (i ? 'il monte à ' : 'tu montes à ') + p + '.');
  }
  // jour après jour, chacun son tour, jusqu'à ce que plus personne n'ait envie de changer
  function soir(d) {
    var x = X(), niv = o.niv(), z, v, ok; if (M.pose(niv, d)) { son.bien(); return x.apres(d); }
    if (!M.envie(niv, d, x.tour)) { x.garde = x.tour; x.tour = 1 - x.tour; } else x.garde = -1; z = met(o.vider(), tableau(d));
    if (x.auto || x.tour) {
      var i = x.tour, t = change(i, d); x.ph = 'change'; x.prix = x.prix.slice(); x.prix[i] = M.suivant(niv, d, i); x.tour = 1 - i; dit(x.auto ? t : recette(d) + ' ' + t);
      z.appendChild(fort('Le lendemain', function () { o.arreter(); courir(soir); })); return;
    }
    x.ph = 'choisir'; x.mien = (x.mien || 0) + 1; v = x.prix[0]; ok = fort('J’ouvre !', function () { x.prix = [v, x.prix[1]]; x.tour = 1; courir(soir); });
    z.appendChild(o.etiquettes(N().prix, [], function (p) { v = p; matin(); etals([p, x.prix[1]], [x.k, x.k]); })); z.querySelector('.etiq[data-p="' + v + '"]').setAttribute('aria-pressed', 'true');
    if (x.mien > (x.id === 'rares' ? 1 : 2)) met(z, met(el('div', 'choix2'), o.bouton('b', 'Suivre la règle', function () { son.clic(); x.auto = true; x.tour = 0; soir(d); }), ok)); else z.appendChild(ok);
    if (x.id === 'rares' && x.k === N().verres.rare && x.mien > 1 && x.prix[0] === x.hier) return dit('Tu gardes ton prix : c’est ton droit. Les premiers arrivés boivent, les autres repartent. Ton prix demain ?');
    dit(raison(d) + (x.mien > 3 ? M.envie(niv, d, 0) < 0 ? ' Essaie moins cher.' : M.envie(niv, d, 0) > 0 ? ' Essaie plus cher.' : ' Ton prix demain ?' : ' Ton prix demain ?'));
  }

  /* ---------- le prix posé : on compte ---------- */
  function compter(d, f) {
    var x = X(), p = d.prix[0], bon = M.accord(o.niv(), p), faute = 0; x.ph = 'compter'; x.r = bon;
    met(o.vider(), choix(B.melange([bon, bon - 1, bon + 2]).map(function (v) { return [String(v), v]; }), function (v, b) {
      if (v !== bon) { if (!faute++) o.note1(false); x.fautes++; son.oups(); o.secoue(b); b.disabled = true; o.$$('.ach').forEach(function (a, i) { a.classList.toggle('oui', N().limites[i] >= p); }); dit('Compte les étiquettes entourées : ' + eu(p) + ', ou plus.'); return; }
      o.note1(!faute); x.ph = 'compte'; son.bien(); b.classList.add('juste'); o.$$('.ach').forEach(function (a, i) { a.classList.toggle('oui', N().limites[i] >= p); });
      o.plusTard(function () { met(o.vider(), o.niv() > 1 ? courbe(x.jours) : null, fort('Continuer', f)); dit(s1(bon, 'client') + ' d’accord, ' + s1(2 * x.k, 'verre') + '. Rien ne reste, personne n’attend : plus personne ne change son prix.'); }, 700);
    }));
    dit('Le prix ne bouge plus : ' + eu(p) + '. Combien de clients veulent bien payer ' + eu(p) + ' ? Compte les étiquettes.');
  }
  // les deux prix, jour après jour : deux lignes qui se rejoignent
  function courbe(j) {
    var P = N().prix, w = 300, h = 84, n = Math.max(1, j.length - 1), pt = function (i, p) { return (30 + i * (w - 44) / n).toFixed(1) + ' ' + (h - 14 - P.indexOf(p) * (h - 26) / (P.length - 1)).toFixed(1); }, l = function (s, c) { return '<path d="M' + j.map(function (q, i) { return pt(i, q[s]); }).join('L') + '" fill="none" stroke="' + c + '" stroke-width="' + (s ? 4 : 9) + '" stroke-linejoin="round" stroke-linecap="round"/>' + (s ? j.map(function (q, i) { return [0, 1].map(function (k) { var z = pt(i, q[k]).split(' '); return '<circle cx="' + z[0] + '" cy="' + z[1] + '" r="4.500" fill="#fff" stroke="' + (k ? c : '#d99a1a') + '" stroke-width="2.500"/>'; }).join(''); }).join('') : ''); };
    return el('div', 'courbe', '<b>Les prix : un point, un jour</b><svg viewBox="0 0 ' + w + ' ' + h + '" role="img" aria-label="Les deux prix se rejoignent">' + [0, P.length - 1].map(function (k) { return '<text x="0" y="' + (h - 9 - k * (h - 26) / (P.length - 1)) + '" font-size="14">' + typo(eu(P[k])) + '</text>'; }).join('') + l(0, '#d99a1a') + l(1, '#3f7fc4') + '</svg><small><i style="background:#d99a1a"></i>Toi <i style="background:#3f7fc4"></i>Le voisin</small>');
  }

  /* ---------- 8. un voisin arrive ---------- */
  var QUI = [['Les vendeurs', 1], ['Les clients', 2], ['Les deux', 3]];
  function voisin() {
    var x = X(); x.k = N().verres.normal; x.prix = N().debut.slice(); x.tour = 0;
    x.apres = function (d) { compter(d, function () {
      var t = 'Personne n’a choisi ' + eu(d.prix[0]) + ' tout seul !'; if (!x.qui) return o.finir(t); x.ph = 'quidecide';
      met(o.vider(), choix(QUI, function () { son.clic(); o.finir('Les vendeurs écrivent le prix, les clients disent oui ou non. ' + t); })); dit('Au début, tu disais « ' + x.qui + ' ». Et maintenant, qui décide du prix, selon toi ?');
    }); };
    if (o.niv() === 1) return arrivee();
    x.ph = 'vue'; $('scene').className = 'marche3'; $('scene').appendChild(ensemble(true));
    met(o.vider(), choix(QUI, function (v, b, t) { son.clic(); x.qui = t.toLowerCase(); o.attendre(); arrivee(); })); dit('Voici un marché, tout simple. À ton avis, qui décide du prix ?');
  }
  function arrivee() {
    var x = X(), l = N().limites[0]; planter(); x.ph = 'lire'; o.$$('.ach')[0].classList.add('oui');
    met(o.vider(), fort('Compris !', function () { o.$$('.ach')[0].classList.remove('oui'); ou(); }));
    dit('Voici les clients. L’étiquette dit le plus qu’ils veulent payer. Lapin : ' + eu(l) + ', pas plus.');
  }
  function ou() {
    var x = X(); x.ph = 'pari';
    met(o.vider(), choix([['Chez moi', 0], ['Chez lui', 1], ['Moitié, moitié', 2]], function (v) { son.clic(); x.pari = v; dit('Regarde où ils vont.'); courir(function (d) { x.vu = d; suite1(d); }); }));
    dit('Un voisin vend la même limonade ! Toi, ' + eu(x.prix[0]) + '. Lui, ' + eu(x.prix[1]) + '. Où iront les gens ?');
  }
  function suite1(d) {
    var x = X(); x.ph = 'effet'; met(o.vider(), tableau(d), legende(), fort('Et demain ?', function () { soir(d); }));
    dit((x.pari === 1 ? 'Bien vu ! ' : 'Surprise ! ') + 'Même limonade, moins chère : on va d’abord chez lui. Il te reste ' + s1(d.reste[0], 'verre') + '. Ton but : tout vendre !');
  }

  /* ---------- 9. les citrons rares, puis (moyen, difficile) les citrons partout ---------- */
  function rares() {
    var x = X(), p = M.equilibre(o.niv(), 2 * N().verres.normal); x.k = N().verres.normal; x.prix = [p, p]; x.tour = 0; x.hier = p; planter(); x.ph = 'pari';
    x.k = N().verres.rare; etals(x.prix, [x.k, x.k]); $('scene').classList.add('gel');
    parier('Il a gelé, les citrons sont rares ! Mêmes clients, mais ' + (x.k > 1 ? x.k + ' verres' : 'un seul verre') + ' par stand, au lieu de ' + N().verres.normal + '. Que va faire le prix ?', function () {
      courir(function (d) { x.ph = 'effet'; met(o.vider(), tableau(d), legende(), fort('Et demain ?', function () { soir(d); })); dit((d.vide > 1 ? d.vide + ' personnes voulaient' : '1 personne voulait') + ' payer ' + eu(p) + ', et il n’y a plus de verre. Que feras-tu demain ?'); });
    });
    x.apres = function (d) {
      var q = d.prix[0]; x.ph = 'monte'; met(o.vider(), tableau(d), o.niv() === 1 ? fort('Et maintenant ?', function () { compter(d, juste); }) : fort('Et ceux qui n’en ont pas ?', juste));
      dit(verdict(1) + 'Le prix est monté de ' + eu(p) + ' à ' + eu(q) + '. Peu de verres : ils vont à ceux qui veulent bien payer plus.');
    };
  }
  function parier(t, f) { met(o.vider(), choix([['Monter', 1], ['Ne pas bouger', 0], ['Baisser', -1]], function (v) { son.clic(); X().pari = v; f(); })); dit(t); }
  function verdict(v) { var p = X().pari; return p === v ? 'Bien vu ! ' : 'Tu avais dit « ' + (p > 0 ? 'monter' : p < 0 ? 'baisser' : 'ne pas bouger') + ' ». Eh non ! '; }
  // un avis, sans note : chaque façon de partager aide quelqu'un et en laisse un autre
  var FACONS = [['À qui paie le plus', 'prix', 'Celui qui y tient très fort peut en avoir. Mais celui qui a peu d’argent repart sans rien.'],
    ['Au premier arrivé', 'file', 'Riche ou non, chacun peut faire la queue. Mais celui qui arrive tard repart sans rien.'],
    ['Un peu pour chacun', 'part', 'Tout le monde goûte. Mais personne n’a un vrai verre.']];
  function juste() {
    var x = X(), z = o.vider(), l, suite; x.ph = 'avis'; x.lus = 0; suite = fort('Continuer', function () { if (o.niv() === 1) finRares(); else partout(); }); suite.hidden = true;
    l = choix(FACONS.map(function (f) { return [f[0], f[1]]; }), function (v, b) { son.clic(); x.lus++; o.$$('.b', l).forEach(function (q) { q.setAttribute('aria-pressed', String(q === b)); }); dit(FACONS.filter(function (f) { return f[1] === v; })[0][2], x.lus === 1 ? 'Écoute aussi les autres façons.' : ''); suite.hidden = false; });
    l.classList.add('avis3'); met(z, l, suite); dit('Peu de verres, beaucoup d’envies. Comment les partager, toi ?', 'Il n’y a pas une seule bonne réponse.');
  }
  function partout() {
    var x = X(), p = M.equilibre(o.niv(), 2 * N().verres.normal); x.k = N().verres.plein; x.prix = [p, p]; x.tour = 0; x.auto = false; x.mien = 1; x.jours = []; planter(); x.ph = 'pari';
    x.apres = function (d) { x.ph = 'baisse'; met(o.vider(), tableau(d), fort('Un dernier compte', prevoir)); dit(verdict(-1) + 'De ' + eu(p) + ' à ' + eu(d.prix[0]) + '. Il y a plus de verres : pour tout vendre, il faut plus de clients d’accord.'); };
    parier('L’année d’après, des citrons partout ! ' + x.k + ' verres par stand, et l’on repart de ' + eu(p) + '. Que va faire le prix ?', function () { courir(soir); });
  }
  // prévoir sans regarder les jours passer : il suffit de compter les étiquettes
  function prevoir() {
    var x = X(), T = N().total, bon = M.equilibre(o.niv(), T), P = N().prix, i = P.indexOf(bon), autres = P.filter(function (p, k) { return Math.abs(k - i) === 1 || k === i + 2; }), faute = 0; autres = autres.slice(0, 1).concat(autres.slice(-1)); x.ph = 'prevoir'; x.r = bon; matin(); x.k = T / 2; etals(x.prix, [x.k, x.k]); o.$$('.etal').forEach(function (e) { e.classList.add('sansprix'); });
    met(o.vider(), choix(B.melange([bon].concat(autres)).map(function (p) { return [eu(p), p]; }), function (p, b) {
      o.$$('.ach').forEach(function (a, k) { a.classList.toggle('oui', N().limites[k] >= p); });
      if (p !== bon) { var c = M.accord(o.niv(), p); if (!faute++) o.note1(false); x.fautes++; son.oups(); o.secoue(b); b.disabled = true; dit('À ' + eu(p) + ', ' + s1(c, 'client') + ' d’accord pour ' + T + ' verres. ' + (c < T ? 'Il en resterait.' : 'Il en manquerait.')); return; }
      o.note1(!faute); x.ph = 'prevu'; son.bien(); b.classList.add('juste'); o.plusTard(function () { met(o.vider(), fort('Continuer', finRares)); dit('À ' + eu(bon) + ', ' + T + ' clients d’accord, ' + T + ' verres. Tu l’as trouvé en comptant !'); }, 700);
    })); dit('Et avec ' + T + ' verres en tout, quel prix pour tout vendre, sans que personne n’attende ? Compte les étiquettes.');
  }
  function finRares() { o.finir(o.niv() === 1 ? 'Rare et très demandé : plus cher.' : 'Dans la vraie vie, d’autres choses comptent aussi : la loi, le goût, la distance, l’habitude.'); }

  /* ---------- 7. un échange ---------- */
  function troc() { X().k = 0; tour(); }
  // jamais le même animal que l'enfant en face de lui
  function autre(T) { var J = window.Joueurs, a = J && J.actif && J.actif(), P = { Lapin: 'lapin', Chat: 'chat', Ours: 'ours', Renard: 'renard', Hibou: 'hibou' }; function un(g) { return a && a.perso === P[g.nom] ? Object.assign({}, g, { nom: 'Panda', qui: 5 }) : g; } return T.gens ? Object.assign({}, T, { gens: T.gens.map(un) }) : un(T); }
  function tour() {
    var x = X(), id = M.TOURS[o.niv()][x.k], T = autre(M.TROCS[id]); x.t = id; x.T = T; x.moi = T.moi.slice(); x.a = x.de = null; x.gens = T.gens ? T.gens.map(function (g) { return { qui: g.qui, nom: g.nom, main: g.main.slice() }; }) : [{ qui: T.qui, nom: T.nom, main: T.lui.slice() }];
    if (!x.vendeur) x.vendeur = I.vendeur(); table(); ({ deux: deux, inegal: deux, un: un, libre: libre, detour: detour })[id]();
  }
  function prochain(t) { return fort(X().k === M.TOURS[o.niv()].length - 1 ? 'Terminer' : t || 'Un autre échange', function () { var x = X(); if (x.k === M.TOURS[o.niv()].length - 1) return o.finir('Tu sais regarder un échange des deux côtés.'); x.k++; o.attendre(); tour(); }); }
  function table(gain) {
    var x = X(), s = $('scene'), t = el('div', 'troc2 t' + x.gens.length); s.className = 'troc'; s.innerHTML = '';
    function cote(nom, dessin, main, cl, k) {
      var c = el('div', 'cote3 ' + cl), z = el('div', 'cartes3'), n = M.images(main), vu = {};
      main.slice().sort().forEach(function (q, i) { var b = x.libre ? el('button', 'prend', D.carte(q)) : el('span', 'prend', D.carte(q)), P = [k, q, i].join(); if (x.libre) { b.type = 'button'; b.setAttribute('aria-label', D.nom(q) + ', ' + nom); b.setAttribute('aria-pressed', String((k < 0 ? x.a : x.de) === P)); b.onclick = function () { if (k < 0) x.a = P; else x.de = P; son.clic(); table(); proposer(); choisie(); }; } b.dataset.c = q; b.dataset.k = k; if (vu[q]) b.classList.add('double'); vu[q] = 1; z.appendChild(b); });
      met(c, el('div', 'qui3', dessin + '<b>' + nom + '</b>'), z, el('p', 'nb3' + (gain && gain[k + 1] ? ' ' + (gain[k + 1] > 0 ? 'gagne3' : 'perd3') : ''), '<b>' + n + '</b> ' + (n > 1 ? 'images différentes' : 'image, en double'))); return c;
    }
    t.appendChild(cote('Toi', x.vendeur, x.moi, 'moi', -1)); met(t, el('i', 'fleche3', '<svg viewBox="0 0 60 44" aria-hidden="true"><path d="M6 14H52M42 4L53 14L42 24M54 32H8M18 22L7 32L18 42" fill="none" stroke="#2f7d55" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/></svg>'));
    x.gens.forEach(function (g, k) { t.appendChild(cote(g.nom, I.client(g.qui), g.main, 'lui', k)); }); s.appendChild(t);
  }
  // la phrase dit toujours ce que l'on tient, jamais le refus d'avant
  function choisie() { var x = X(), a = x.a && D.nom(x.a.split(',')[1]), d = x.de && D.nom(x.de.split(',')[1]); dit(a && d ? 'Tu donnes ' + a + ', tu prends ' + d + ' ?' : a ? 'Tu donnes ' + a + '. Et tu prends quoi ?' : 'Tu prends ' + d + '. Et tu donnes quoi ?'); }
  // les cartes changent de main, sous les yeux
  function faire(k, donne, prend) {
    var x = X(), g = x.gens[k], r = M.echange(x.moi, g.main, donne, prend), gain = [r.gainA]; gain[k + 1] = r.gainB;
    function vole(c, de, vers) { var a = document.querySelector('.prend[data-c="' + c + '"][data-k="' + de + '"]'), z = o.$$('.cartes3')[vers + 1]; if (a && z) o.voler(D.carte(c), a.getBoundingClientRect(), z); }
    donne.forEach(function (c) { vole(c, -1, k); }); prend.forEach(function (c) { vole(c, k, -1); }); x.moi = r.a; g.main = r.b; x.a = x.de = null; son.bien(); table(gain); return r;
  }
  function liste(l) { return l.map(D.nom).join(' et '); }
  function deux() {
    var x = X(), T = x.T, nom = T.nom, in2 = x.t === 'inegal'; x.libre = false; table(); x.ph = 'pari';
    met(o.vider(), choix([['Toi', 0], [nom, 1], ['Vous deux', 2]], function (v) {
      son.clic(); x.pari = v; x.ph = 'echanger'; met(o.vider(), fort('On échange !', function () {
        faire(0, T.donne, T.prend); x.ph = 'echange'; o.vider(); o.plusTard(function () {
          if (in2) return avis(); met(o.vider(), prochain()); dit((v === 2 ? 'Bien vu ! ' : 'Regarde : ') + 'chacun a maintenant deux images différentes. Pas une carte de plus, et pourtant vous êtes contents tous les deux.'); }, 700);
      })); dit('Voyons si tu as raison. Échangez !');
    })); dit(in2 ? nom + ' te donne ' + liste(T.prend) + '. Toi, tu donnes ' + liste(T.donne) + '. Qui sera content ?' : 'Tu as deux soleils. ' + nom + ' a deux lunes. Vous échangez une carte. Qui sera content ?');
  }
  function avis() {
    var x = X(), z = o.vider(), l, suite = prochain(); suite.hidden = true; x.ph = 'avis';
    l = choix([['Oui', 'oui'], ['Non', 'non'], ['Ça dépend', 'ca']], function (v, b) { son.clic(); o.$$('.b', l).forEach(function (q) { q.setAttribute('aria-pressed', String(q === b)); }); suite.hidden = false;
      dit({ oui: 'Vous avez dit oui tous les deux, et chacun y gagne. Mais ' + X().T.nom + ' pourrait dire : « Pourquoi moins que toi ? »', non: 'Tu gagnes plus que lui. Pourtant, sans cet échange, il aurait une image de moins.', ca: 'De quoi ? Savait-il ce que valent ses cartes ? Pouvait-il dire non ?' }[v], 'Demande à quelqu’un ce qu’il en pense.'); });
    l.classList.add('avis3'); met(z, l, suite); dit('Tu gagnes deux images, ' + x.T.nom + ' en gagne une. Vous avez dit oui tous les deux. Est-ce juste ?', 'Il n’y a pas une seule bonne réponse.');
  }
  function un() {
    var x = X(), T = x.T, faute = 0; x.libre = false; table(); x.ph = 'pour';
    met(o.vider(), choix([['Pour vous deux', 0], ['Pour lui seulement', 1]], function (v, b) {
      if (!v) { if (!faute++) o.note1(false); x.fautes++; son.oups(); o.secoue(b); b.disabled = true; dit('Et toi, après ? Deux soleils, et plus d’étoile.'); return; }
      o.note1(!faute); x.ph = 'dit-non'; faire(0, T.donne, T.prend); met(o.vider(), prochain()); dit('Oui ! Voilà ce que cela ferait : lui gagne une image, toi tu en perds une. Tu as le droit de dire non.');
    }, 'choix2')); dit(T.nom + ' te donne un soleil contre ton étoile. Est-ce un bon échange ?');
  }
  function libre() { var x = X(); x.libre = true; x.faux = 0; x.ph = 'trouver'; table(); proposer(); dit('À toi ! Touche une carte à donner, puis une carte à prendre. ' + x.gens[0].nom + ' doit être content aussi.'); }
  function detour() { var x = X(); x.libre = true; x.faux = 0; x.ph = 'trouver'; table(); proposer(); dit('Tu cherches la lune. Chacun veut une image qu’il n’a pas. Touche ta carte, puis celle que tu prends.'); }
  function proposer() {
    var x = X(), b = fort('Je propose', function () {
      var a = x.a.split(','), d = x.de.split(','), k = +d[0], g = x.gens[k], r = M.echange(x.moi, g.main, [a[1]], [d[1]]), t;
      if (r.gainB <= 0) { t = g.nom + ' dit non : ' + (a[1] === d[1] ? 'c’est la même carte.' : g.main.indexOf(a[1]) >= 0 ? 'il a déjà ' + D.nom(a[1]) + '.' : 'il n’a ' + D.nom(d[1]) + ' qu’une fois.'); if (x.t === 'detour' && !x.faux) t += ' Qui voudrait ton soleil ?'; }
      else if (x.t === 'libre' && r.gainA <= 0) t = g.nom + ' veut bien. Mais toi, tu n’as ' + D.nom(a[1]) + ' qu’une fois : tu n’y gagnes rien.';
      if (t) { if (!x.faux && x.t === 'libre') o.note1(false); x.faux++; x.fautes++; son.oups(); o.secoue(o.$$('.cote3')[k + 1]); x.a = x.de = null; table(); proposer(); dit(t); return; }
      if (x.t === 'libre') { o.note1(!x.faux); x.libre = false; faire(k, [a[1]], [d[1]]); x.ph = 'trouve'; met(o.vider(), prochain()); dit('Bravo ! Chacun a donné une carte en double, et reçu une nouvelle.'); return; }
      if (x.moi.concat([d[1]]).indexOf('lune') < 0) { faire(k, [a[1]], [d[1]]); proposer(); dit(g.nom + ' dit oui ! Tu as une étoile. Elle peut servir à avoir la lune.'); return; }
      x.libre = false; faire(k, [a[1]], [d[1]]); x.ph = 'trouve'; met(o.vider(), prochain()); dit('Tu as la lune, avec un détour ! Avec de l’argent, plus besoin que Renard veuille justement ta carte.'.replace('Renard', x.gens[0].nom));
    }); b.disabled = !(x.a && x.de); met(o.vider(), b);
  }
  return { troc: troc, voisin: voisin, rares: rares, ensemble: function () { return ensemble(false); } };
};
