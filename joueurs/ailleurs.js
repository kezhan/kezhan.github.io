/* Les points dans les jeux qui ne ressemblent pas aux autres : Académia et l'Île aux Mots (chacun a ses propres enfants) et les calendriers de l'avent.
 *   <script src="../joueurs/joueurs.js"></script> puis <script src="../joueurs/ailleurs.js"></script>, après les scripts du jeu.
 * L'Île aux Mots charge joueurs.js depuis js/noyau.js, et joueurs.js appelle ce fichier.
 * Le jeu n'est pas modifié : on écoute ses propres fonctions. S'il manque quelque chose ici, il se joue comme avant, sans points.
 *
 * À qui vont les points : au joueur qui a le même prénom que l'enfant de ce jeu. Sinon on le demande une fois, et on le retient (joueurs-liens).
 * Combien (Joueurs.recompenser) : une réussite nouvelle 5 (3 dès 9 ans), une seule fois ; une réussite refaite 1, deux fois par jour au plus.
 *   Académia         une notion apprise, un badge de Gardien : nouvelles ; une étoile de badge, un badge regagné, un autocollant : 1 ; un combat gagné : refait
 *   L'Île aux Mots   un jeu réussi pour la première fois (6 étoiles sur 10), un niveau de plus : nouveaux ; un autocollant (5 étoiles) : 1 ; un jeu réussi encore : refait
 *   Calendriers      une fenêtre ouverte : 1, une seule fois
 * Une erreur sur une notion ou un mot acquis enlève 1 point (Joueurs.faute, cinq par jour au plus) ; apprendre ne coûte jamais rien.
 * Le niveau : Académia et l'Île disent où en est l'enfant (Joueurs.situer, Joueurs.resultat) ; en retour, ils commencent à son niveau, pas à son âge.
 * Ce que l'enfant avait gagné avant les points est converti une fois, au même tarif, et montré dans un écran cadeau (offrir). On ne fait que lire la partie :
 * badges, étoiles et autocollants restent dans le jeu. joueurs-acquis-ID retient ce qui est payé : { jeu: { récompense: combien } }. */
(function () {
  'use strict';
  var J = window.Joueurs; if (!J || !J.possible || !J.recompenser) return;
  var LIENS = 'joueurs-liens', refus = {}, ouverte = false;
  function norme(s) { return String(s || '').trim().toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, ''); }
  var STYLE = '<style>.f{position:absolute;inset:0;display:flex;align-items:center;justify-content:center;padding:12px;background:rgba(20,24,50,.8);font:700 19px/1.2 "Baloo 2",Nunito,system-ui,sans-serif;color:#1d2340}.b{box-sizing:border-box;max-width:680px;max-height:100%;overflow:auto;padding:20px;border-radius:26px;background:#fff8ec;text-align:center}'
      + 'h2{margin:0 0 14px;font-size:25px;line-height:1.15}.g{display:flex;flex-wrap:wrap;justify-content:center;gap:12px;margin-bottom:14px}button{font:inherit;color:inherit;cursor:pointer;min-height:48px;border:3px solid #1d2340;border-radius:20px;background:#fff;padding:8px 18px}.g button{width:128px;padding:10px 6px}.g i{display:block;width:70px;height:78px;margin:0 auto 4px;font:800 54px/78px system-ui}.g svg{width:100%;height:100%}'
      + 'button:focus-visible{outline:4px solid #f2a52b;outline-offset:2px}@media(max-height:420px){.b{padding:12px}h2{font-size:20px;margin-bottom:8px}.g{margin-bottom:8px}.g i{width:50px;height:56px;line-height:56px}}ol{list-style:none;margin:0;padding:0;width:100%}li{display:flex;align-items:center;gap:12px;padding:7px 4px;border-bottom:2px solid #eadfc8;text-align:left}li span:first-child{font-size:30px;line-height:1}li span:nth-child(2){flex:1}p{margin:0;width:100%}.t{font-size:32px}.n{font-size:17px;font-weight:600}@media(max-height:420px){ol{display:grid;grid-template-columns:1fr 1fr;column-gap:20px}li{padding:4px;font-size:17px}li span:first-child{font-size:22px}.t{font-size:26px}.n{font-size:15px}.g{gap:4px}}</style>';
  function lier(cle, id) { var l = J.lire(LIENS, {}); l[cle] = id; J.ecrire(LIENS, l); return id; }
  function trouver(o) {      // o : { cle, nom, academia } ; l'identifiant du joueur, ou ''
    if (o.joueur && J.un(o.joueur)) return o.joueur;
    var l = J.lire(LIENS, {})[o.cle], tous = J.liste(), j; if (l && J.un(l)) return l;
    j = tous.filter(function (x) { return o.academia && x.academia === o.academia; })[0] || tous.filter(function (x) { return norme(x.nom) === norme(o.nom); })[0];
    return j ? lier(o.cle, j.id) : '';
  }

  /* Payer des récompenses : [{ k: son nom, n: combien l'enfant en a (1), p: points chacune, m: motif, i: image }]. Seul ce qui dépasse le déjà payé compte.
   * Une ligne au livre par motif ; rend { total, habit, lignes: [{ m, i, n, p }] }, ou null s'il n'y a rien. */
  function nouvelle(id, jeu) { return J.valeur(J.un(id), jeu); }
  function verser(id, jeu, liste) {
    var cle = 'joueurs-acquis-' + id, tous = J.lire(cle, {}), k, par = {}, r = { total: 0, habit: 0, lignes: [] }; if (!tous || Array.isArray(tous)) tous = {};
    k = tous[jeu] = tous[jeu] && typeof tous[jeu] === 'object' ? tous[jeu] : {};
    liste.forEach(function (x) {
      var n = Math.floor(x.n === undefined ? 1 : +x.n || 0), du = n - (+k[x.k] || 0); if (!(du > 0)) return;
      k[x.k] = n; if (!par[x.m]) r.lignes.push(par[x.m] = { m: x.m, i: x.i, n: 0, p: 0 }); par[x.m].n += du; par[x.m].p += du * x.p;
    });
    if (!r.lignes.length || !J.ecrire(cle, tous)) return null;
    r.lignes.forEach(function (l) { var x = J.mouvement(id, l.p, 'jeu', NOMS[jeu] + ' : ' + (l.n > 1 ? l.n + ' ' + accorder(l.m, l.n) : l.m), { j: jeu }); if (x) { r.total += x.p; r.habit = x.habit || r.habit; } });
    return r.total ? r : null;
  }
  var NOMS = { academia: 'Académia', 'ile-aux-mots': "L'Île aux Mots", 'calendriers-avent': 'Calendrier de l’avent' };
  // en jouant : tout ce qui vient d'être gagné, en une seule annonce
  function payer(id, jeu, liste) { var r = verser(id, jeu, liste); if (r) J.annoncer(J.un(id), r.total, r.habit); return r; }
  // les récompenses d'avant les points : une seule fois par enfant du jeu (cle), avec un écran qui dit ce que chacune rapporte
  function offrir(id, jeu, cle, liste) {
    if (!id || ouverte || !document.body || (J.lire('joueurs-acquis-' + id, {})[jeu] || {})['repris:' + cle]) return;
    var r = verser(id, jeu, liste.concat({ k: 'repris:' + cle, p: 0, m: '' })), j = J.un(id), f, ol; if (!r) return;
    f = fenetre('Bravo ' + j.nom + ' ! Tes récompenses te donnent des points', 'Super !', function () { J.annoncer(j, r.total, r.habit); montrer(); });
    f.querySelector('.g').innerHTML = '<ol></ol><p class="t"></p><p class="n">Tu gardes tout ce que tu as gagné.</p>'; ol = f.querySelector('ol');
    r.lignes.forEach(function (l) { if (!l.p) return; var li = document.createElement('li'); [l.i, l.n + ' ' + accorder(l.m, l.n), '+' + l.p].forEach(function (s) { var e = document.createElement('span'); e.textContent = s; li.appendChild(e); }); ol.appendChild(li); });
    f.querySelector('.t').textContent = '+' + r.total + (r.total > 1 ? ' points' : ' point'); f.querySelector('.tard').focus();
  }
  function accorder(m, n) { return n < 2 ? m : m.split(' de ').map(function (p, i) { return i ? p : p.split(' ').map(function (w) { return /[sx]$/.test(w) || w === 'plus' ? w : /e(a)?u$/.test(w) ? w + 'x' : w + 's'; }).join(' '); }).join(' de '); }

  // une fenêtre par-dessus le jeu : un titre, une place (.g), un bouton
  function fenetre(titre, bouton, apres) {
    var v = document.createElement('div'), r; ouverte = true; v.style.cssText = 'position:fixed;inset:0;z-index:2147482000'; r = v.attachShadow ? v.attachShadow({ mode: 'open' }) : v;
    r.innerHTML = STYLE + '<div class="f"><div class="b" role="dialog" aria-modal="true" aria-labelledby="h"><h2 id="h"></h2><div class="g"></div><button type="button" class="tard"></button></div></div>';
    r.querySelector('h2').textContent = titre; r.querySelector('.tard').textContent = bouton; r.fermer = function () { v.remove(); ouverte = false; };
    r.querySelector('.tard').onclick = function () { r.fermer(); apres(); }; document.body.appendChild(v); return r;
  }

  // « Pour qui sont les points ? » : une fois par enfant ; « Plus tard » laisse jouer sans points jusqu'à la prochaine visite
  function demander(o, dossier, apres) {
    if (trouver(o)) { apres(); return; }
    if ( refus[o.cle] || ouverte || !document.body) return;
    var l = J.liste(), r;
    if (!l.length && o.age) { var n = J.creer({ nom: o.nom, age: o.age, perso: J.PERSOS[0][0], couleur: J.COULEURS[0], academia: o.academia }); if (n) { lier(o.cle, n.id); apres(); } return; }      // le premier joueur de l'appareil : c'est lui
    r = fenetre(!l.length ? 'Crée ton personnage pour gagner des points !' : o.age ? 'Pour qui sont les points de ' + o.nom + ' ?' : 'Qui joue ? Touche ton personnage.', 'Plus tard', function () { refus[o.cle] = 1; });
    function choix(dessin, nom, faire) { var b = document.createElement('button'), i = document.createElement('i'), s = document.createElement('span'); b.type = 'button'; if (dessin) i.innerHTML = dessin; else i.textContent = '+'; s.textContent = nom; b.appendChild(i); b.appendChild(s); b.onclick = function () { r.fermer(); var j = faire(); montrer(); apres(); if (j && !ouverte) J.annoncer(j, 0, 0); }; r.querySelector('.g').appendChild(b); return b; }
    l.forEach(function (j) { choix(J.dessin(j, 'tete'), j.nom, function () { lier(o.cle, j.id); return j; }); });
    if (l.length < 8) choix('', o.age ? o.nom : 'Nouveau', function () {
      if (!o.age) { location.href = J.ICI + '?jeu=' + dossier; return; }
      var n = J.creer({ nom: o.nom, age: o.age, perso: J.PERSOS[l.length % 8][0], couleur: J.COULEURS[l.length % 6], academia: o.academia }); if (n) { lier(o.cle, n.id); return n; }
    });
    r.querySelector('.g button').focus();
  }
  function envelopper(nom, avec) {      // la fonction du jeu, puis la nôtre ; une erreur de notre côté ne l'arrête jamais
    var f = window[nom]; if (typeof f !== 'function') return;
    window[nom] = function () {
      var a = arguments, suite = null, r; try { suite = avec.apply(null, a); } catch (e) { /* sans points */ }
      r = f.apply(this, a); if (suite) try { suite(r); } catch (e) { /* sans points */ } return r;
    };
  }
  function solde(id) { var s = id ? J.compte(id).solde : 0; return id ? ' · ' + s + (s > 1 ? ' points' : ' point') : ''; }
  var montrer = function () { };

  /* ---------- Académia ---------- */
  if (typeof E === 'object' && typeof P === 'function' && typeof noterCombat === 'function') {
    var gardien = function (p) { p = p || P(); return p ? { cle: 'academia:' + p.id, nom: p.nom, age: p.age, academia: p.id } : null; };
    var badges = function (p, id) {      // les badges, leurs étoiles (une à trois), les autocollants du sac
      var l = [], a = p.album && p.album.autocollants;
      Object.keys(p.regions || {}).forEach(function (k) {
        var s = p.regions[k] || {}; if (!(s.badges > 0)) return;
        l.push({ k: 'badge:' + k, p: nouvelle(id), m: 'badge', i: '🏅' }, { k: 'encore:' + k, n: s.badges - 1, p: 1, m: 'badge regagné', i: '🎖️' }, { k: 'etoiles:' + k, n: Math.min(3, s.etoiles || 0), p: 1, m: 'étoile de badge', i: '⭐' });
      });
      return l.concat({ k: 'autocollants:' + p.id, n: Array.isArray(a) ? a.length : 0, p: 1, m: 'autocollant', i: '🦄' });
    };
    var anciennes = function () {
      var p = P(), g = gardien(p), id = g && trouver(g); if (!id) return;
      offrir(id, 'academia', p.id, badges(p, id).concat(Object.keys(p.maitrise || {}).filter(function (n) { return (p.maitrise[n] || {}).valide; }).map(function (n) { return { k: 'notion:' + n, p: nouvelle(id), m: 'notion apprise', i: '💡' }; })));
    };
    var presenter = function () { return function () { var g = gardien(); if (g) setTimeout(function () { demander(g, 'academia', anciennes); }, 50); }; };
    envelopper('choisirProfil', presenter);
    // l'enfant avance : les essais plus loin et les révisions partent de ce qu'il a prouvé savoir, pas de son âge
    var age = window.ageDuJour, haut = function (p) { return Object.keys(p.maitrise || {}).reduce(function (m, n) { var d = (p.maitrise[n] || {}).valide && notionDe(n); return d && !d.decouverte ? Math.max(m, ageMin(d)) : m; }, 0); }, leve = false;
    if (typeof age === 'function') {
      window.ageDuJour = function (p) { return leve && p ? Math.max(age(p), haut(p)) : age(p); };
      ['cibleSaut', 'notionARevoir', 'progresMatiere'].forEach(function (nom) { var f = window[nom]; if (typeof f === 'function') window[nom] = function () { var l = leve; leve = true; try { return f.apply(this, arguments); } finally { leve = l; } }; });
    }
    envelopper('noter', function (q, juste) {
      var p = P(), n = q && q.notion, su = function () { var e = p && p.maitrise[n]; return !!(e && e.valide); }, avant = su(), prouvee = avant && p.maitrise[n].ok >= 3;
      if (prouvee && !juste && !q.genere) { var qui = trouver(gardien(p)), quoi = notionDe(n); if (qui) J.faute(qui, 'academia', 'Académia : erreur sur « ' + (quoi && quoi.titre || n) + ' », déjà appris'); }
      return function () { if (n && !avant && su()) { var d = notionDe(n), id = trouver(gardien(p)); if (id) payer(id, 'academia', [{ k: 'notion:' + n, p: nouvelle(id), m: d && d.titre || 'notion apprise' }]); if (id && d && !d.decouverte) J.situer(id, 'academia', ageMin(d) + 0.5, 2); } };
    });
    envelopper('noterCombat', function (e) {
      return function () { var p = P(), id = p && trouver(gardien(p)); if (!id || !e || !e.gagne) return; if (!payer(id, 'academia', badges(p, id))) J.recompenser(id, 'academia', '', 'Académia : un combat gagné'); };
    });
    montrer = function () {      // sur l'accueil, chaque partie dit les points de l'enfant
      var l = document.querySelectorAll('#profils .profil'), tous = Object.keys(E.profils).map(function (k) { return E.profils[k]; });
      [].forEach.call(l, function (b) { var nom = b.querySelector('b'), s = b.querySelector('small'), p = nom && tous.filter(function (x) { return x.nom === nom.textContent; })[0], t = p && solde(trouver(gardien(p))); if (!t || !s) return; var x = s.querySelector('.pts-joueur') || s.appendChild(document.createElement('span')); x.className = 'pts-joueur'; x.textContent = t; });
    };
    envelopper('ouvrirAccueil', function () { return montrer; }); montrer();
  }

  /* ---------- l'Île aux Mots ---------- */
  if (typeof S === 'object' && S && S.prof && typeof kidName === 'function' && typeof finish === 'function') {
    var explorateur = function (k) { return { cle: 'ile-aux-mots:' + k, nom: kidName(k), joueur: S.joueur }; };
    // une partie par joueur : ce qui était payé l'était sous le nom d'un des deux anciens profils, on garde ce nom
    var profil = function (k) { if (!S.joueur) return k; var f = J.lire('joueurs-acquis-' + S.joueur, {})['ile-aux-mots'] || {}; return 'repris:p4' in f && !('repris:p7' in f) ? 'p4' : 'p7'; };
    J.points = function () { };      // depuis la version 1.6, le jeu verse lui-même 4 points au joueur actif à chaque partie : c'est ce fichier qui paie, une seule fois et au bon enfant
    var collants = function (k) { return { k: 'autocollants:' + profil(k), n: Math.floor((+S.prof[k].stars || 0) / 5), p: 1, m: 'autocollant', i: '🦄' }; };
    var anciens = function () {
      var kid = S.kid, id = trouver(explorateur(kid)), l, p = S.prof[kid]; if (!id) return; l = [collants(kid)];
      Object.keys(p.scores || {}).forEach(function (a) { if ((p.scores[a] || {}).done > 0) l.push({ k: a, p: nouvelle(id), m: 'jeu réussi', i: '🏆' }); });
      Object.keys(p.levels || {}).forEach(function (a) { var m = ACTS.filter(function (x) { return x.id === a; })[0], n = m && m.start && m.start[kid] || (bases || LEVEL_START)[kid]; while (++n <= p.levels[a]) l.push({ k: a + ':niveau' + n, p: nouvelle(id), m: 'niveau de plus', i: '🚀' }); });
      offrir(id, 'ile-aux-mots', profil(kid), l);
    };
    window.PaquetPour = function () { return trouver(explorateur(S.kid)); };      // le paquet de cartes va au même enfant que les points
    // un jeu de l'Île jamais ouvert commence au niveau de l'enfant ; ensuite, l'Île monte et descend toute seule (adjustLevel)
    var bases = { p4: LEVEL_START.p4, p7: LEVEL_START.p7 }, niveler = function () { ['p4', 'p7'].forEach(function (k) { var id = trouver(explorateur(k)), f = id && J.force(id); if (id) LEVEL_START[k] = f < 5 ? 1 : f < 6.5 ? 2 : f < 8.5 ? 3 : 4; }); };
    envelopper('openAct', function () { return function () { demander(explorateur(S.kid), 'ile-aux-mots', anciens); }; });
    envelopper('finish', function () {
      var g = G;
      return function () {
        var id = g && trouver(explorateur(g.kid)), sc = g && S.prof[g.kid].scores[g.act], n = g ? g.rounds.length : 0, bon = g ? g.rounds.filter(function (r) { return r.ok; }).length / (n || 1) : 0;
        if (id && n >= 5 && (bon >= 0.8 || bon < 0.5)) { J.resultat(bon >= 0.8, 'ile-aux-mots', id); niveler(); }
        if (!id || !sc || !g.done || g.total && g.stars < g.total * 0.6) return;
        var titre = typeof actTitle === 'function' ? actTitle(ACTS.filter(function (a) { return a.id === g.act; })[0] || { id: g.act, name: g.act }) : g.act, l = [collants(g.kid)], fait = J.lire('joueurs-acquis-' + id, {})['ile-aux-mots'] || {};
        if (g.levelUp) l.push({ k: g.act + ':niveau' + g.levelUp, p: nouvelle(id), m: titre + ', niveau ' + g.levelUp });
        else if (sc.done === 1) l.push({ k: g.act, p: nouvelle(id), m: titre });
        if (l[1] && !fait[l[1].k]) payer(id, 'ile-aux-mots', l);
        else { var r = verser(id, 'ile-aux-mots', l), x = J.recompenser(id, 'ile-aux-mots', '', "L'Île aux Mots : " + titre); if (r) J.annoncer(J.un(id), r.total + (x ? x.p : 0), x && x.habit || r.habit); }
      };
    });
    var lien = document.getElementById('endPack'); if (lien) lien.addEventListener('click', function () { var id = trouver(explorateur(G ? G.kid : S.kid)); if (id) J.choisir(id); });
    montrer = function () { var q = document.querySelector('#kids .qui-joue span + span'); if (q && S.joueur) q.textContent = kidName(S.kid) + solde(S.joueur); [].forEach.call(document.querySelectorAll('#kids .kid'), function (b, i) { var m = b.querySelector('.meta'), t = solde(trouver(explorateur(['p7', 'p4'][i]))); if (!m || !t) return; var x = m.querySelector('.pts-joueur') || m.appendChild(document.createElement('span')); x.className = 'pts-joueur'; x.textContent = t.replace(/ points?$/, ' pts'); }); };
    envelopper('renderHome', function () { return function () { montrer(); anciens(); niveler(); }; }); montrer(); anciens(); niveler();
  }

  /* ---------- les calendriers de l'avent ---------- */
  document.addEventListener('porte', function (e) { var j = J.actif(), d = e.detail || {}; if (j) J.recompenser(j.id, 'calendriers-avent', d.id + ':' + d.jour, 'Calendrier de l’avent : le ' + d.jour + ' décembre', 1); });
  if (/\/calendriers-avent\//.test(location.pathname) && J.actif()) {      // les fenêtres déjà ouvertes, dans tous les calendriers
    var vues = []; Object.keys(localStorage).forEach(function (k) { var m = /^calendrier-avent-(.+)-(\d{4})$/.exec(k), l = m && J.lire(k, []); if (Array.isArray(l)) l.forEach(function (d) { vues.push({ k: m[1] + ':' + d, p: 1, m: 'fenêtre ouverte', i: '🎁' }); }); });
    offrir(J.actif().id, 'calendriers-avent', 'tout', vues);
  }
  var ici = document.getElementById('qui-joue'); if (ici) J.pastille(ici);
})();
