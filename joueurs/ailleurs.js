/* Les points dans les jeux qui ne ressemblent pas aux autres : Académia et l'Île aux Mots (chacun a ses propres enfants) et les calendriers de l'avent.
 *   <script src="../joueurs/joueurs.js"></script> puis <script src="../joueurs/ailleurs.js"></script>, après les scripts du jeu.
 * L'Île aux Mots charge joueurs.js depuis js/noyau.js, et joueurs.js appelle ce fichier.
 * Le jeu n'est pas modifié : on écoute ses propres fonctions. S'il manque quelque chose ici, il se joue comme avant, sans points.
 *
 * À qui vont les points : au joueur qui a le même prénom que l'enfant de ce jeu. Sinon on le demande une fois, et on le retient (joueurs-liens).
 * Combien (Joueurs.recompenser) : une réussite nouvelle 5 (3 dès 9 ans), une seule fois ; une réussite refaite 1, cinq fois par jour au plus.
 *   Académia         une notion apprise, un badge de Gardien : nouvelles ; un combat gagné : refait
 *   L'Île aux Mots   un jeu réussi pour la première fois (6 étoiles sur 10), un niveau de plus : nouveaux ; un jeu réussi encore : refait
 *   Calendriers      une fenêtre ouverte : 1, une seule fois */
(function () {
  'use strict';
  var J = window.Joueurs; if (!J || !J.possible || !J.recompenser) return;
  var LIENS = 'joueurs-liens', refus = {}, ouverte = false;
  function norme(s) { return String(s || '').trim().toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, ''); }
  function lier(cle, id) { var l = J.lire(LIENS, {}); l[cle] = id; J.ecrire(LIENS, l); return id; }
  function trouver(o) {      // o : { cle, nom, academia } ; l'identifiant du joueur, ou ''
    var l = J.lire(LIENS, {})[o.cle], tous = J.liste(), j; if (l && J.un(l)) return l;
    j = tous.filter(function (x) { return o.academia && x.academia === o.academia; })[0] || tous.filter(function (x) { return norme(x.nom) === norme(o.nom); })[0];
    return j ? lier(o.cle, j.id) : '';
  }

  // « Pour qui sont les points ? » : une fois par enfant ; « Plus tard » laisse jouer sans points jusqu'à la prochaine visite
  function demander(o, dossier) {
    if (trouver(o) || refus[o.cle] || ouverte || !document.body) return;
    var l = J.liste(), v = document.createElement('div'), r;
    if (!l.length && o.age) { var n = J.creer({ nom: o.nom, age: o.age, perso: J.PERSOS[0][0], couleur: J.COULEURS[0], academia: o.academia }); if (n) lier(o.cle, n.id); return; }      // le premier joueur de l'appareil : c'est lui
    ouverte = true; v.style.cssText = 'position:fixed;inset:0;z-index:2147482000'; r = v.attachShadow ? v.attachShadow({ mode: 'open' }) : v;
    r.innerHTML = '<style>.f{position:absolute;inset:0;display:flex;align-items:center;justify-content:center;padding:12px;background:rgba(20,24,50,.8);font:700 19px/1.2 "Baloo 2",Nunito,system-ui,sans-serif;color:#1d2340}.b{box-sizing:border-box;max-width:680px;max-height:100%;overflow:auto;padding:20px;border-radius:26px;background:#fff8ec;text-align:center}'
      + 'h2{margin:0 0 14px;font-size:25px;line-height:1.15}.g{display:flex;flex-wrap:wrap;justify-content:center;gap:12px;margin-bottom:14px}button{font:inherit;color:inherit;cursor:pointer;min-height:48px;border:3px solid #1d2340;border-radius:20px;background:#fff;padding:8px 18px}.g button{width:128px;padding:10px 6px}.g i{display:block;width:70px;height:78px;margin:0 auto 4px;font:800 54px/78px system-ui}.g svg{width:100%;height:100%}'
      + 'button:focus-visible{outline:4px solid #f2a52b;outline-offset:2px}@media(max-height:420px){.b{padding:12px}h2{font-size:20px;margin-bottom:8px}.g{margin-bottom:8px}.g i{width:50px;height:56px;line-height:56px}}</style><div class="f"><div class="b" role="dialog" aria-modal="true"><h2></h2><div class="g"></div><button type="button" class="tard">Plus tard</button></div></div>';
    r.querySelector('h2').textContent = l.length ? (o.age ? 'Pour qui sont les points de ' + o.nom + ' ?' : 'Qui joue ? Touche ton personnage.') : 'Crée ton personnage pour gagner des points !';
    function fermer() { v.remove(); ouverte = false; }
    function choix(dessin, nom, faire) { var b = document.createElement('button'), i = document.createElement('i'), s = document.createElement('span'); b.type = 'button'; if (dessin) i.innerHTML = dessin; else i.textContent = '+'; s.textContent = nom; b.appendChild(i); b.appendChild(s); b.onclick = function () { fermer(); faire(); }; r.querySelector('.g').appendChild(b); return b; }
    l.forEach(function (j) { choix(J.dessin(j, 'tete'), j.nom, function () { lier(o.cle, j.id); J.annoncer(j, 0, 0); montrer(); }); });
    if (l.length < 8) choix('', o.age ? o.nom : 'Nouveau', function () {
      if (!o.age) { location.href = J.ICI + '?jeu=' + dossier; return; }
      var n = J.creer({ nom: o.nom, age: o.age, perso: J.PERSOS[l.length % 8][0], couleur: J.COULEURS[l.length % 6], academia: o.academia }); if (n) { lier(o.cle, n.id); J.annoncer(n, 0, 0); montrer(); }
    });
    r.querySelector('.tard').onclick = function () { refus[o.cle] = 1; fermer(); };
    document.body.appendChild(v); r.querySelector('.g button').focus();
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
    var gagne = function (quoi, motif) { var g = gardien(), id = g && trouver(g); if (id) J.recompenser(id, 'academia', quoi, 'Académia : ' + motif); };
    var presenter = function () { return function () { var g = gardien(); if (g) setTimeout(function () { demander(g, 'academia'); }, 50); }; };
    envelopper('choisirProfil', presenter);
    envelopper('noter', function (q) {
      var p = P(), n = q && q.notion, su = function () { var e = p && p.maitrise[n]; return !!(e && e.valide); }, avant = su();
      return function () { if (n && !avant && su()) { var d = notionDe(n); gagne('notion:' + n, d && d.titre || 'une notion apprise'); } };
    });
    envelopper('noterCombat', function (e) {
      return function () { if (!e || !e.gagne) return; var r = typeof regionDe === 'function' && regionDe(e.region); gagne(e.boss ? 'badge:' + e.region : '', e.boss && r && r.badge ? r.badge : 'un combat gagné'); };
    });
    montrer = function () {      // sur l'accueil, chaque partie dit les points de l'enfant
      var l = document.querySelectorAll('#profils .profil'), tous = Object.keys(E.profils).map(function (k) { return E.profils[k]; });
      [].forEach.call(l, function (b) { var nom = b.querySelector('b'), s = b.querySelector('small'), p = nom && tous.filter(function (x) { return x.nom === nom.textContent; })[0], t = p && solde(trouver(gardien(p))); if (!t || !s) return; var x = s.querySelector('.pts-joueur') || s.appendChild(document.createElement('span')); x.className = 'pts-joueur'; x.textContent = t; });
    };
    envelopper('ouvrirAccueil', function () { return montrer; }); montrer();
  }

  /* ---------- l'Île aux Mots ---------- */
  if (typeof S === 'object' && S && S.prof && typeof kidName === 'function' && typeof finish === 'function') {
    var explorateur = function (k) { return { cle: 'ile-aux-mots:' + k, nom: kidName(k) }; };
    J.points = function () { };      // depuis la version 1.6, le jeu verse lui-même 4 points au joueur actif à chaque partie : c'est ce fichier qui paie, une seule fois et au bon enfant
    window.PaquetPour = function () { return trouver(explorateur(S.kid)); };      // le paquet de cartes va au même enfant que les points
    envelopper('openAct', function () { return function () { demander(explorateur(S.kid), 'ile-aux-mots'); }; });
    envelopper('finish', function () {
      var g = G;
      return function () {
        var id = g && trouver(explorateur(g.kid)), sc = g && S.prof[g.kid].scores[g.act]; if (!id || !sc || !g.done || g.total && g.stars < g.total * 0.6) return;
        var titre = "L'Île aux Mots : " + (typeof actTitle === 'function' ? actTitle(ACTS.filter(function (a) { return a.id === g.act; })[0] || { id: g.act, name: g.act }) : g.act);
        J.recompenser(id, 'ile-aux-mots', g.levelUp ? g.act + ':niveau' + g.levelUp : sc.done === 1 ? g.act : '', titre + (g.levelUp ? ', niveau ' + g.levelUp : ''));
      };
    });
    var lien = document.getElementById('endPack'); if (lien) lien.addEventListener('click', function () { var id = trouver(explorateur(G ? G.kid : S.kid)); if (id) J.choisir(id); });
    montrer = function () { [].forEach.call(document.querySelectorAll('#kids .kid'), function (b, i) { var m = b.querySelector('.meta'), t = solde(trouver(explorateur(['p7', 'p4'][i]))); if (!m || !t) return; var x = m.querySelector('.pts-joueur') || m.appendChild(document.createElement('span')); x.className = 'pts-joueur'; x.textContent = t.replace(/ points?$/, ' pts'); }); };
    envelopper('renderHome', function () { return montrer; }); montrer();
  }

  /* ---------- les calendriers de l'avent ---------- */
  document.addEventListener('porte', function (e) { var j = J.actif(), d = e.detail || {}; if (j) J.recompenser(j.id, 'calendriers-avent', d.id + ':' + d.jour, 'Calendrier de l’avent : le ' + d.jour + ' décembre', 1); });
  var ici = document.getElementById('qui-joue'); if (ici) J.pastille(ici);
})();
