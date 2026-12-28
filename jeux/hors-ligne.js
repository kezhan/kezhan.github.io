/* L'application : l'installer sur l'écran d'accueil, garder tous les jeux pour jouer sans réseau, savoir où l'on en est. Le gardien est /jeux-sw.js ; la liste des fichiers, /jeux/hors-ligne.json, est écrite à chaque publication (.github/liste_hors_ligne.py).
 * Ce qui est gardé est noté dans la même réserve, sous « /jeux/hors-ligne-garde » : { chemin: empreinte }. Reprendre après une coupure ne recharge que ce qui manque ; mettre à jour, que ce qui a changé. */
(function () {
  'use strict';
  var RESERVE = 'jeux-hors-ligne', NOTE = '/jeux/hors-ligne-garde', $ = function (i) { return document.getElementById(i); }, liste = null, note = {}, enCours = false, arret = false, invite = null, peut = 'caches' in window && 'serviceWorker' in navigator;
  function mo(n) { return n < 1e6 ? 'moins de 1 Mo' : Math.round(n / 1e6) + ' Mo'; }
  function cle(c) { return new URL('/' + c.replace(/(^|\/)index\.html$/, '$1'), location.origin).href; }
  function ecrireNote(r) { return r.put(NOTE, new Response(JSON.stringify(note), { headers: { 'content-type': 'application/json' } })); }
  function manque(p) { return liste ? liste.paquets[p].filter(function (f) { return note[f[0]] !== f[2]; }) : []; }
  function poids(l) { return l.reduce(function (s, f) { return s + f[1]; }, 0); }
  function peindre() {
    ['jeux', 'piano'].forEach(function (p) {
      var z = $(p), t = z.querySelector('.etat'), b = z.querySelector('.garder'), j = z.querySelector('.jauge i'), m, tout; if (!peut) { t.textContent = 'Ce navigateur ne sait pas garder les jeux.'; b.hidden = true; return; }
      if (!liste) { t.textContent = Object.keys(note).length ? 'Des jeux sont gardés sur cet appareil. Il faut du réseau pour voir les nouveautés.' : 'Il faut du réseau pour garder les jeux.'; b.disabled = true; return; }
      m = manque(p); tout = liste.paquets[p]; j.style.width = 100 * (1 - poids(m) / poids(tout)) + '%'; b.disabled = enCours && enCours !== p; b.hidden = !m.length;
      b.textContent = enCours === p ? 'Arrêter' : m.length === tout.length ? 'Garder (' + mo(poids(tout)) + ')' : tout.some(function (f) { return !note[f[0]]; }) ? 'Continuer (encore ' + mo(poids(m)) + ')' : 'Mettre à jour (' + mo(poids(m)) + ')';
      t.textContent = !m.length ? 'Tout est gardé : on peut jouer sans réseau.' : enCours === p ? 'Laissez cette page ouverte : ' + Math.floor(100 * (1 - poids(m) / poids(tout))) + ' %.' : m.length === tout.length ? 'Rien n’est encore gardé.' : 'Une partie est gardée.';
    });
    $('enlever').hidden = !Object.keys(note).length || !!enCours;
  }
  function garder(p) {
    if (enCours) { arret = true; return; } enCours = p; arret = false; var file = manque(p), rates = 0, n = 0; $('mot').textContent = ''; peindre();
    if (navigator.storage && navigator.storage.persist) navigator.storage.persist().catch(function () { /* le navigateur décide */ });
    caches.open(RESERVE).then(function (r) {
      function un() {
        var f = file.shift(); if (!f || arret || rates > 12) return Promise.resolve();
        return fetch('/' + f[0], { cache: 'no-cache' }).then(function (rep) { if (rep.status !== 200) throw new Error('absent'); return r.put(cle(f[0]), rep); }).then(function () { note[f[0]] = f[2]; if (++n % 40 === 0) return ecrireNote(r).then(peindre); }).catch(function (e) { if (e && e.name === 'QuotaExceededError') { rates = 99; $('mot').textContent = 'Il n’y a plus assez de place sur cet appareil.'; } else rates++; }).then(un);
      }
      return inscrire().then(function () { return Promise.all([un(), un(), un(), un(), un(), un()]); }).then(function () { return ecrireNote(r); });
    }).catch(function () { rates++; }).then(function () { enCours = false; if (rates && rates < 99) $('mot').textContent = 'Le réseau s’est interrompu. Touchez « Continuer » : ce qui est déjà gardé ne sera pas rechargé.'; peindre(); });
  }
  // inscrire le gardien dans chaque dossier de jeux
  function inscrire() { return window.Joueurs && Joueurs.horsLigne ? Joueurs.horsLigne(true) : Promise.resolve(); }
  $('jeux').querySelector('.garder').onclick = function () { garder('jeux'); }; $('piano').querySelector('.garder').onclick = function () { garder('piano'); };
  $('enlever').onclick = function () { if (!confirm('Enlever les jeux gardés sur cet appareil ? Les joueurs, leurs points et leurs badges restent.')) return; caches.delete(RESERVE).then(function () { note = {}; $('mot').textContent = 'C’est enlevé. Les joueurs et leurs points sont toujours là.'; peindre(); }); };

  /* ---------- installer ---------- */
  var installee = matchMedia('(display-mode: standalone)').matches || navigator.standalone === true, pomme = /iPad|iPhone|iPod/.test(navigator.userAgent) || navigator.platform === 'MacIntel' && navigator.maxTouchPoints > 1;
  function installer() { $('deja').hidden = !installee; $('pomme').hidden = installee || !pomme; $('installer').hidden = installee || !invite; $('menu').hidden = installee || pomme || !!invite; }
  addEventListener('beforeinstallprompt', function (e) { e.preventDefault(); invite = e; installer(); }); addEventListener('appinstalled', function () { installee = true; invite = null; installer(); });
  $('installer').onclick = function () { if (!invite) return; invite.prompt(); invite = null; installer(); }; installer();
  function reseau() { $('reseau').textContent = navigator.onLine ? '' : 'Pas de réseau en ce moment.'; $('reseau').hidden = navigator.onLine; } addEventListener('online', reseau); addEventListener('offline', reseau); reseau();

  if (peut) caches.open(RESERVE).then(function (r) { return r.match(NOTE); }).then(function (n) { return n ? n.json() : {}; }).then(function (n) { note = n && typeof n === 'object' ? n : {}; peindre(); return fetch('/jeux/hors-ligne.json', { cache: 'no-cache' }); }).then(function (r) { if (!r.ok) throw new Error('absente'); return r.json(); }).then(function (l) { liste = l; peindre(); }).catch(peindre); else peindre();
  window.HorsLigne = { etat: function () { return { liste: !!liste, enCours: enCours, note: Object.keys(note).length, manque: { jeux: manque('jeux').length, piano: manque('piano').length } }; } };
})();
