// Ce que partagent les pages du jeu : l'album gardé dans le navigateur, le dessin d'une carte, la voix, les paquets.
// Chaque enfant a son album (« cartes-album-4 », « cartes-album-7 ») : le bouton de l'âge dit qui joue.
// Les autres jeux du site (même adresse) y posent des paquets à ouvrir : une chanson bien jouée au piano, par exemple.
(function () {
  'use strict';
  var CLE = 'cartes-album', PAR_ID = {};
  CARTES.forEach(function (c, i) { c.numero = i + 1; PAR_ID[c.id] = c; });

  var secours = {};   // sans stockage (navigation privée stricte), l'album vit le temps de la page
  function cle() { return CLE + '-' + age(); }
  function lire() {
    var a; try { a = JSON.parse(localStorage.getItem(cle()) || 'null'); } catch (e) { a = null; }
    a = a || secours[cle()] || {};
    a.cartes = a.cartes || {}; a.paquets = a.paquets || 0; return a;
  }
  function ecrire(a) { secours[cle()] = a; try { localStorage.setItem(cle(), JSON.stringify(a)); } catch (e) { /* on joue sans garder */ } }
  function un(s, d) { return (d || document).querySelector(s); }
  function tous(s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); }
  function nombre(n) { return String(Math.round(n)).replace(/\B(?=(\d{3})+(?!\d))/g, '\u00a0'); }   // 12 500, comme à l'école
  function hasard(n) { return Math.floor(Math.random() * n); }
  function melange(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = hasard(i + 1), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  // Deux réponses fausses mais crédibles autour de la bonne.
  function faux(juste, base) {
    return melange([juste + 100, juste - 100, juste + 1000, juste - 1000, juste + 200, base, juste + 10]
      .filter(function (n, i, t) { return n >= 0 && n !== juste && t.indexOf(n) === i; })).slice(0, 2);
  }
  // Texte sûr pour la page ; l'espace devant « ; : ! ? » devient insécable, pour ne jamais commencer une ligne par un signe.
  function echappe(t) {
    return String(t).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }).replace(/ ([;:!?»])/g, '\u00a0$1').replace(/« /g, '«\u00a0');
  }

  var ageChoisi = (/[?&]age=([47])\b/.exec(location.search) || [])[1];   // un autre jeu envoie l'enfant vers son album
  if (ageChoisi) { try { localStorage.setItem('cartes-age', ageChoisi); } catch (e) { /* sans mémoire */ } }
  function age() {
    var a = ageChoisi;
    try { a = localStorage.getItem('cartes-age') || localStorage.getItem('partitions-age') || a; } catch (e) { /* sans mémoire */ }
    return a === '4' ? '4' : '7';
  }
  function rarete(c) {
    if (c.sorte === 'perso') return c.pv >= 8000 ? 'legendaire' : c.pv >= 3000 ? 'rare' : 'commune';
    return c.effet.fois || c.effet.annule || c.effet.moitie ? 'rare' : 'commune';
  }
  var NOM_RARETE = { commune: 'Commune', rare: 'Rare', legendaire: 'Légendaire' }, NOM_SORTE = { pouvoir: 'Pouvoir', outil: 'Outil' };
  function effet(c) {
    var e = c.effet;
    return e.plus ? '+' + nombre(e.plus) + ' PV à ta carte' : e.fois ? 'PV de ta carte × ' + e.fois : e.bouclier ? '−' + nombre(e.bouclier) + ' PV à la carte adverse' :
      e.annule ? 'PV de la carte adverse × 0' : e.moitie ? 'PV de la carte adverse ÷ 2' : 'Manche annulée : personne ne marque';
  }

  // Le dessin d'une carte. `cachee` : pas encore gagnée, on ne voit que sa silhouette et son numéro.
  function carte(c, o) {
    o = o || {};
    var a = lire().cartes[c.id], etoiles = a ? a.e || 0 : 0, perso = c.sorte === 'perso';
    var classes = 'carte f-' + c.famille + ' r-' + rarete(c) + ' s-' + c.sorte + (o.cachee ? ' cachee' : '') + (c.nom.length > 17 ? ' long' : '');
    var corps = o.cachee ? '<p class="mystere">' + NOM_RARETE[rarete(c)] + '</p>' :
      (perso ? '<p class="type">' + echappe(c.type) + '</p><p class="stat">' + echappe(c.stat) + '</p><p class="attaque">' + echappe(c.attaque) + '</p>'
             : '<p class="type">' + NOM_SORTE[c.sorte] + '</p><p class="stat effet">' + echappe(effet(c)) + '</p>');
    return '<article class="' + classes + '" data-id="' + c.id + '"><div class="face">' +
      '<header><b class="nom">' + (o.cachee ? '???' : echappe(c.nom)) + '</b></header>' +
      '<div class="image"><img src="images/' + c.id + '.webp" alt="" loading="lazy" draggable="false" onerror="this.style.visibility=\'hidden\'">' +
      (perso && !o.cachee ? '<span class="pv"><small>PV</small> ' + nombre(c.pv) + '</span>' : '') + '</div>' + corps +
      '<footer><span>n° ' + c.numero + '</span><span class="etoiles">' + (o.cachee ? '' : '★'.repeat(etoiles) + '<i>' + '★'.repeat(3 - etoiles) + '</i>') + '</span></footer>' +
      '</div></article>';
  }
  var dos = '<article class="carte dos"><div class="face"><span>?</span></div></article>';

  // La voix du navigateur, pour le petit qui ne lit pas et pour le grand qui vérifie sa lecture.
  function dire(texte) {
    if (!window.speechSynthesis) return;
    try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* pas de voix : on lit */ }
  }
  var audio;
  function son(juste) {
    try {
      audio = audio || new (window.AudioContext || window.webkitAudioContext)();
      (juste ? [660, 880] : [220]).forEach(function (f, k) {
        var o = audio.createOscillator(), g = audio.createGain(), t = audio.currentTime + k * 0.12;
        o.frequency.value = f; o.type = 'triangle'; g.gain.setValueAtTime(0.12, t); g.gain.exponentialRampToValueAtTime(0.001, t + 0.25);
        o.connect(g); g.connect(audio.destination); o.start(t); o.stop(t + 0.26);
      });
    } catch (e) { /* pas de son : tant pis */ }
  }

  // Gagner : une carte neuve de préférence (les rares sortent moins souvent) ; tout l'album gagné, un doublon donne une étoile.
  function tirer(a, filtre) {
    var libres = CARTES.filter(function (c) { return !a.cartes[c.id] && (!filtre || filtre(c)); });
    if (!libres.length) { libres = CARTES.filter(function (c) { return !a.cartes[c.id]; }); }
    if (!libres.length) return CARTES[hasard(CARTES.length)];
    var poids = { commune: 6, rare: 3, legendaire: 1 }, sac = [];
    libres.forEach(function (c) { for (var k = 0; k < poids[rarete(c)]; k++) sac.push(c); });
    return sac[hasard(sac.length)];
  }
  function gagner(c) {
    var a = lire(), neuve = !a.cartes[c.id];
    if (neuve) a.cartes[c.id] = { n: 1, e: 0 }; else { a.cartes[c.id].n++; a.cartes[c.id].e = Math.min(3, (a.cartes[c.id].e || 0) + 1); }
    ecrire(a); return neuve;
  }
  function etoile(id) { var a = lire(); if (a.cartes[id] && (a.cartes[id].e || 0) < 3) { a.cartes[id].e = (a.cartes[id].e || 0) + 1; ecrire(a); return true; } return false; }
  function paquets(n) { var a = lire(); a.paquets = Math.max(0, a.paquets + n); ecrire(a); return a.paquets; }

  // L'ouverture des paquets : un dos de carte, on touche, la carte se retourne. Le premier paquet est celui du départ
  // (cinq cartes) ; un paquet gagné ensuite donne une carte.
  function ouvrir(apres) {
    var a = lire(), depart = !a.depart, reste = depart ? 5 : a.paquets, rang = 0;
    if (!reste) { if (apres) apres(); return; }
    var voile = document.createElement('div'); voile.className = 'paquet';
    voile.innerHTML = '<p class="titre"></p><div class="scene"></div><p class="dit"></p><button type="button" class="gros"></button>';
    document.body.appendChild(voile);
    var scene = un('.scene', voile), bouton = un('button', voile), titre = un('.titre', voile), dit = un('.dit', voile), ouverte = true;
    function suivante() {
      ouverte = false; rang++; scene.innerHTML = dos; dit.textContent = '';
      titre.textContent = depart ? 'Ton paquet de départ : carte ' + rang + ' sur 5' : reste > 1 ? 'Paquet surprise : encore ' + reste + ' à ouvrir' : 'Paquet surprise';
      bouton.textContent = 'Retourner la carte';
    }
    function retourner() {
      var etat = lire(), c;
      if (depart) c = tirer(etat, rang === 5 ? function (x) { return x.sorte !== 'perso' && rarete(x) === 'commune'; } :
        function (x) { return x.sorte === 'perso' && rarete(x) === (rang === 4 ? 'rare' : 'commune'); });
      else { c = tirer(etat); paquets(-1); }
      var neuve = gagner(c); reste--; ouverte = true;
      if (depart && !reste) { etat = lire(); etat.depart = true; ecrire(etat); }
      scene.innerHTML = carte(c); scene.firstChild.classList.add('retournee');
      dit.textContent = neuve ? NOM_RARETE[rarete(c)] + ' : nouvelle carte !' : 'Tu l’avais déjà : elle gagne une étoile.';
      if (depart && !reste) { depart = false; reste = lire().paquets; }   // les paquets gagnés avant le départ s'ouvrent à la suite
      bouton.textContent = reste ? 'Carte suivante' : 'Ranger dans l’album';
      son(true); if (age() === '4') dire(c.nom);
    }
    bouton.addEventListener('click', function () {
      if (!ouverte) retourner(); else if (reste) suivante(); else { voile.remove(); if (apres) apres(); }
    });
    scene.addEventListener('click', function () { if (!ouverte) retourner(); });
    suivante();
  }

  // La barre du haut, la même sur les quatre pages : où l'on est, les jeux, l'âge.
  function barre(ici) {
    var pages = [['index.html', 'Album'], ['defi.html', 'Défi'], ['duel.html', 'Duel'], ['paires.html', 'Paires']];
    var h = document.createElement('header'); h.className = 'barre';
    h.innerHTML = '<a class="retour" href="../jeux/" aria-label="Tous les jeux">←</a><h1>Cartes des sciences</h1><nav>' +
      pages.map(function (p) { return '<a href="' + p[0] + '"' + (p[0] === ici ? ' aria-current="page"' : '') + ' data-page="' + p[0] + '">' + p[1] + '</a>'; }).join('') +
      '</nav><div class="ages" role="group" aria-label="Âge"><button type="button" data-age="4">4 ans</button><button type="button" data-age="7">7 ans</button></div>';
    document.body.insertBefore(h, document.body.firstChild);
    function montrer() {
      var a = age();
      tous('.ages button', h).forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.age === a)); });
      un('[data-page="duel.html"]', h).hidden = a === '4';   // le duel compare de grands nombres : pour le grand
      document.body.dataset.age = a;
    }
    tous('.ages button', h).forEach(function (b) {
      b.addEventListener('click', function () {
        try { localStorage.setItem('cartes-age', b.dataset.age); } catch (e) { /* sans mémoire */ }
        ageChoisi = b.dataset.age;
        if (ici === 'duel.html' && ageChoisi === '4') { location.href = 'index.html'; return; }
        montrer(); document.dispatchEvent(new Event('age'));
      });
    });
    montrer();
  }

  window.Album = { lire: lire, ecrire: ecrire, un: un, tous: tous, nombre: nombre, hasard: hasard, melange: melange, faux: faux, echappe: echappe, age: age, rarete: rarete,
    effet: effet, carte: carte, dos: dos, dire: dire, son: son, gagner: gagner, etoile: etoile, paquets: paquets, ouvrir: ouvrir, barre: barre, parId: PAR_ID,
    persos: CARTES.filter(function (c) { return c.sorte === 'perso'; }), atouts: CARTES.filter(function (c) { return c.sorte !== 'perso'; }) };
})();
