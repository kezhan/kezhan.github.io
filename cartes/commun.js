// Ce que partagent les pages du jeu : l'album gardé dans le navigateur, le dessin d'une carte, la voix, les paquets.
// Chaque personnage a son album (paquet.js, Joueurs) ; le bouton de la barre dit qui joue, et en change (joueurs.js).
// Les autres jeux du site (même adresse) y posent des paquets à ouvrir : une chanson bien jouée au piano, par exemple.
(function () {
  'use strict';
  var CLE = 'cartes-album', PAR_ID = {};
  CARTES.forEach(function (c, i) { c.numero = i + 1; PAR_ID[c.id] = c; });

  var secours = {};   // sans stockage (navigation privée stricte), l'album vit le temps de la page
  function cle() { var j = Joueurs.courant(); return j ? Joueurs.album(j) : CLE + '-' + age(); }
  function objet(o) { return !!o && typeof o === 'object' && !Array.isArray(o); }
  function lire() {   // un album abîmé (à la main, par une coupure) se répare au lieu de bloquer la page
    var a = secours[cle()]; if (!a) { try { a = JSON.parse(localStorage.getItem(cle()) || 'null'); } catch (e) { a = null; } }
    if (!objet(a)) a = {};
    if (!objet(a.cartes)) a.cartes = {};
    Object.keys(a.cartes).forEach(function (id) { var c = a.cartes[id]; if (!objet(c)) c = a.cartes[id] = {}; c.n = c.n > 0 ? +c.n : 1; c.e = c.e > 0 ? Math.min(3, Math.floor(c.e)) : 0; });
    a.paquets = a.paquets > 0 ? Math.floor(a.paquets) : 0; return a;
  }
  function ecrire(a) {   // mémoire pleine ou refusée : l'album reste dans la page, et c'est lui qui compte
    try { localStorage.setItem(cle(), JSON.stringify(a)); delete secours[cle()]; } catch (e) { secours[cle()] = a; }
  }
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
  function age() {   // '4' : ne lit pas encore ; '7' : lit et calcule
    var a = ageChoisi, j = Joueurs.courant();
    if (j) return Joueurs.tranche(j);
    try { a = localStorage.getItem('cartes-age') || localStorage.getItem('partitions-age') || a; } catch (e) { /* sans mémoire */ }
    return a === '4' ? '4' : '7';
  }
  function rarete(c) {
    if (c.sorte === 'perso') return c.pv >= 8000 ? 'legendaire' : c.pv >= 3000 ? 'rare' : 'commune';
    return c.rarete || (c.effet.fois || c.effet.annule || c.effet.moitie ? 'rare' : 'commune');
  }
  var NOM_RARETE = { commune: 'Commune', rare: 'Rare', legendaire: 'Légendaire' }, NOM_SORTE = { pouvoir: 'Pouvoir', outil: 'Outil' };
  function effet(c) {
    var e = c.effet;
    return e.plus ? '+' + nombre(e.plus) + ' à ta frappe' : e.fois ? 'Ta frappe × ' + e.fois : e.bouclier ? '−' + nombre(e.bouclier) + ' au coup adverse' :
      e.soin ? 'Rend ' + nombre(e.soin) + ' PV à ton personnage' : e.energie ? 'Donne l’énergie de tes attaques' :
      e.annule ? 'Coup adverse × 0' : e.moitie ? 'Coup adverse ÷ 2' : 'Esquive : le coup adverse rate';
  }

  // L'attaque et la défense d'une carte, d'après ses PV et sa famille : les unes frappent fort, les autres encaissent.
  // Une étoile (gagnée au combat ou au Défi) ajoute un dixième à l'attaque.
  var FRAPPE = ['feu', 'electrique', 'prehistoire', 'tenebres', 'cosmos', 'air'], ENCAISSE = ['terre', 'corps', 'vivant', 'eau', 'histoire', 'maths'];
  function forces(c, etoiles) {
    var f = FRAPPE.indexOf(c.famille) >= 0 ? [0.64, 0.08] : ENCAISSE.indexOf(c.famille) >= 0 ? [0.5, 0.16] : [0.56, 0.12], pas = c.pv < 3000 ? 10 : 100;
    function rond(n) { return Math.round(n / pas) * pas; }
    return { attaque: rond(c.pv * f[0] * (1 + (etoiles || 0) / 10)), defense: rond(c.pv * f[1]) };
  }

  function image(c) { return c.image || c.id; }      // l'image de son étape (evoluer.js)
  // Le dessin d'une carte : tout se lit sur sa face (Kezhan, 22-12 : « plus de textes sur la carte », « plus de
  // descriptions »). `cachee` : pas encore gagnée, on ne voit que sa silhouette et son numéro. Le texte long (ce que
  // c'est, puis le fait) rapetisse d'un cran ou deux ; sur une petite vignette, la feuille de style ne garde que le chiffre.
  function carte(c, o) {
    o = o || {};
    var a = lire().cartes[c.id], etoiles = a ? a.e || 0 : 0, perso = c.sorte === 'perso', lu = ((c.decrit || '') + c.fait).length;
    var classes = 'carte f-' + c.famille + ' r-' + rarete(c) + ' s-' + c.sorte + (o.cachee ? ' cachee' : '') + (c.nom.length > 17 ? ' long' : '') + (lu > 270 ? ' t3' : lu > 180 ? ' t2' : '');
    var texte = (c.decrit ? '<p class="decrit">' + echappe(c.decrit) + '</p>' : '') + '<p class="fait">' + echappe(c.fait) + '</p>';
    var corps = o.cachee ? '<p class="mystere">' + NOM_RARETE[rarete(c)] + '</p>' :
      (perso ? '<div class="texte"><p class="stat">' + echappe(c.stat) + '</p>' + texte + '</div><p class="attaque">' + echappe(c.attaque) + '</p>'
             : '<div class="texte"><p class="stat effet">' + echappe(effet(c)) + '</p>' + (c.stat ? '<p class="stat">' + echappe(c.stat) + '</p>' : '') + texte + '</div>');
    return '<article class="' + classes + '" data-id="' + c.id + '"><div class="face">' +
      '<header><b class="nom">' + (o.cachee ? '???' : echappe(c.nom)) + '</b>' + (c.surnom && !o.cachee ? '<small class="surnom">' + echappe(c.surnom) + '</small>' : '') + '</header>' +
      '<div class="image"><img src="images/' + image(c) + '.webp" alt="" loading="lazy" draggable="false" onerror="this.style.visibility=\'hidden\'">' +
      (o.cachee ? '' : '<span class="type">' + (perso ? echappe(c.type) : c.effet.energie ? 'Énergie' : NOM_SORTE[c.sorte]) + '</span>') +
      (perso && !o.cachee ? '<span class="pv"><small>PV</small> ' + nombre(c.pv) + '</span><span class="forces"><i>⚔️ ' + nombre(forces(c, etoiles).attaque) + '</i><i>🛡️ ' + nombre(forces(c, etoiles).defense) + '</i></span>' : '') + '</div>' + corps +
      '<footer><span>n° ' + c.numero + (o.cachee || !perso || !window.Tresors || !Tresors.a(c.id, 0) ? '' : ' ' + Tresors.rangee(c.id, c.etage ? c.etage[0] + 1 : null)) + (c.etage && !o.cachee && !(window.Tresors && Tresors.a(c.id, 0)) ? ' <b class="pas" aria-label="étape ' + (c.etage[0] + 1) + ' sur ' + c.etage[1] + '">' + '◆'.repeat(Math.min(6, c.etage[0] + 1)) + '◇'.repeat(Math.max(0, Math.min(6, c.etage[1]) - c.etage[0] - 1)) + '</b>' : '') + '</span><span class="etoiles">' + (o.cachee ? '' : '★'.repeat(etoiles) + '<i>' + '★'.repeat(3 - etoiles) + '</i>') + '</span></footer>' +
      '</div></article>';
  }

  // Une fenêtre par-dessus la page : le clavier y entre, Échap la ferme si elle le permet, et il revient d'où il venait.
  function fenetre(f, nom, fermer) {
    var avant = document.activeElement, dessous = tous('.barre, main');
    f.setAttribute('role', 'dialog'); f.setAttribute('aria-modal', 'true'); f.setAttribute('aria-label', nom);
    document.body.appendChild(f);
    dessous.forEach(function (e) { e.inert = true; });
    function touche(e) { if (e.key === 'Escape' && fermer) fermer(); }
    document.addEventListener('keydown', touche);
    return function () {
      document.removeEventListener('keydown', touche); dessous.forEach(function (e) { e.inert = false; }); f.remove();
      if (avant && avant.isConnected) avant.focus({ preventScroll: true });
    };
  }

  // La voix du navigateur, pour le petit qui ne lit pas et pour le grand qui vérifie sa lecture.
  var muet = false; try { muet = localStorage.getItem('cartes-muet') === '1'; } catch (e) { /* sans mémoire */ }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
  function couper(oui) { muet = oui; if (oui) taire(); try { localStorage.setItem('cartes-muet', oui ? '1' : '0'); } catch (e) { /* sans mémoire */ } document.dispatchEvent(new Event('muet')); }
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  // À 4 ans, chaque écran se dit ; le haut-parleur (data-redire) le redit, et remet le son s'il est coupé.
  function ecran(texte) { if (age() === '4') dire(texte); }
  function boutonRedire() { return '<button type="button" class="rond ecoute" data-redire aria-label="Réécouter">🔊</button>'; }
  function redire(texte) { if (muet) couper(false); dire(texte); }
  // Ce que fait un pouvoir ou un outil, en mots : « −300 PV » ne se lit pas à 4 ans, et la voix le lirait mal.
  function effetDit(c) {
    var e = c.effet;
    return e.plus ? 'Elle ajoute ' + e.plus + ' à ta frappe.' : e.fois ? 'Elle multiplie ta frappe par ' + e.fois + '.' :
      e.soin ? 'Elle rend ' + e.soin + ' points de vie à ton personnage.' : e.energie ? 'Elle donne à ton personnage l’énergie de ses attaques.' :
      e.bouclier ? 'Elle enlève ' + e.bouclier + ' au coup de l’adversaire.' : e.annule ? 'Elle arrête tout le coup de l’adversaire.' :
      e.moitie ? 'Elle enlève la moitié du coup de l’adversaire.' : 'Le coup de l’adversaire rate.';
  }
  function carteDite(c) { return c.nom + '. ' + (c.sorte === 'perso' ? c.stat.replace(/[.\s]*$/, '. ') : effetDit(c) + ' ' + (c.stat ? c.stat.replace(/[.\s]*$/, '. ') : '')) + (c.decrit ? c.decrit + ' ' : '') + c.fait; }
  function dire(texte) {
    if (muet || !window.speechSynthesis) return;
    texte = texte.replace(/(^|[\s\u00a0])[−-](?=\d)/g, '$1moins ').replace(/\s*×\s*/g, ' fois ').replace(/\s*\+\s*(?=\d)/g, ' plus ');   // « Bouclier −300 », « Puissance ×3 »
    try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* pas de voix : on lit */ }
  }
  var audio;
  function son(juste) {
    if (muet) return;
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
    var libres = CARTES.filter(function (c) { return !a.cartes[c.id] && !c.gagne && (!filtre || filtre(c)); });
    if (!libres.length) { libres = CARTES.filter(function (c) { return !a.cartes[c.id] && !c.gagne; }); }
    if (!libres.length) { libres = CARTES.filter(function (c) { return a.cartes[c.id]; }); return libres[hasard(libres.length)]; }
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
  function paquets(n) {   // n gagnés (avec leurs points), ou -n ouverts
    var a = lire(); a.paquets = Math.max(0, a.paquets + n); if (n > 0) Joueurs.noterPaquets(a, n);
    ecrire(a); document.dispatchEvent(new Event('points')); return a.paquets;
  }

  // L'ouverture des paquets : les cartes gagnées arrivent face visible, sans rien retourner (Kezhan, 22-12 :
  // « retourner les cartes, ça sert à rien, non ? »). Le premier paquet est celui du départ (cinq cartes) ; un paquet
  // gagné ensuite donne une carte, et les paquets en attente s'ouvrent ensemble, cinq cartes à l'écran au plus.
  function ouvrir(apres) {
    var a = lire();
    if (a.depart && !a.paquets) { if (apres) apres(); return; }
    var voile = document.createElement('div'); voile.className = 'paquet';
    voile.innerHTML = '<p class="titre"></p><div class="scene"></div><div class="boutons">' + boutonRedire() + '<button type="button" class="gros"></button></div>';
    var ranger = fenetre(voile, 'Paquet de cartes'), scene = un('.scene', voile), bouton = un('.gros', voile), dit = '', titre = un('.titre', voile);
    bouton.focus({ preventScroll: true });
    function lot() {
      var tirees = [], depart = !lire().depart, n = depart ? 5 : Math.min(5, lire().paquets), etat;
      for (var k = 1; k <= n; k++) {
        var c = !depart ? tirer(lire()) : tirer(lire(), k === 5 ? function (x) { return x.sorte !== 'perso' && rarete(x) === 'commune'; } :
          k === 4 ? function (x) { return x.sorte === 'perso' && rarete(x) === 'rare'; } : function (x) { return x.sorte === 'perso' && rarete(x) === 'commune'; });
        tirees.push({ c: c, neuve: gagner(c) });
      }
      if (depart) { etat = lire(); etat.depart = true; ecrire(etat); } else paquets(-n);
      titre.textContent = depart ? 'Ton paquet de départ' : n > 1 ? n + ' paquets surprise' : 'Paquet surprise';
      scene.style.setProperty('--n', n); scene.classList.toggle('une', n === 1);
      scene.innerHTML = tirees.map(function (t, i) {
        return '<div class="gagnee" style="animation-delay:' + (i * 0.15) + 's">' + carte(t.c) + '<p>' + (t.neuve ? 'Nouvelle carte' + { commune: '', rare: ' rare', legendaire: ' légendaire' }[rarete(t.c)] + ' !' : 'Déjà gagnée : une étoile de plus') + '</p></div>';
      }).join('');
      bouton.textContent = lire().paquets ? 'Paquets suivants' : 'Ranger dans l’album';
      dit = (depart ? 'Voici ton paquet de départ : ' : n > 1 ? 'Voici tes nouvelles cartes : ' : 'Voici ta nouvelle carte : ') + tirees.map(function (t) { return t.c.nom; }).join(', ') + '. ' +
        (n > 1 ? 'Touche une carte pour l’écouter, ou le grand bouton jaune pour ' : 'Touche le grand bouton jaune pour ') + (lire().paquets ? 'ouvrir la suite.' : 'ranger.');
      un('.ecoute', voile).hidden = age() !== '4'; son(true); ecran(dit);
    }
    bouton.addEventListener('click', function () { if (lire().paquets) lot(); else { taire(); ranger(); if (apres) apres(); } });
    un('.ecoute', voile).addEventListener('click', function () { redire(dit); });
    // À plusieurs, les cartes sont des vignettes : on en touche une pour la lire en grand, on la touche encore pour la reposer.
    voile.addEventListener('click', function (e) {
      var z = e.target.closest('.zoom'), g = !z && !scene.classList.contains('une') && e.target.closest('.gagnee');
      if (z) { z.remove(); taire(); }
      else if (g) { z = document.createElement('div'); z.className = 'zoom'; z.innerHTML = un('.carte', g).outerHTML; voile.appendChild(z); ecran(carteDite(PAR_ID[un('.carte', g).dataset.id])); }
    });
    lot();
  }

  // Venu d'un autre jeu ouvrir son paquet, on y retourne par la flèche, même après être passé par le défi ou les paires.
  function origine() {
    var site = location.href.split(/[?#]/)[0].replace(/cartes\/[^\/]*$/, ''), ref = document.referrer, d = ref.indexOf(site) === 0 ? ref.slice(site.length).split('/')[0] : '', v = '';
    try {
      if (/^(jeu-[\w-]+|partitions|calendriers-avent)$/.test(d)) sessionStorage.setItem('cartes-venu-de', ref);
      else if (d === 'academia') sessionStorage.setItem('cartes-venu-de', site + 'academia/?retour');      // une carte gagnée dans une maison du village : on y revient
      else if (d !== 'cartes') sessionStorage.removeItem('cartes-venu-de');
      v = sessionStorage.getItem('cartes-venu-de') || '';
    } catch (e) { v = d === 'academia' ? site + 'academia/?retour' : /^(jeu-|partitions|calendriers-avent)/.test(d) ? ref : ''; }
    return v.indexOf(site) === 0 ? v : '';
  }

  // L'image de chaque onglet, pour le petit qui ne lit pas : un album ouvert, une question, deux cartes face à face, deux cartes pareilles.
  function icone(dedans) { return '<svg viewBox="0 0 32 32" aria-hidden="true" focusable="false">' + dedans + '</svg>'; }
  var ETOILE = 'l1.7 3.5 3.8.5-2.8 2.7.7 3.8-3.4-1.8-3.4 1.8.7-3.8-2.8-2.7 3.8-.5z';
  var ICONES = {
    'index.html': icone('<path fill="#ffc83d" d="M3 7q7-3 13 1v19q-6-4-13-1z"/><path fill="#fff" d="M29 7q-7-3-13 1v19q6-4 13-1z"/><path class="trait" d="M3 7q7-3 13 1 6-4 13-1v19q-7-3-13 1-6-4-13-1zM16 8v19"/><path fill="#d8433f" d="M7 11h5v7H7z"/><path fill="#2f9e79" d="M20 11h5v7h-5z"/>'),
    'evolution.html': icone('<rect x="3" y="17" width="8" height="11" rx="2" fill="#fff"/><rect class="trait" x="3" y="17" width="8" height="11" rx="2"/><rect x="17" y="10" width="12" height="18" rx="2.5" fill="#ffc83d"/><rect class="trait" x="17" y="10" width="12" height="18" rx="2.5"/><path class="trait gras" d="M5 11q5-7 11-6l-3-3m3 3-3 4"/>'),
    'defi.html': icone('<circle cx="16" cy="16" r="13" fill="#ffc83d"/><circle class="trait" cx="16" cy="16" r="13"/><path class="trait gras" d="M11.5 12.5a4.5 4.5 0 1 1 6.5 4q-2 1-2 3"/><circle cx="16" cy="23.5" r="2" fill="#1d2340"/>'),
    'duel.html': icone('<g transform="rotate(-9 9 16)"><rect x="3" y="7" width="11" height="17" rx="2.5" fill="#d8433f"/><rect class="trait" x="3" y="7" width="11" height="17" rx="2.5"/></g><g transform="rotate(9 23 16)"><rect x="18" y="7" width="11" height="17" rx="2.5" fill="#4a7fd6"/><rect class="trait" x="18" y="7" width="11" height="17" rx="2.5"/></g>'),
    'paires.html': icone('<rect x="2" y="6" width="13" height="20" rx="3" fill="#fff"/><rect class="trait" x="2" y="6" width="13" height="20" rx="3"/><rect x="17" y="6" width="13" height="20" rx="3" fill="#fff"/><rect class="trait" x="17" y="6" width="13" height="20" rx="3"/><path fill="#d8433f" d="M8.5 11' + ETOILE + 'M23.5 11' + ETOILE + '"/>'),
     'progres.html': icone('<path class="trait gras" d="M4 27h24"/><path fill="#d8433f" d="M6 20h5v7H6z"/><path fill="#ffc83d" d="M13.500 14h5v13h-5z"/><path fill="#2f9e79" d="M21 7h5v20h-5z"/><path class="trait" d="M6 20h5v7H6zM13.500 14h5v13h-5zM21 7h5v20h-5z"/>')
  };
  // À 4 ans, l'onglet touché dit son nom, puis la page s'ouvre (tout de suite s'il n'y a pas de voix ou si le son est coupé).
  function direPuisAller(e, nom) {
    var ou = e.currentTarget.href, parti = false, voix = false;
    try { voix = speechSynthesis.getVoices().length > 0; } catch (x) { /* pas de voix */ }
    if (muet || !voix || age() !== '4' || e.defaultPrevented || e.ctrlKey || e.metaKey || e.shiftKey || e.button) return;
    function aller() { if (!parti) { parti = true; location.href = ou; } }
    e.preventDefault(); dire(nom); setTimeout(aller, 900);
  }

  // La barre du haut, la même sur toutes les pages : où l'on est, les jeux, le son, qui joue.
  function barre(ici) {
    var pages = [['index.html', 'Album', 'L’album'], ['evolution.html', 'Évolutions', 'Les évolutions'], ['defi.html', 'Défi', 'Le défi'], ['duel.html', 'Combat', 'Le combat'], ['paires.html', 'Paires', 'Les paires'], ['progres.html', 'Progrès', 'Mes progrès']];
    var h = document.createElement('header'); h.className = 'barre';
    var jeu = origine();
    h.innerHTML = '<a class="retour" href="' + (jeu ? echappe(jeu) : '../jeux/') + '" aria-label="' + (jeu ? 'Revenir au jeu' : 'Tous les jeux') + '">←</a><h1>Cartes des sciences</h1><nav>' +
      pages.map(function (p) { return '<a href="' + p[0] + '"' + (p[0] === ici ? ' aria-current="page"' : '') + ' data-page="' + p[0] + '">' + ICONES[p[0]] + p[1] + '</a>'; }).join('') +
      '</nav><button type="button" class="muet"></button><button type="button" class="qui" aria-label="Qui joue ? Changer de personnage"></button>';
    document.body.insertBefore(h, document.body.firstChild);
    pages.forEach(function (p) { un('[data-page="' + p[0] + '"]', h).addEventListener('click', function (e) { direPuisAller(e, p[2]); }); });
    function montrer() {
      document.body.dataset.age = age(); un('.qui', h).innerHTML = QuiJoue.bouton() + (Joueurs.courant() ? '<span class="pts">' + nombre(Joueurs.points()) + ' ⭐</span>' : '');
    }
    un('.qui', h).addEventListener('click', function () {
      var avant = JSON.stringify(Joueurs.courant());
      QuiJoue.ouvrir(function () { montrer(); if (JSON.stringify(Joueurs.courant()) !== avant) document.dispatchEvent(new Event('joueur')); });
    });
    function montrerSon() { var b = un('.muet', h); b.textContent = muet ? '🔇' : '🔊'; b.setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); b.setAttribute('aria-pressed', String(muet)); }
    un('.muet', h).addEventListener('click', function () { couper(!muet); });
    document.addEventListener('muet', montrerSon); montrerSon();
    montrer();
    document.addEventListener('joueur', montrer); document.addEventListener('points', montrer);
  }
  // Une page commence quand on sait qui joue, et quand le personnage a son paquet de départ.
  // Mémoire du navigateur refusée ou pleine : aucun personnage ne peut se créer, alors on joue sans.
  function gardable() { try { localStorage.setItem('cartes-essai', '1'); localStorage.removeItem('cartes-essai'); return true; } catch (e) { return false; } }
  function demarrer(suite) {
    function depart() { document.body.dataset.age = age(); if (!lire().depart) ouvrir(suite); else suite(); }
    if (Joueurs.courant() || !gardable()) depart(); else QuiJoue.ouvrir(function () { document.dispatchEvent(new Event('joueur')); depart(); });
  }

  window.Album = { lire: lire, ecrire: ecrire, un: un, tous: tous, nombre: nombre, hasard: hasard, melange: melange, faux: faux, echappe: echappe, age: age, rarete: rarete,
    effet: effet, carte: carte, image: image, dire: dire, ecran: ecran, redire: redire, taire: taire, boutonRedire: boutonRedire, carteDite: carteDite, son: son, gagner: gagner, etoile: etoile, paquets: paquets, ouvrir: ouvrir, fenetre: fenetre, barre: barre, demarrer: demarrer, forces: forces, parId: PAR_ID,
    persos: CARTES.filter(function (c) { return c.sorte === 'perso'; }), secrets: CARTES.filter(function (c) { return c.question; }), atouts: CARTES.filter(function (c) { return c.sorte !== 'perso'; }) };
})();
