// La course des dragons : le déroulement du jeu. Les dessins sont dans dessins.js, les défis dans defis.js.
(function () {
  'use strict';
  var D = window.Dessins, Q = window.Defis;
  function $(s) { return document.querySelector(s); }
  function tous(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  // jamais de « ? », « ! » ou « : » seul en début de ligne, ni de calcul coupé en deux
  function typo(s) { return String(s).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/-t-/g, '\u2011t\u2011').replace(/(\d) ([+−]) (?=\d)/g, '$1\u00a0$2\u00a0').replace(/ = /g, ' =\u00a0').replace(/(\d) (?=\d)/g, '$1\u00a0'); }
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  function borne(x, a, b) { return Math.max(a, Math.min(b, x)); }

  /* ───────────── mémoire : tout est relu avec méfiance, une sauvegarde abîmée ne bloque rien ───────────── */
  var CLE = 'course-dragons-1', mem = { son: true, 4: neuve(), 7: neuve() };
  function neuve() { return { robe: '', faits: {}, metres: 0, record: [] }; }
  function objet(o) { return o && typeof o === 'object' && !Array.isArray(o) ? o : {}; }
  try {
    var lu = objet(JSON.parse(localStorage.getItem(CLE) || 'null'));
    mem.son = lu.son !== false;
    [4, 7].forEach(function (a) {
      var o = objet(lu[a]), f = objet(o.faits), m = mem[a];
      if (typeof o.robe === 'string' && Object.prototype.hasOwnProperty.call(D.ROBES, o.robe)) m.robe = o.robe;
      Q[a].forEach(function (x) { if (f[x.id]) m.faits[x.id] = borne(Math.round(+f[x.id]) || 1, 1, 3); });
      if (isFinite(o.metres) && +o.metres > 0) m.metres = Math.min(1e7, Math.round(+o.metres));
      if (Array.isArray(o.record) && o.record.length === LONGUEUR(a) && o.record.every(function (v, i, l) { return typeof v === 'number' && isFinite(v) && v >= (i ? l[i - 1] : 0); })) m.record = o.record.slice();
    });
  } catch (e) { /* pas de mémoire : on joue quand même */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }
  function LONGUEUR(age) { return age === 4 ? 8 : 10; }   // défis dans une course

  /* ───────────── sons (WebAudio) et voix ───────────── */
  var ac = null;
  function note(f, quand, duree, forme, vol, vers) {
    if (!mem.son || document.hidden) return;
    try {
      if (!ac) ac = new (window.AudioContext || window.webkitAudioContext)();
      if (ac.state === 'suspended') ac.resume();
      var o = ac.createOscillator(), g = ac.createGain(), t = ac.currentTime + (quand || 0);
      o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.15, t + 0.02); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(ac.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { ac = null; }
  }
  var son = {
    clic: function () { note(520, 0, 0.08, 'triangle', 0.1); },
    pose: function (n) { note(300 * Math.pow(1.0595, (n || 0) * 1.5), 0, 0.13, 'triangle', 0.13); },
    pas: function () { note(660, 0, 0.12, 'triangle', 0.12); note(880, 0.09, 0.16, 'triangle', 0.12); },
    bon: function () { [523, 659, 784].forEach(function (f, i) { note(f, i * 0.09, 0.22, 'triangle', 0.15); }); [0.25, 0.62, 0.99].forEach(function (t) { note(170, t, 0.26, 'sine', 0.16, 80); }); },
    aide: function () { note(300, 0, 0.2, 'sine', 0.13); note(250, 0.16, 0.28, 'sine', 0.13); },
    fanfare: function () { [523, 659, 784, 1047, 784, 1047].forEach(function (f, i) { note(f, i * 0.13, 0.3, 'triangle', 0.15); }); }
  };
  var voix = null;
  function choisirVoix() { try { var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; } }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  // ce que la voix lit de travers : les milliers séparés, les unités abrégées, « 1 perle »
  function lisible(t) {
    return String(t).replace(/(\d)[ \u00a0](?=\d{3}(?!\d))/g, '$1').replace(/(\d+(?:,\d+)?)[ \u00a0](k?)m(?![a-zà-ÿ’])/g, function (_, n, k) { return n + ' ' + (k ? 'kilo' : '') + 'mètre' + (parseFloat(n.replace(',', '.')) >= 2 ? 's' : ''); })
      .replace(/(^|[^\d,])1[ \u00a0](?=perle|dizaine|boîte|unité)/g, '$1une ');
  }
  function dire(texte) {
    if (!mem.son || !window.speechSynthesis || !texte || document.hidden) return;
    try {
      speechSynthesis.cancel();
      var lu = lisible(texte).replace(/\u2011/g, '-').replace(/−/g, ' moins ').replace(/×/g, ' fois ').replace(/÷/g, ' divisé par ').replace(/≈/g, ', c’est à peu près ').replace(/%/g, 'pour cent').replace(/\+/g, ' plus ').replace(/=/g, ' égale ').replace(/égale {1,2}\?/g, 'égale combien ?').replace(/\? {1,2}plus/g, 'combien plus').replace(/plus {1,2}\?/g, 'plus combien'), L = window.Langues;
      var u = new SpeechSynthesisUtterance(L && L.dit ? L.dit(texte, lu) : lu);
      u.lang = 'fr-FR'; u.rate = 0.92; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : le texte reste à l'écran */ }
  }

  /* ───────────── état, minuteries, écrans ───────────── */
  var etat = { ecran: 'accueil', age: 0, mission: null, file: [], i: 0, propres: 0, q: null, pas: null, ip: 0, z: {}, verrou: false, attend: null, dit: '', course: null };
  var minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(function () { minuteries.splice(minuteries.indexOf(id), 1); f(); }, ms); minuteries.push(id); return id; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); lacherTout(); etat.verrou = false; etat.attend = null; etat.pas = null; }
  function montrer(nom) {
    etat.ecran = nom; document.body.dataset.ecran = nom;
    ['accueil', 'oeufs', 'carte', 'jeu', 'fin', 'carnet'].forEach(function (s) { $('#' + s).hidden = s !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#maison').setAttribute('aria-label', nom === 'carte' || nom === 'oeufs' ? 'Revenir au choix de l’âge' : 'Revenir à la carte');
    $('#progres').hidden = nom !== 'jeu' || !!etat.course; $('#duel').hidden = nom !== 'jeu' || !etat.course;
    $('#redire').hidden = nom === 'accueil';
  }
  // le joueur choisi (joueurs.js) : son cran, les îles ouvertes d'avance, et les grandes îles dès 9 ans ou quand les autres sont réussies. Sans joueur, rien ne change.
  var JR = window.Joueurs || {}, joueur = JR.actif ? JR.actif() : null;
  function cran() { return joueur && JR.difficulte ? JR.difficulte() : undefined; }
  function missions(age) { return Q[age]; }
  // dans une marche, l'île qui brille est la première pas encore réussie ; celles dont le joueur sait déjà le calcul (joueurs/calcul.js) sont passées
  function prochaineIle(k) {
    var age = k ? 7 : 4, l = missions(age), ici = l.map(function (m, i) { return i; }).filter(function (i) { return l[i].marche === k; }), reste = ici.filter(function (i) { return !mem[age].faits[l[i].id]; }), vise = reste;
    if (!k && joueur && JR.avance) { var n = JR.avance(l.map(function (m) { return m.des; }), l.map(function (m) { return m.connu; })); vise = reste.filter(function (i) { return i >= n; }); }
    else if (joueur && window.Calcul && Calcul.sait) vise = reste.filter(function (i) { return !(l[i].connu && Calcul.sait(l[i].connu) >= 0.8); });
    return vise.length ? vise[0] : reste.length ? reste[0] : -1;
  }
  function finie(k) { var age = k ? 7 : 4; return missions(age).every(function (m) { return m.marche !== k || mem[age].faits[m.id]; }); }
  function nbFaits(age) { return Q[age].filter(function (m) { return mem[age].faits[m.id]; }).length; }
  // le dragon grandit avec les missions réussies : cinq tailles
  function taille(n, age) { return n >= (age === 4 ? 10 : 11) ? 5 : n >= 6 ? 4 : n >= 4 ? 3 : n >= 2 ? 2 : 1; }
  function robe() { return mem[etat.age].robe || 'braise'; }
  function nomDragon() { return D.ROBES[robe()].nom; }
  function monDragon(humeur) { return D.dragon(robe(), taille(nbFaits(etat.age), etat.age), humeur); }
  function battre(el, filer) { el.classList.remove('bat', 'file'); void el.offsetWidth; el.classList.add('bat'); if (filer) el.classList.add('file'); }
  function distance(m) { return m < 1000 ? m + ' m' : String(Math.round(m / 100) / 10).replace('.', ',') + ' km'; }

  function metres(m) { return (m < 1000 ? m : Math.floor(m / 1000) + '\u00a0' + String(1000 + m % 1000).slice(1)) + '\u00a0m'; }

  /* le ciel glisse à chaque défi réussi ; le reste du temps il est immobile */
  function ciel(part) {
    var c = $('.couche'); if (!c) return;
    var reste = Math.max(0, c.offsetWidth - window.innerWidth) * borne(part, 0, 1);
    [0.35, 0.65, 1].forEach(function (v, i) { $('.c' + i).style.setProperty('--x', -Math.round(reste * v) + 'px'); });
    etat.part = part;
  }

  /* ───────────── accueil, œuf ───────────── */
  function accueil() { toutArreter(); etat.course = null; montrer('accueil'); ciel(0.15); battre($('#heros .grand')); }
  function entrer(age) { allerMarche(Q.marche0(age, cran(), finie)); }
  // les six marches ont deux dragons : celui des œufs à compter (★) et celui des calculs ; le second naît de la même couleur que le premier
  function allerMarche(k) {
    var age = k ? 7 : 4, autre = mem[k ? 4 : 7].robe; etat.marche = k; etat.age = age; document.body.dataset.age = age;
    if (!mem[age].robe && autre) { mem[age].robe = autre; noter(); }
    if (mem[age].robe) carte(); else choisirOeuf();
  }
  // tout est dit à voix haute jusqu'à la marche 2 : à six ans, on ne lit pas encore bien
  function oral() { return etat.age === 4 || etat.marche <= 2; }
  function choisirOeuf() {
    toutArreter(); montrer('oeufs'); $('#couvee').hidden = false; $('#oeufsTitre').hidden = false; $('#naissance').hidden = true;
    $('#couvee').innerHTML = Object.keys(D.ROBES).map(function (r) { return '<button type="button" class="couve" data-r="' + r + '">' + D.oeufQuiEclot(r) + '<span>' + D.ROBES[r].nom + '</span></button>'; }).join('');
    etat.dit = 'Choisis ton œuf de dragon.'; if (oral()) plusTard(function () { dire(etat.dit); }, 300);
  }
  function naitre(r) {
    if (etat.verrou) return; etat.verrou = true;
    mem[etat.age].robe = r; noter();
    $('#couvee').hidden = true; $('#oeufsTitre').hidden = true; $('#naissance').hidden = false; $('#versCarte1').hidden = true;
    $('#nouveau').innerHTML = D.oeufQuiEclot(r); $('#nouveauMot').textContent = typo('Oh ! Ça bouge…'); son.pose(2); plusTard(function () { son.pose(5); }, 500); plusTard(function () { son.pose(8); }, 1000);
    plusTard(function () {
      $('#nouveau').innerHTML = D.dragon(r, 1, 'content'); battre($('#nouveau')); son.fanfare(); fete();
      etat.dit = 'Voici ' + D.ROBES[r].nom + ' ! Réussis des calculs pour le faire grandir.'; $('#nouveauMot').textContent = typo(etat.dit); dire(etat.dit);
      $('#versCarte1').hidden = false; $('#versCarte1').focus({ preventScroll: true }); etat.verrou = false;
    }, 1600);
  }

  /* ───────────── la carte des îles ───────────── */
  function medailles(age, m) { var n = mem[age].faits[m.id], h = ''; if (n) for (var i = 0; i < (age === 4 ? 1 : n); i++) h += D.etoile(); return h; }
  function carte() {
    toutArreter(); etat.course = null;
    if (etat.mission && etat.mission.marche !== undefined) etat.marche = etat.mission.marche;      // « Mission suivante » a pu passer à la marche d'après
    etat.mission = null;
    var age = etat.age, liste = missions(age), faits = nbFaits(age), prochaine = prochaineIle(etat.marche), debut = liste.map(function (m) { return m.marche; }).indexOf(etat.marche), pose = prochaine < 0 ? debut : prochaine;
    $('#marches').innerHTML = [0, 1, 2, 3, 4, 5].map(function (k) { return '<button type="button" class="marche' + (k === etat.marche ? ' ici' : '') + (finie(k) ? ' faite' : '') + '" data-k="' + k + '" aria-pressed="' + (k === etat.marche) + '" aria-label="' + (k ? 'Étape ' + k : 'Première marche') + '">' + (k || '★') + '</button>'; }).join('');
    $('#carteDragon').innerHTML = monDragon();
    $('#carteTitre').textContent = nomDragon();
    etat.dit = faits >= liste.length ? 'Ton dragon est grand ! Tu peux rejouer où tu veux.' : faits ? 'Il a déjà volé ' + distance(mem[age].metres) + '. Choisis une île !' : 'Touche l’île dorée pour partir.';
    $('#carteTexte').textContent = typo(etat.dit);
    $('#missions').innerHTML = liste.map(function (m, i) {
      if (m.marche !== etat.marche) return '';
      var fait = !!mem[age].faits[m.id], ouvert = true, ici = i === pose;
      return '<li><button type="button" class="tuile' + (fait ? ' faite' : '') + (i === prochaine ? ' prochaine' : '') + '" data-i="' + i + '"' + (ouvert ? '' : ' disabled') + ' aria-label="Mission ' + (i - debut + 1) + ' : ' + m.titre + (fait ? ', réussie' : ouvert ? '' : ', pas encore ouverte') + '">'
        + D.ile(i, m.icone) + '<span>' + (age === 4 ? m.court : m.titre) + '</span>' + (fait ? '<i class="med">' + medailles(age, m) + '</i>' : ouvert ? '' : '<i class="verrou">' + D.cadenas() + '</i>') + (ici ? '<i class="pose">' + monDragon() + '</i>' : '') + '</button></li>';
    }).join('');
    $('#versCourse').disabled = faits < 2; $('#versCourse').textContent = 'La course';
    $('#versCourse').setAttribute('aria-label', faits < 2 ? 'La course, ouverte après deux missions' : 'La course');
    $('#versCarnet').hidden = !faits;
    montrer('carte'); ciel(Math.min(1, faits / liste.length)); disposerCarte();
    if (oral()) plusTard(function () { dire(etat.dit); }, 350);
  }
  // le chemin en serpentin : une ligne vers la droite, la suivante vers la gauche
  function disposerCarte() {
    if (etat.ecran !== 'carte') return;
    var b = $('#iles').getBoundingClientRect(), n = $('#missions').children.length, meilleur = 1, col = 4;
    for (var c = 2; c <= n; c++) { var w = b.width / c - 8, h = b.height / Math.ceil(n / c), v = Math.min(w * 0.95, h - (b.height < 340 ? 34 : 52)); if (v > meilleur + 1) { meilleur = v; col = c; } }
    $('#missions').style.setProperty('--col', col); $('#missions').style.setProperty('--ile', Math.round(Math.min(190, meilleur)) + 'px');
    tous('#missions li').forEach(function (li, i) { var r = Math.floor(i / col), k = i % col; li.style.gridRow = r + 1; li.style.gridColumn = (r % 2 ? col - k : k + 1); });
    var pts = tous('#missions li').map(function (li) { var q = li.getBoundingClientRect(); return [q.left - b.left + q.width / 2, q.top - b.top + q.height * 0.4]; });
    var d = 'M' + pts[0].map(Math.round).join(' ');
    for (var i = 1; i < pts.length; i++) { var a = pts[i - 1], z = pts[i], mx = (a[0] + z[0]) / 2, creux = Math.abs(a[1] - z[1]) < 4 ? 22 : 0; d += 'Q' + Math.round(mx + (creux ? 0 : (a[0] > b.width / 2 ? 30 : -30))) + ' ' + Math.round((a[1] + z[1]) / 2 + creux) + ' ' + z.map(Math.round).join(' '); }
    $('#chemin').innerHTML = '<path d="' + d + '"/>';
  }

  /* ───────────── une mission ou une course ───────────── */
  var dejaVus = { 4: {}, 7: {} };   // pour qu'une partie rejouée tire d'autres défis
  function lancer(i) {
    toutArreter();
    var m = missions(etat.age)[i], vus = dejaVus[etat.age];
    if (m.reserve && m.reserve(Math.random).filter(function (q) { return !vus[q.cle]; }).length < m.plan.length + 2) m.reserve(Math.random).forEach(function (q) { delete vus[q.cle]; });
    etat.course = null; etat.mission = m; etat.indice = i; etat.file = Q.partie(etat.age, m.id, vus, null, cran()); depart();
    $('#progres').innerHTML = etat.file.map(function () { return '<li><i></i></li>'; }).join('');
    montrer('jeu'); suivant();
  }
  function courir() {
    toutArreter();
    var age = etat.age, faites = Q[age].filter(function (m) { return mem[age].faits[m.id]; }).map(function (m) { return m.id; });
    etat.mission = { id: 'course', titre: 'La course' }; etat.file = Q.course(age, faites, LONGUEUR(age), null, cran());
    etat.course = { d: [], total: 0, serie: 0 }; depart();
    $('#moi').innerHTML = monDragon(); $('#ombre').innerHTML = mem[age].record.length ? monDragon() : ''; duel();
    montrer('jeu'); suivant();
  }
  function depart() { etat.i = -1; etat.propres = 0; etat.gagnes = 0; etat.extra = 0; etat.ruse = null; $('#dragon').innerHTML = monDragon(); }
  // cent mètres par défi, dix de plus à chaque réussite d'affilée ; avec de l'aide on avance quand même
  function maxCourse(age) { var t = 0; for (var i = 0; i < LONGUEUR(age); i++) t += 100 + 10 * i; return t; }
  function duel() {
    var c = etat.course, r = mem[etat.age].record, m = maxCourse(etat.age), k = c.d.length;
    $('#moi').style.left = 100 * c.total / m + '%'; $('#ombre').style.left = 100 * (k ? r[k - 1] || 0 : 0) / m + '%';
    $('#metres').textContent = metres(c.total);
    $('#duel').setAttribute('aria-label', 'Distance : ' + c.total + ' mètres' + (r.length ? ', record : ' + r[r.length - 1] + ' mètres' : ''));
  }
  function suivant() {
    etat.attend = null; etat.i++;
    if (etat.i >= etat.file.length) return etat.course ? finCourse() : gagner();
    etat.q = etat.file[etat.i]; etat.rate = false; etat.verrou = false; etat.secours = false;
    if (!etat.course) tous('#progres li').forEach(function (li, k) { li.classList.toggle('ici', k === etat.i); });
    $('#progres').setAttribute('aria-label', 'Défi ' + (etat.i + 1) + ' sur ' + etat.file.length);
    ciel((etat.i + 0.2) / etat.file.length);
    $('#dragon').innerHTML = monDragon();
    if (etat.age === 7 && etat.q.guide) secourir(''); else { etat.liste = etat.q.pas; garnir(etat.q); commencerPas(0); }
  }
  // le même calcul, avec les œufs
  function secourir(aide) { etat.secours = true; etat.liste = etat.q.secours.pas; garnir(etat.q.secours); commencerPas(0, aide); }
  function pasActuel() { return etat.liste && etat.liste[etat.ip]; }

  /* ───────────── la bulle : le texte rétrécit s'il le faut, il n'est jamais coupé ───────────── */
  function bulle(consigne, aide, bon) {
    var c = $('#consigne'), a = $('#aide');
    if (consigne !== null) c.textContent = typo(consigne);
    a.textContent = typo(aide || ''); a.className = bon ? 'bon' : ''; a.hidden = !aide; c.hidden = !!bon;
    etat.dit = bon ? aide : (aide ? aide + ' ' : '') + c.textContent;
    ajusterBulle();
  }
  function ajusterBulle() {
    var b = $('#bulle'), t = Math.min(30, Math.max(19, window.innerHeight * 0.034, window.innerWidth * 0.023));
    for (b.style.setProperty('--t', t + 'px'); t > 12 && (b.scrollHeight > b.clientHeight + 1 || b.offsetHeight > $('#guide').clientHeight + 1 || b.scrollWidth > b.clientWidth + 1); b.style.setProperty('--t', t + 'px')) t -= 1;
  }

  /* ───────────── les zones garnies d'œufs, de perles et de boîtes ───────────── */
  function dessinJeton(j) { return j.k === 'd' ? D.boiteDix(j.c) : etat.q.perles ? D.perle(j.c) : D.oeuf(j.c); }
  function colonnes(z) { var n = z.cap; return z.forme === 'boite10' || z.forme === 'aile' ? 5 : n <= 3 ? Math.max(1, n) : n === 4 ? 2 : n <= 6 ? 3 : n <= 8 ? 4 : n <= 10 ? 5 : n <= 12 ? 6 : 5; }
  function garnir(source) {
    lacherTout();
    var q = etat.q, h = '', vue = $('#zones'); etat.z = {}; etat.source = source; etat.position = null;
    vue.className = q.comparer ? 'compare' : ''; $('#plateau').classList.remove('tete'); $('#plateau').classList.toggle('etapes', !!source.etapes);
    (source.zones || []).forEach(function (z) {
      var l = [], i; for (i = 0; i < (z.d || 0); i++) l.push({ k: 'd', c: z.c || 'a' });
      for (i = 0; i < (z.u || 0); i++) l.push({ k: 'u', c: z.c || 'a' }); for (i = 0; i < (z.plus || 0); i++) l.push({ k: 'u', c: 'b' });
      etat.z[z.id] = { def: z, jetons: l };
    });
    var s = q.sujet && !etat.secours ? '<div class="sujet' + (q.sujet.mains > 5 ? ' large' : '') + '">' + (q.sujet.de ? D.de(q.sujet.de) : D.mains(q.sujet.mains)) + '</div>' : '';
    var zs = (source.zones || []).map(function (z) { return zoneHTML(z); });
    if (source.piste) { vue.className = 'droite'; h = droiteHTML(source.piste); }
    else if (q.comparer) h = '<div class="duo2">' + zs[0] + zs[1] + '</div>' + (zs[2] || '');
    else h = s + zs.join('');
    vue.innerHTML = h;
    Object.keys(etat.z).forEach(remplir);
    if (source.etapes) { vue.className = 'marches'; vue.innerHTML = '<ol></ol>'; }      // les grandes îles : le calcul en petites étapes, écrites l'une après l'autre
    else if (!h && etat.age === 7) { $('#plateau').classList.add('tete'); vue.innerHTML = donnees(q) + '<button type="button" class="gros clair oeufsBtn" id="avecOeufs">Je veux ' + (q.secours.etapes ? 'les étapes' : q.secours.piste ? 'la droite des nombres' : q.perles ? 'les perles' : 'les œufs') + '</button>'; }
    ajuster();
  }
  // un petit problème : ce que l'histoire donne, et ce qu'on cherche, sans dire s'il faut ajouter ou enlever
  function donnees(q) {
    if (!q.vu) return ''; var km = q.histoire === 'vole';
    return '<div id="donnees">' + [q.a, q.b, '?'].map(function (n, i) { return '<div class="donnee' + (i === 2 ? ' cherche' : '') + '">' + (km ? D.dragon('mousse', 1) : q.perles ? D.perle(i ? 'b' : 'a') : D.oeuf(i ? 'b' : 'a')) + '<b>' + n + (km ? '\u00a0km' : '') + '</b><span>' + q.vu[i] + '</span></div>'; }).join('') + '</div>';
  }
  function zoneHTML(z) {
    var c = colonnes(z), r = z.forme === 'boite10' || z.forme === 'aile' ? 2 : Math.ceil(z.cap / c), cd = z.capd ? Math.min(3, z.capd) : 0, h = '';
    h += '<div class="zone ' + z.forme + (z.id === 'd' ? ' dr' : '') + '" data-z="' + z.id + '">';
    if (z.forme === 'bebe') h += '<div class="tete2">' + D.dragon(z.id === 'g' ? 'mousse' : 'prune', 1) + '</div>';
    if (cd) h += '<div class="grille dix" style="--c:' + cd + ';--r:' + Math.ceil(z.capd / cd) + '"></div>';
    if (z.cap || !cd) h += '<div class="grille un" style="--c:' + c + ';--r:' + Math.max(1, r) + '">' + (z.forme === 'boite10' ? new Array(11).join('x').split('').map(function (_, i) { return '<i class="case" style="grid-area:' + (Math.floor(i / 5) + 1) + '/' + (i % 5 + 1) + '"></i>'; }).join('') : '') + '</div>';
    if (z.forme === 'nid') h += D.nid();
    if (z.forme === 'aile') h += D.aileOuverte();
    if (z.nombre) h += '<b class="nombre">' + z.u + '</b>';
    return h + '</div>';
  }
  function zoneEl(id) { return $('#zones .zone[data-z="' + id + '"]'); }
  // pose les jetons manquants et range les autres à leur place
  function remplir(id) {
    var z = etat.z[id], el = zoneEl(id); if (!el) return;
    ['d', 'u'].forEach(function (k) {
      var g = el.querySelector(k === 'd' ? '.dix' : '.un'); if (!g) return;
      var c = +g.style.getPropertyValue('--c'), rangs = +g.style.getPropertyValue('--r'), bas = z.def.forme === 'nid';   // dans un nid, on remplit par le bas
      z.jetons.filter(function (j) { return j.k === k; }).forEach(function (j, i) {
        if (!j.el) { j.el = document.createElement('span'); j.el.className = 'jeton ' + k; j.el.innerHTML = dessinJeton(j); }
        j.el.style.gridArea = (bas ? rangs - Math.floor(i / c) : Math.floor(i / c) + 1) + '/' + (i % c + 1);
        if (j.el.parentNode !== g) g.appendChild(j.el);
      });
    });
  }
  // la plus grande taille d'œuf qui tient dans le plateau
  function ajuster() {
    if (etat.ecran !== 'jeu') return;
    if (etat.source && etat.source.piste) { tracerDroite(); return; }
    var p = $('#plateau'), v = $('#zones'), o = Math.min(136, Math.max(p.clientHeight, p.clientWidth) / 3);
    if (!v.querySelector('.zone, .sujet, .paires') || v.querySelector('.pierres')) return;
    for (o = Math.floor(o); o > 20; o -= o > 60 ? 3 : 1) { p.style.setProperty('--o', o + 'px'); if (v.scrollHeight <= v.clientHeight + 1 && v.scrollWidth <= v.clientWidth + 1 && tient(v)) break; }
  }
  function tient(v) { var b = v.getBoundingClientRect(); return tous('.zone, .sujet, .paires', v).every(function (z) { var r = z.getBoundingClientRect(); return r.top >= b.top - 2 && r.bottom <= b.bottom + 2 && r.left >= b.left - 2 && r.right <= b.right + 2; }); }
  function valeur(id) { return etat.z[id].jetons.reduce(function (s, j) { return s + (j.k === 'd' ? 10 : 1); }, 0); }
  function comptes() { var o = {}; Object.keys(etat.z).forEach(function (id) { o[id] = valeur(id); }); return o; }

  /* ───────────── dérouler les étapes d'un défi ───────────── */
  function commencerPas(i, aide) {
    lacherTout();
    etat.ip = i; etat.essais = 0; etat.debut = Date.now(); etat.verrou = false; etat.saisie = '';
    var p = pasActuel(), r = $('#reponse'); etat.pas = p;
    tous('#zones .jeton em').forEach(function (e) { e.remove(); });
    tous('#zones .zone').forEach(function (z) {
      var id = z.dataset.z, actif = (p.t === 'mets' && (p.de.indexOf(id) >= 0 || p.vers.indexOf(id) >= 0)) || ((p.t === 'touche' || p.t === 'verse') && p.parmi.indexOf(id) >= 0);
      z.classList.toggle('active', actif); z.classList.toggle('bouton', p.t === 'touche' || p.t === 'verse'); z.classList.toggle('appel', p.t === 'mets' && p.de.indexOf(id) >= 0); z.classList.remove('elue', 'bonne');
      if (actif) { z.tabIndex = 0; z.setAttribute('role', 'button'); z.setAttribute('aria-label', nommer(id)); } else { z.removeAttribute('tabindex'); z.removeAttribute('role'); z.removeAttribute('aria-label'); }
    });
    if (etat.source && etat.source.etapes) $('#zones ol').innerHTML = (i + 1 < etat.liste.length ? '<li class="but">' + typo(etat.q.calc) + '</li>' : '') + etat.liste.slice(0, i).map(function (x) { return '<li>' + typo(x.calc.replace('?', x.bon)) + '</li>'; }).join('');
    calcul(); if ($('#avecOeufs')) $('#avecOeufs').hidden = p.t === 'choix'; if ($('#donnees')) $('#donnees').hidden = p.t !== 'choix';   // d'abord choisir le calcul, ensuite les œufs
    if (p.t === 'choix') r.innerHTML = p.o.map(function (v) { return '<button type="button" class="carte ' + (p.forme || 'nombre') + '" data-v="' + v + '" aria-label="' + (p.forme === 'de' ? 'dé ' : p.forme === 'mains' ? 'doigts : ' : '') + v + '">' + (p.forme === 'de' ? D.de(v) : p.forme === 'mains' ? D.mains(v) : p.forme === 'calcul' ? v.replace(/ /g, '\u00a0') : v + '<span class="points" aria-hidden="true">' + new Array(v + 1).join('<i></i>') + '</span>') + '</button>'; }).join('');
    else if (p.t === 'clavier') r.innerHTML = '<div id="clavier">' + (window.matchMedia('(orientation: landscape) and (max-height: 500px)').matches ? [1, 2, 3, 4, 5, 6, 7, 8, 9, 'e', 0, 'ok'] : [1, 2, 3, 4, 5, 'e', 6, 7, 8, 9, 0, 'ok']).map(function (t) { return t === 'e' ? '<button type="button" class="eff" data-t="e" aria-label="Effacer"><svg viewBox="0 0 24 24"><path d="M9 5h12v14H9l-6-7zM12 9l6 6M18 9l-6 6" fill="none" stroke="currentColor" stroke-width="2.4" stroke-linejoin="round" stroke-linecap="round"/></svg></button>' : t === 'ok' ? '<button type="button" class="ok" data-t="ok">OK</button>' : '<button type="button" data-t="' + t + '">' + t + '</button>'; }).join('') + '</div>';
    else if (p.t === 'pierre') { r.innerHTML = ''; poserPierres(p); }
    else r.innerHTML = p.bouton || p.t === 'saut' ? '<button type="button" class="gros" id="pret">C’est prêt !</button>' : '';
    r.dataset.vide = r.innerHTML ? '' : '1';
    bulle(p.dire, aide || ''); battre($('#dragon'));
    ajuster();
    if (etat.age === 4 && p.bouton) etat.dit += ' Quand tu as fini, touche le bouton.';   // le bouton n'est écrit qu'en lettres
    if (p.t === 'clavier' && p.calc) etat.dit += ' ' + p.calc;      // le bouton « écouter » dit aussi le calcul
    if (oral()) { var t = etat.dit; plusTard(function () { dire(t); }, 250); }
  }
  function nommer(id) { return { pre: 'la réserve', nid: 'le nid', boite: 'la boîte de 10', part: 'à part', g: 'à gauche', d: 'à droite', x: 'premier groupe', y: 'deuxième groupe', z: 'troisième groupe' }[id] || id; }
  function calcul(juste) {
    var p = pasActuel(), c = $('#calc'), t = (p && p.calc) || (etat.age === 7 && (p.forme !== 'calcul') && etat.q.calc) || '';
    c.hidden = !t; if (!t) return; c.classList.toggle('long', t.length > 17);
    var v = p.t === 'clavier' ? (juste !== undefined ? juste : etat.saisie) : '';
    c.innerHTML = t.replace(/ /g, '\u00a0').replace('?', '<span class="trou' + (v === '' ? ' vide' : '') + '">' + (v === '' ? '?' : v) + '</span>');
  }
  function secoue(el) { if (!el) return; el.classList.remove('secoue'); void el.offsetWidth; el.classList.add('secoue'); }
  function erreur(el, texte, reponse) {
    etat.rate = true; etat.essais++; son.aide(); secoue(el);
    if (etat.essais > 1 && reponse !== undefined) texte = (etat.age === 7 ? texte + ' ' : '') + 'La réponse est ' + reponse + '.';
    bulle(null, texte); if (oral()) dire(texte);
  }
  function pasFait() {
    lacherTout(); etat.verrou = true;
    if (etat.ip + 1 < etat.liste.length) { son.pas(); plusTard(function () { commencerPas(etat.ip + 1); }, etat.age === 4 ? 650 : 500); }
    else reussi();
  }
  function reussi() {
    var q = etat.q, net = !etat.rate, c = etat.course, gain = net ? 100 : 60;
    etat.verrou = true; etat.gagnes++; if (net) etat.propres++;
    var su = /^(\d+) ([+−×÷]) (\d+) = \?$/.exec(q.calc || ''); if (su && window.Calcul) Calcul.dit(su[1], su[2], su[3], net);      // les points du joueur dépendent de ce qu'il sait déjà
    // un calcul raté : à la fin, la ruse qui va bien pour lui (« Calculer malin »)
    var pc = /^(\d+) % de/.exec(q.calc || ''); if (!su && q.mission === 'reunir' && q.a && q.b) su = [0, q.a, '+', q.b]; if (!net && window.Ruses && (su || pc)) etat.ruse = Ruses.lien((su || pc)[1], su ? su[2] : '%', su ? su[3] : 0, 'jeu-calcul', cran() || etat.age) || etat.ruse;
    if (JR.resultat) JR.resultat(net);
    if (c) { gain = net ? 100 + 10 * c.serie : 50; c.serie = net ? c.serie + 1 : 0; c.total += gain; c.d.push(c.total); duel(); }
    else {
      var li = tous('#progres li')[etat.i]; if (li) { li.classList.remove('ici'); li.classList.add('fait'); if (net) li.classList.add('net'); }
      // un défi raté revient sous une autre forme, deux fois au plus ; la seconde fois, un cran plus facile
      if (!net && etat.extra < 2) { etat.extra++; var plus = Q.piocher(etat.age, q.mission, etat.extra > 1 ? Math.max(1, q.niv - 1) : q.niv, dejaVus[etat.age], null, cran()); plus.guide = false; etat.file.push(plus); $('#progres').insertAdjacentHTML('beforeend', '<li><i></i></li>'); }
    }
    mem[etat.age].metres += gain; noter();
    if (q.comparer) montrerPaires();
    if ($('#avecOeufs')) $('#avecOeufs').remove();
    son.bon(); $('#dragon').innerHTML = monDragon('content'); battre($('#dragon'), true); eclats($('#dragon'));
    ciel((etat.i + 1) / etat.file.length);
    bulle(null, q.fait, true); if (etat.age === 4) dire(q.fait);
    $('#reponse').innerHTML = '<button type="button" class="gros" id="suite">' + (etat.i + 1 >= etat.file.length ? 'Bravo !' : 'Continuer') + '</button>'; $('#reponse').dataset.vide = '';
    $('#suite').focus({ preventScroll: true }); ajuster();
    etat.attend = suivant;
    if (etat.age === 4) plusTard(function () { if (etat.attend) suivant(); }, Math.max(3600, q.fait.length * 95));
  }

  /* choix d'une carte */
  function choisir(b) {
    var p = etat.pas; if (etat.verrou || !p || p.t !== 'choix' || b.disabled) return;
    if (b.dataset.v === String(p.bon)) { b.classList.add('bonne'); tous('#reponse .carte').forEach(function (c) { if (c !== b) c.classList.add('pale'); }); numeroter(p.montre); return pasFait(); }
    b.classList.add('non'); b.disabled = true; numeroter(p.montre);
    erreur(b, p.aide(isNaN(+b.dataset.v) ? b.dataset.v : +b.dataset.v), etat.age === 7 ? p.bon : undefined);
  }
  function numeroter(id) { if (!id || !etat.z[id]) return; etat.z[id].jetons.forEach(function (j, i) { if (!j.el.querySelector('em')) j.el.insertAdjacentHTML('beforeend', '<em>' + (i + 1) + '</em>'); }); }

  /* clavier à l'écran, ou celui de l'ordinateur */
  function taper(t) {
    var p = etat.pas; if (etat.verrou || !p || p.t !== 'clavier') return;
    if (t === 'e') { etat.saisie = etat.saisie.slice(0, -1); son.clic(); return calcul(); }
    if (t !== 'ok') { if (etat.saisie.length < 3) etat.saisie = (etat.saisie === '0' ? '' : etat.saisie) + t; son.clic(); return calcul(); }
    if (etat.saisie === '') return secoue($('#calc'));
    var v = +etat.saisie;
    if (v === p.bon) { calcul(v); return pasFait(); }
    var texte = p.aide(v); etat.saisie = '';
    // de tête, une erreur ouvre les œufs : on refait le chemin ensemble
    if (!etat.secours) { etat.rate = true; son.aide(); return secourir(texte); }
    erreur($('#calc'), texte, p.bon); calcul();
  }

  /* toucher un nid ; verser deux nids dans la boîte */
  function montrerPaires() {
    var a = valeur('g'), b = valeur('d'), n = Math.max(a, b), h = '<div class="paires" style="--c:' + n + '">';
    for (var i = 0; i < n; i++) h += (i < a ? '<span class="jeton' + (i >= b ? ' seul' : '') + '" style="grid-area:1/' + (i + 1) + '">' + D.oeuf('a') + '</span>' : '') + (i < Math.min(a, b) ? '<i style="grid-area:2/' + (i + 1) + '"></i>' : '') + (i < b ? '<span class="jeton' + (i >= a ? ' seul' : '') + '" style="grid-area:3/' + (i + 1) + '">' + D.oeuf('c') + '</span>' : '');
    $('#zones').innerHTML = h + '</div>'; ajuster();
  }
  function toucherZone(el) {
    var p = etat.pas, id = el.dataset.z; if (etat.verrou || !p || p.parmi.indexOf(id) < 0) return;
    if (p.t === 'touche') {
      if (id === p.bon) { el.classList.add('bonne'); return pasFait(); }
      // les paires s'affichent, puis les nids reviennent pour réessayer
      erreur(el, p.aide()); etat.verrou = true;
      plusTard(function () { montrerPaires(); }, 500);
      plusTard(function () { garnir(etat.source); var t = $('#aide').textContent; commencerPas(etat.ip); bulle(null, t); taire(); }, 5200);
      return;
    }
    el.classList.toggle('elue'); son.clic();
    var pris = p.parmi.filter(function (x) { return zoneEl(x).classList.contains('elue'); });
    if (pris.length < 2) return;
    etat.verrou = true;
    var a = valeur(pris[0]), b = valeur(pris[1]);
    if (a + b !== p.somme) { erreur(null, p.aide(a, b)); pris.forEach(function (x) { secoue(zoneEl(x)); }); plusTard(function () { pris.forEach(function (x) { zoneEl(x).classList.remove('elue'); }); etat.verrou = false; }, 700); return; }
    pris.forEach(function (x) { while (etat.z[x].jetons.length) passer(etat.z[x].jetons[0], x, p.vers); });
    pris.forEach(function (x) { var e = zoneEl(x); e.classList.remove('elue'); e.style.visibility = 'hidden'; });
    plusTard(pasFait, 500);
  }

  /* ───────────── déplacer : un doigt à la fois, au toucher ou en glissant ───────────── */
  var prise = null, leveAvant = -1000;
  function lacherTout() { if (prise) { if (prise.el) { prise.el.classList.remove('porte'); prise.el.style.transform = ''; } prise = null; } tous('.vise').forEach(function (z) { z.classList.remove('vise'); }); }
  function glisse(el, avant) {   // l'objet glisse de son ancienne place à la nouvelle ; rien n'attend la fin de l'animation
    if (CALME.matches || !el.animate) return;
    var r = el.getBoundingClientRect(), dx = avant.left - r.left, dy = avant.top - r.top;
    if (dx || dy) el.animate([{ transform: 'translate(' + dx + 'px,' + dy + 'px)' }, { transform: 'none' }], { duration: 260, easing: 'cubic-bezier(.3,.8,.4,1)' });
  }
  function passer(j, de, vers) {
    var avant = j.el.getBoundingClientRect(), l = etat.z[de].jetons;
    l.splice(l.indexOf(j), 1); etat.z[vers].jetons.push(j); j.el.classList.remove('elu', 'porte'); j.el.style.transform = '';
    remplir(de); remplir(vers); glisse(j.el, avant);
  }
  function permis(p, de) { return p.de.indexOf(de) >= 0 || (p.bouton && p.vers.indexOf(de) >= 0); }
  function cibles(p, de) { return (p.bouton ? p.de.concat(p.vers) : p.vers).filter(function (z) { return z !== de; }); }
  function place(vers, k) { var z = etat.z[vers], d = z.def; return z.jetons.filter(function (j) { return j.k === k; }).length < ((k === 'd' ? d.capd : d.forme === 'boite10' || d.forme === 'aile' ? 10 : d.cap) || 0); }
  function deplacer(j, de, vers) {
    var p = etat.pas; if (!place(vers, j.k)) { secoue(zoneEl(vers)); return; }
    passer(j, de, vers);
    var n = etat.z[vers].jetons.length; son.pose(n);
    if (p.compte === 1) { j.el.insertAdjacentHTML('beforeend', '<em>' + n + '</em>'); if (etat.age === 4) dire(String(n)); }
    if (!p.bouton && atteint(p)) { etat.verrou = true; plusTard(pasFait, p.compte === 1 ? 700 : 350); }
  }
  function atteint(p) { return Object.keys(p.but).every(function (z) { return valeur(z) === p.but[z]; }); }
  function zoneSous(x, y, liste, marge) {
    var mieux = null, dist = marge;
    liste.forEach(function (id) { var e = zoneEl(id), r = e.getBoundingClientRect(), dx = Math.max(r.left - x, 0, x - r.right), dy = Math.max(r.top - y, 0, y - r.bottom), d = Math.hypot(dx, dy); if (d < dist) { dist = d; mieux = id; } });
    return mieux;
  }
  function jetonProche(id, x, y, quoi) {
    var m = null, d0 = 1e9;
    etat.z[id].jetons.forEach(function (j) { if (j.k !== quoi) return; var r = j.el.getBoundingClientRect(), d = Math.hypot(r.left + r.width / 2 - x, r.top + r.height / 2 - y); if (d < d0) { d0 = d; m = j; } });
    return m;
  }
  function baisse(e) {
    var p = etat.pas; if (prise || etat.verrou || !p || e.button > 0) return;
    if (p.t === 'saut') { var g = e.target.closest('.regle'); if (!g) return; prise = { id: e.pointerId, saut: 1 }; try { $('#plateau').setPointerCapture(e.pointerId); } catch (x) { /* rien */ } allerVers(e.clientX); return; }
    if (p.t !== 'mets') return;
    var id = zoneSous(e.clientX, e.clientY, Object.keys(etat.z), 14); if (!id) return;
    var j = permis(p, id) ? jetonProche(id, e.clientX, e.clientY, p.quoi) : null;
    prise = { id: e.pointerId, zone: id, j: j, el: j && j.el, x: e.clientX, y: e.clientY, bouge: false, t: Date.now() };
    try { $('#plateau').setPointerCapture(e.pointerId); } catch (x) { /* rien */ }
  }
  function mouvement(e) {
    if (!prise || e.pointerId !== prise.id) return;
    if (prise.saut) return allerVers(e.clientX);
    var dx = e.clientX - prise.x, dy = e.clientY - prise.y;
    if (!prise.j || (!prise.bouge && Math.hypot(dx, dy) < 14)) return;   // un doigt qui tremble reste un toucher
    prise.bouge = true; prise.el.classList.add('porte'); prise.el.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.12)';
    var c = zoneSous(e.clientX, e.clientY, cibles(etat.pas, prise.zone), 34);
    tous('#zones .zone').forEach(function (z) { z.classList.toggle('vise', z.dataset.z === c); });
  }
  function leve(e) {
    if (!prise || e.pointerId !== prise.id) return;
    var pr = prise, p = etat.pas; 
    if (pr.saut) { prise = null; return; }
    var c = pr.bouge && e.type === 'pointerup' ? zoneSous(e.clientX, e.clientY, cibles(p, pr.zone), 34) : null, avant = pr.el && pr.el.getBoundingClientRect();
    lacherTout();
    if (e.type !== 'pointerup' || etat.verrou) return;
    if (pr.bouge) { if (c) deplacer(pr.j, pr.zone, c); else glisse(pr.el, avant); return; }
    // double toucher : un seul œuf part. On compare les instants où le doigt s'est levé, pas ceux où le jeu s'en occupe : une tablette lente les écarte
    var q = e.timeStamp; if (q - leveAvant < 230) return; leveAvant = q;
    toucheMets(pr.zone, pr.j);
  }
  function toucheMets(zone, j) {
    var p = etat.pas; if (etat.verrou || !p || p.t !== 'mets') return;
    if (p.de.indexOf(zone) >= 0) {
      j = j || etat.z[zone].jetons.filter(function (x) { return x.k === p.quoi; })[0]; if (!j) return;
      if (p.vers.length === 1) return deplacer(j, zone, p.vers[0]);
      // deux destinations : on choisit d'abord l'objet, puis on touche où il va
      var deja = j.el.classList.contains('elu'); tous('.jeton.elu').forEach(function (x) { x.classList.remove('elu'); }); if (!deja) j.el.classList.add('elu'); son.clic(); return;
    }
    if (p.vers.length > 1 && p.vers.indexOf(zone) >= 0) {
      var src = etat.z[p.de[0]], pris = src.jetons.filter(function (x) { return x.el.classList.contains('elu'); })[0] || src.jetons[src.jetons.length - 1];
      if (pris) return deplacer(pris, p.de[0], zone);
    }
    if (p.bouton && p.vers.indexOf(zone) >= 0 && j) { if (p.vers.length === 1 && j.c === etat.z[zone].def.c && etat.z[zone].def.forme === 'boite10') return; return deplacer(j, zone, p.de[0]); }
    if (p.ailleurs && p.vers.indexOf(zone) < 0) { son.aide(); secoue(zoneEl(zone)); bulle(null, p.ailleurs); }
  }
  // à partir de la deuxième erreur, on dit combien en mettre
  function precise(p) {
    if (p.vers.length > 1) return ' Il en faut ' + p.but[p.vers[0]] + ' de chaque côté.';
    var n = p.but[p.vers[0]] - valeur(p.vers[0]);
    return n > 0 ? ' Mets-en encore ' + n + '.' : n < 0 ? ' Enlève-en ' + -n + '.' : '';
  }
  function pret() {
    var p = etat.pas; if (etat.verrou || !p) return;
    if (p.t === 'saut') { if (etat.position === p.vers) return pasFait(); return erreur($('.pion'), p.aide(etat.position)); }
    if (p.t !== 'mets' || !p.bouton) return;
    if (atteint(p)) return pasFait();
    erreur(null, p.aide(comptes()) + (etat.essais ? precise(p) : '')); p.vers.forEach(function (z) { secoue(zoneEl(z)); });
  }

  /* ───────────── la droite des nombres ───────────── */
  function droiteHTML(d) { etat.position = d.de; return '<div class="regle"><svg></svg><div class="pion">' + monDragon() + '</div></div><div class="fleches"><button type="button" class="gros clair" data-saut="-1" aria-label="Un saut en arrière">←&nbsp;1</button><button type="button" class="gros clair" data-saut="1" aria-label="Un saut en avant">1&nbsp;→</button></div>'; }
  function repere() { var r = $('.regle'), d = etat.source.piste, w = r.clientWidth, u = w / (d.max - d.min + 1); return { r: r, d: d, w: w, h: r.clientHeight, u: u, x: function (n) { return (n - d.min + 0.5) * u; } }; }
  function tracerDroite() {
    var r = $('.regle'); if (!r || etat.ecran !== 'jeu') return;
    var g = repere(), y = g.h - 40, h = '<path d="M4 ' + y + 'H' + (g.w - 4) + '" stroke="#33224a" stroke-width="5" stroke-linecap="round"/>', n, base = (etat.pas && etat.pas.t === 'saut' ? etat.pas.de : etat.source.piste.de), k = 0;
    for (n = g.d.min; n <= g.d.max; n++) { var dix = n % 10 === 0; h += '<path d="M' + g.x(n) + ' ' + (y - (dix ? 13 : 8)) + 'v' + (dix ? 26 : 16) + '" stroke="' + (dix ? '#ff7a5c' : '#33224a') + '" stroke-width="' + (dix ? 7 : 4) + '" stroke-linecap="round"/><text x="' + g.x(n) + '" y="' + (y + 32) + '"' + (dix ? ' style="fill:#c9402a"' : '') + '>' + n + '</text>'; }
    var pas = etat.position > base ? 1 : -1, arc = Math.min(44, g.u);
    for (n = base; n !== etat.position; n += pas) { k++; var a = g.x(n), b = g.x(n + pas); h += '<path d="M' + a + ' ' + (y - 14) + 'Q' + (a + b) / 2 + ' ' + (y - 14 - arc) + ' ' + b + ' ' + (y - 14) + '" fill="none" stroke="#7a3fc0" stroke-width="4" stroke-linecap="round"/>' + (n + pas === etat.position ? '' : '<text x="' + (a + b) / 2 + '" y="' + (y - 20 - arc / 2) + '" style="fill:#7a3fc0;font-size:15px">' + k + '</text>'); }
    if (k) h += '<text x="' + borne(g.x(etat.position), 40, g.w - 40) + '" y="16" style="fill:#7a3fc0">' + k + ' saut' + (k > 1 ? 's' : '') + '</text>';
    var s = r.querySelector('svg'); s.setAttribute('viewBox', '0 0 ' + g.w + ' ' + g.h); s.innerHTML = h;
    r.querySelector('.pion').style.transform = 'translateX(' + Math.round(g.x(etat.position)) + 'px)';
  }
  function placerDragon(n) { var d = etat.source.piste; n = borne(n, d.min, d.max); if (n === etat.position) return; etat.position = n; son.pose(Math.abs(n - etat.pas.de)); tracerDroite(); }
  function allerVers(x) { var g = repere(), b = g.r.getBoundingClientRect(); placerDragon(Math.floor((x - b.left) / g.u) + g.d.min); }

  /* ───────────── le chemin de pierres ───────────── */
  function poserPierres(p) {
    var h = '', c = $('#plateau').clientWidth > 600 ? 10 : 5;
    for (var n = 1; n <= 10; n++) h += '<button type="button" class="pierre' + (n === p.de ? ' ici' : '') + '" data-n="' + n + '">' + n + (n === p.de ? '<i class="pion">' + monDragon() + '</i>' : '') + '</button>';
    $('#zones').innerHTML = '<div class="sujet">' + D.de(etat.q.n) + '</div><div class="pierres" style="--c:' + c + '">' + h + '</div>';
    var cote = $('#plateau').clientHeight; $('#plateau').style.setProperty('--o', borne(cote / (c === 5 ? 8 : 5), 26, 62) + 'px');
  }
  function compterSauts(p, jusque) { tous('.pierre').forEach(function (e) { var n = +e.dataset.n - p.de, em = e.querySelector('em'); if (em) em.remove(); if (n > 0 && n <= jusque) e.insertAdjacentHTML('beforeend', '<em>' + n + '</em>'); }); }
  function pierre(b) {
    var p = etat.pas, n = +b.dataset.n; if (etat.verrou || !p || p.t !== 'pierre') return;
    if (n !== p.bon) { erreur(b, p.aide(n)); compterSauts(p, p.sauts); return; }
    etat.verrou = true; compterSauts(p, 0); b.classList.add('but');
    var pion = $('.pierre .pion');
    for (var k = 1; k <= p.sauts; k++) (function (k) { plusTard(function () { var ou = $('.pierre[data-n="' + (p.de + k) + '"]'), av = pion.getBoundingClientRect(); ou.appendChild(pion); glisse(pion, av); compterSauts(p, k); son.pose(k); }, k * 330); })(k);
    plusTard(pasFait, p.sauts * 330 + 450);
  }

  /* ───────────── fin d'une mission, fin d'une course ───────────── */
  function gagner() {
    var age = etat.age, m = etat.mission, deja = !!mem[age].faits[m.id], avant = taille(nbFaits(age), age), adresse = '';
    var rates = etat.gagnes - etat.propres, n = rates === 0 ? 3 : rates <= 2 ? 2 : 1;
    mem[age].faits[m.id] = Math.max(mem[age].faits[m.id] || 0, n); noter();
    // un paquet de cartes par mission, une seule fois (la raison le garantit aussi du côté de l'album)
    if (!deja) { try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(String(age), 'calcul-' + age + '-' + m.id) || ''; } catch (e) { adresse = ''; } }
    var apres = taille(nbFaits(age), age), grandi = apres > avant, suite = etat.indice + 1 < missions(age).length;
    etat.finTexte = grandi ? (apres === 5 ? nomDragon() + ' est devenu un très grand dragon !' : nomDragon() + ' a grandi !') : nomDragon() + ' vole de mieux en mieux.';
    ecranFin('Mission réussie !', etat.finTexte + ' Il a volé ' + distance(mem[age].metres) + ' en tout.', m.savoir, grandi);
    $('#finEtoiles').innerHTML = age === 4 ? D.etoile() : [1, 2, 3].map(function (k) { return D.etoile(k <= n); }).join('');
    $('#finEtoiles').setAttribute('aria-label', age === 4 ? 'Une étoile gagnée' : n + ' étoile' + (n > 1 ? 's' : '') + ' sur 3');
    var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    $('#encore').hidden = !suite; $('#encore').textContent = 'Mission suivante'; $('#encore').dataset.i = etat.indice + 1;
    (suite ? $('#encore') : $('#versCarte2')).focus({ preventScroll: true });
    etat.dit = 'Mission réussie ! ' + etat.finTexte + ' À retenir : ' + m.savoir + ditRuse(); var dit = etat.dit; plusTard(function () { dire(dit); }, 500);
  }
  function finCourse() {
    var age = etat.age, c = etat.course, r = mem[age].record, vieux = r.length ? r[r.length - 1] : 0, t = c.total, m = maxCourse(age), titre, texte;
    if (t > vieux) { mem[age].record = c.d.slice(); noter(); }
    if (t === m) { titre = 'Vol parfait !'; texte = metres(t) + ' : on ne peut pas aller plus loin.'; }
    else if (!vieux) { titre = 'Quel beau vol !'; texte = metres(t) + ' : c’est ton premier record.'; }
    else if (t > vieux) { titre = 'Nouveau record !'; texte = metres(t) + ', c’est ' + (t - vieux) + ' m de plus qu’avant.'; }
    else if (t === vieux) { titre = 'Record égalé !'; texte = metres(t) + ', exactement comme ton meilleur vol.'; }
    else { titre = 'Beau vol !'; texte = metres(t) + '. Ton record reste à ' + metres(vieux) + '.'; }
    ecranFin(titre, texte, age === 4 ? '' : 'Chaque réussite d’affilée donne de l’élan : 10 mètres de plus à chaque fois.', false);
    $('#finEtoiles').innerHTML = ''; $('#paquet').hidden = true; $('#encore').hidden = false; $('#encore').textContent = 'Refaire la course'; $('#encore').dataset.i = 'course'; $('#encore').focus({ preventScroll: true });
    etat.dit = titre + ' ' + texte + ditRuse(); var dit = etat.dit; plusTard(function () { dire(dit); }, 500);
  }
  function ditRuse() { return etat.ruse ? ' ' + etat.ruse.dit : ''; }
  function ecranFin(titre, texte, savoir, grandi) {
    toutArreter(); montrer('fin'); ciel(1);
    $('#finTitre').textContent = typo(titre); $('#finTexte').textContent = typo(texte); $('#finSavoir').hidden = !savoir; $('#finSavoir p').textContent = typo(savoir);
    var ru = $('#ruse'); ru.hidden = !etat.ruse; if (etat.ruse) { ru.href = etat.ruse.href; ru.querySelector('span').textContent = etat.ruse.texte; }
    var d = $('#finDragon'); d.innerHTML = monDragon('content'); d.classList.remove('grandit'); battre(d); if (grandi) d.classList.add('grandit');
    son.fanfare(); fete();
  }

  /* ───────────── le carnet de ruses ───────────── */
  function carnet() {
    toutArreter(); var age = etat.age;
    $('#ruses').innerHTML = missions(age).map(function (m, i) { var ok = mem[age].faits[m.id]; if (!ok && m.marche !== etat.marche) return ''; return '<li><button type="button" class="ruse' + (ok ? '' : ' cachee') + '" data-i="' + i + '"' + (ok ? '' : ' disabled') + '>' + D.ile(i, m.icone) + '<span><b>' + m.titre + '</b>' + (ok ? typo(m.savoir) : 'À découvrir') + '</span></button></li>'; }).join('');
    etat.dit = 'Touche une ruse pour l’écouter.'; montrer('carnet'); $('#ruses').scrollTop = 0;
  }

  /* ───────────── petites fêtes (le canvas ne tourne que tant qu'il reste des confettis) ───────────── */
  var grains = [], enRoute = false, COULEURS = ['#ffd23f', '#ff7a5c', '#5cbf6a', '#58c4e8', '#b78bea', '#ffb1c8'];
  function semer(x, y, n, force) {
    if (CALME.matches || document.hidden) return;
    for (var i = 0; i < n; i++) { var a = Math.random() * 6.28, v = force * (0.4 + Math.random()); grains.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v - force * 0.6, r: 4 + Math.random() * 5, c: COULEURS[i % 6], t: 1, a: Math.random() * 6 }); }
    if (!enRoute) { enRoute = true; requestAnimationFrame(tourner); }
  }
  function tourner() {
    var cv = $('#fete'), k = Math.min(window.devicePixelRatio || 1, 1.5), w = window.innerWidth, h = window.innerHeight;
    if (cv.width !== Math.round(w * k) || cv.height !== Math.round(h * k)) { cv.width = Math.round(w * k); cv.height = Math.round(h * k); }
    var c = cv.getContext('2d'); c.setTransform(k, 0, 0, k, 0, 0); c.clearRect(0, 0, w, h);
    grains = grains.filter(function (g) { return g.t > 0 && g.y < h + 20; });
    grains.forEach(function (g) { g.x += g.vx; g.y += g.vy; g.vy += 0.32; g.vx *= 0.985; g.t -= 0.012; g.a += 0.2; c.globalAlpha = borne(g.t * 2, 0, 1); c.fillStyle = g.c; c.save(); c.translate(g.x, g.y); c.rotate(g.a); c.fillRect(-g.r, -g.r * 0.6, g.r * 2, g.r * 1.2); c.restore(); });
    if (grains.length && !document.hidden) requestAnimationFrame(tourner); else { enRoute = false; grains = []; c.clearRect(0, 0, w, h); }
  }
  function eclats(el) { var r = el.getBoundingClientRect(); semer(r.left + r.width / 2, r.top + r.height / 2, 16, 6); }
  function fete() { var w = window.innerWidth, h = window.innerHeight; semer(w * 0.25, h * 0.5, 50, 11); plusTard(function () { semer(w * 0.75, h * 0.5, 50, 11); }, 250); }

  /* ───────────── branchements ───────────── */
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', mem.son ? 'false' : 'true'); b.setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
  $('#ciel').innerHTML = D.couches();
  $('#heros').innerHTML = '<div class="petit p2">' + D.dragon('mousse', 1) + '</div><div class="grand">' + D.dragon('braise', 5, 'content') + '</div><div class="petit p1">' + D.dragon('azur', 2) + '</div>';
  majSon();
  if (window.speechSynthesis) { choisirVoix(); try { speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* vieux navigateur */ } }

  tous('.age').forEach(function (b) { b.addEventListener('click', function () { son.clic(); entrer(+b.dataset.age); }); });
  $('#couvee').addEventListener('click', function (e) { var b = e.target.closest('.couve'); if (b) naitre(b.dataset.r); });
  $('#versCarte1').addEventListener('click', function () { son.clic(); carte(); });
  $('#versCarte2').addEventListener('click', function () { son.clic(); carte(); });
  $('#missions').addEventListener('click', function (e) { var b = e.target.closest('.tuile'); if (b && !b.disabled) { son.clic(); lancer(+b.dataset.i); } });
  $('#versCourse').addEventListener('click', function () { son.clic(); courir(); });
  $('#marches').addEventListener('click', function (e) { var b = e.target.closest('.marche'); if (b) { son.clic(); allerMarche(+b.dataset.k); } });
  $('#versCarnet').addEventListener('click', function () { son.clic(); carnet(); });
  $('#ruses').addEventListener('click', function (e) { var b = e.target.closest('.ruse'); if (b && !b.disabled) { son.clic(); dire(missions(etat.age)[+b.dataset.i].savoir); } });
  $('#encore').addEventListener('click', function () { son.clic(); if (this.dataset.i === 'course') courir(); else lancer(+this.dataset.i); });
  $('#maison').addEventListener('click', function () { son.clic(); if (etat.ecran === 'carte' || etat.ecran === 'oeufs') accueil(); else carte(); });
  $('#son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (mem.son) son.clic(); else taire(); });
  $('#redire').addEventListener('click', function () { dire(etat.dit); });
  $('#reponse').addEventListener('click', function (e) {
    var b = e.target.closest('button'); if (!b) return;
    if (e.detail) b.blur();   // sinon la touche Entrée retaperait le dernier chiffre touché
    if (b.id !== 'suite' && Date.now() - etat.debut < 260) return;   // le second coup d'un double toucher sur « Continuer »
    if (b.classList.contains('carte')) choisir(b);
    else if (b.dataset.t) taper(b.dataset.t);
    else if (b.id === 'pret') pret();
    else if (b.id === 'suite' && etat.attend) { son.clic(); taire(); minuteries.forEach(clearTimeout); minuteries = []; suivant(); }
  });
  $('#zones').addEventListener('click', function (e) {
    var s = e.target.closest('[data-saut]'), pi = e.target.closest('.pierre'), z = e.target.closest('.zone.bouton');
    if (s && etat.pas && etat.pas.t === 'saut' && !etat.verrou) placerDragon(etat.position + +s.dataset.saut);
    else if (pi) pierre(pi); else if (z && etat.pas && etat.pas.parmi) toucherZone(z);
    else if (e.target.closest('#avecOeufs') && !etat.verrou) { son.clic(); secourir(''); }
  });
  $('#zones').addEventListener('keydown', function (e) {
    var z = e.target.closest('.zone'); if (!z || (e.key !== 'Enter' && e.key !== ' ')) return; e.preventDefault(); e.stopPropagation(); if (e.repeat) return;
    if (z.classList.contains('bouton')) toucherZone(z); else toucheMets(z.dataset.z, null);
  });
  var pl = $('#plateau'); pl.addEventListener('pointerdown', baisse); pl.addEventListener('pointermove', mouvement); pl.addEventListener('pointerup', leve); pl.addEventListener('pointercancel', leve);
  window.addEventListener('keydown', function (e) {
    if (etat.ecran !== 'jeu' || !etat.pas || e.ctrlKey || e.metaKey || e.altKey) return;
    if (etat.pas.t === 'clavier' && !etat.verrou) { if (/^\d$/.test(e.key)) taper(e.key); else if (e.key === 'Backspace') taper('e'); else if (e.key === 'Enter' && !(e.target.closest && e.target.closest('button'))) { e.preventDefault(); taper('ok'); } }   // sans quoi la même frappe presse aussi « Continuer »
    else if (etat.pas.t === 'saut' && !etat.verrou && /^Arrow(Left|Right)$/.test(e.key)) placerDragon(etat.position + (e.key === 'ArrowLeft' ? -1 : 1));
  });
  var attente = 0;
  window.addEventListener('resize', function () {
    clearTimeout(attente);
    attente = setTimeout(function () {
      ciel(etat.part || 0); disposerCarte();
      if (etat.ecran !== 'jeu') return;
      lacherTout();
      if (etat.pas && etat.pas.t === 'pierre' && !etat.verrou) poserPierres(etat.pas);
      ajusterBulle(); ajuster();
    }, 120);
  });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { taire(); lacherTout(); } });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  window.addEventListener('pagehide', taire);
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { if (etat.ecran === 'jeu') { ajusterBulle(); ajuster(); } else disposerCarte(); });

  // pour les essais automatiques : où en est-on, et quelle est la bonne réponse
  window.Dragons = { etat: function () {
    var p = etat.pas, q = etat.q; return { ecran: etat.ecran, a: q && q.a, b: q && q.b, age: etat.age, mission: etat.mission && etat.mission.id, marche: etat.marche, i: etat.i, n: etat.file.length, cle: q && q.cle, propres: etat.propres, gagnes: etat.gagnes, rate: etat.rate, verrou: etat.verrou, attend: !!etat.attend, ip: etat.ip, secours: etat.secours, nb: etat.liste && etat.liste.length,
      pas: p && { t: p.t, bon: p.bon, de: p.de, vers: p.vers, but: p.but, bouton: p.bouton, bonne: p.bonne, quoi: p.quoi }, z: comptes(), position: etat.position, saisie: etat.saisie, total: etat.course && etat.course.total };
  } };
  accueil();
})();
