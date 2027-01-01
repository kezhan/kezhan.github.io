/* Le labo des cristaux : les écrans et le déroulé des missions. Ce qui pousse est dans simulation.js, ce qui se dit dans donnees.js, le dessin dans vue.js.
 * Gardé sur l'appareil :
 *   cristaux-v1          { etoiles: { duel: 3 } } : ce qui est réussi (joueurs.js en fait des points)
 *   cristaux-v1-journal  le son, la dernière mission, et le carnet de savant (dessins compris) */
(function () {
  'use strict';
  var D = window.Donnees, S = window.Simulation, V = window.Vue, I = window.Images, Son = window.Son, CLE = 'cristaux-v1', JOURNAL = 'cristaux-v1-journal', L = window.Labo = window.Labo || {};
  var PRESSE = /[?&]presse/.test(location.search) ? 6 : 1, CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var $ = L.$ = function (s) { return document.querySelector(s); }, tous = L.tous = function (s, d) { return [].slice.call((d || document).querySelectorAll(s)); }, page = $('#page');
  L.insec = function (t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); };
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; } L.objet = objet;
  function lire(k) { try { return objet(JSON.parse(localStorage.getItem(k))); } catch (e) { return {}; } }
  function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var etoiles = {}, J = L.J = lire(JOURNAL); J.muet = !!J.muet; J.carnet = objet(J.carnet); L.garder = function () { ecrire(JOURNAL, J); };
  (function (e) { D.MISSIONS.forEach(function (m) { if (e[m.id] === 1 || e[m.id] === 2 || e[m.id] === 3) etoiles[m.id] = e[m.id]; }); })(objet(lire(CLE).etoiles));
  document.body.insertAdjacentHTML('afterbegin', I.defs()); $('#decor').innerHTML = I.decor() + I.decor(true); Son.muet = J.muet;

  /* ---------- Grain parle : la bulle et la voix disent la même chose ---------- */
  var dernier = '';
  var dit = L.dit = function (t, humeur, suite) { dernier = t; var b = $('#bulle'), m = $('#grain'); if (b) b.textContent = L.insec(t); if (m) m.innerHTML = I.grain(humeur || ''); Son.dire(suite ? t + ' ' + suite : t); if (suite) dernier = t + ' ' + suite; };
  $('#redire').onclick = function () { Son.dire(dernier); };
  function sonBouton() { $('#son').setAttribute('aria-pressed', J.muet); $('#son').setAttribute('aria-label', J.muet ? 'Remettre le son' : 'Couper le son'); } sonBouton();
  $('#son').onclick = function () { J.muet = Son.muet = !J.muet; if (J.muet) Son.taire(); else Son.ouvrir(); L.garder(); sonBouton(); };
  var parle = L.parle = function () { return '<div id="parle"><div id="grain" aria-hidden="true"></div><p id="bulle" aria-live="polite"></p></div>'; };
  L.choix = function (l, cl) { return '<div class="choix ' + (cl || '') + '">' + l.map(function (x, i) { return '<button type="button" class="rep" data-r="' + i + '">' + L.insec(x) + '</button>'; }).join('') + '</div>'; };

  /* ---------- l'accueil ---------- */
  var M = null;      // la mission en cours
  function nb(id) { return etoiles[id] || 0; }
  function suivante(id) { var l = D.MISSIONS, i = l.findIndex(function (m) { return m.id === id; }), k; for (k = 1; k <= l.length; k++) if (!nb(l[(i + k) % l.length].id)) return l[(i + k) % l.length]; return l[(i + 1) % l.length]; }
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'sciences');      // the common style: letters, sizes and paper follow the age
  function ecran(nom, titre) { arreter(); document.body.className = 'cahier e-' + nom; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre').textContent = titre || ''; page.scrollTop = 0; } L.ecran = ecran;
  function rang(n) { return '<span class="rang-et">' + [1, 2, 3].map(function (i) { return I.etoile(i <= n); }).join('') + '</span>'; }
  function carte(id, nom, n, cl) { return '<button type="button" class="carte ' + (cl || '') + '" data-m="' + id + '"><span class="im">' + I.mission(id) + '</span><b>' + L.insec(nom) + '</b>' + (n === null ? '' : rang(n)) + '</button>'; }
  function accueil() {
    ecran('accueil'); M = null; var p = suivante(J.ou && nb(J.ou) ? J.ou : D.MISSIONS[D.MISSIONS.length - 1].id);
    page.innerHTML = '<div class="tete"><div class="vitrine"><canvas id="toile" aria-hidden="true"></canvas></div><div class="mots"><h1>Le labo des cristaux</h1>' + parle() + '<button type="button" class="c-bouton gros un" id="partir">' + I.trait('suite') + '<span>' + L.insec(p.nom) + '</span></button></div></div>'
      + '<div class="outils">' + carte('libre', 'Mon verre à moi', null, 'outil') + carte('carnet', 'Mon carnet', null, 'outil') + carte('vrai', 'En vrai', null, 'outil') + '</div>'
      + D.CHAPITRES.map(function (c) { return '<section><h2>' + c[1] + '</h2><div class="cartes">' + D.MISSIONS.filter(function (m) { return m.ch === c[0]; }).map(function (m) { return carte(m.id, m.nom, nb(m.id), m === p ? 'ici' : ''); }).join('') + '</div></section>'; }).join('')
      + '<nav class="aussi" aria-label="D’autres jeux"><a href="../jeu-matiere/">Fais fondre et mélange : le labo des petits savants</a><a href="../jeu-flocons/">Plie et découpe : la fabrique de flocons</a></nav>'
      + '<p class="note">Un dessin, pas une photo : les vraies particules sont bien trop petites pour nos yeux. Dans un seul grain de sel, il y en a environ un milliard de milliards.</p>';
    $('#partir').onclick = function () { ouvrir(p.id); }; tous('[data-m]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.m); }; });
    var s = new S.Sim({ germe: 'un', graine: 5 }), n = 0; if (CALME) s.courir(12); anime(function (g, w, h, dt, t) { s.bouge(dt); if (!CALME && (n = Math.min(12, n + dt * 0.8)) < 12) s.avance(dt * 0.8); V.verre(g, [0, 0, w, h], s, { tour: tour(t), t: t, vapeur: true }); });
    dit('Bienvenue ! Moi, c’est Grain, un cristal de sel. On fait pousser des cristaux ?');
  }
  $('#maison').onclick = accueil;
  function ouvrir(id) {
    Son.ouvrir(); if (id === 'carnet') return L.carnet(); if (id === 'vrai') return L.vrai(); var m = D.MISSIONS.filter(function (x) { return x.id === id; })[0] || { id: 'libre', sorte: 'libre', nom: 'Mon verre à moi', libre: ['matiere', 'chaleur', 'jours', 'germe'], fixe: {}, dit: 'Ici, tu décides de tout. Quel cristal va pousser ?' };
    ecran('jeu', m.nom); M = { m: m, fautes: 0, essais: 0, fini: false, r: Object.assign({ matiere: m.matiere || 'sel', chaleur: m.matiere === 'sucre' ? 'table' : 'tiede', jours: 7, germe: 'aucun' }, m.fixe) }; if (m.sorte !== 'libre') { J.ou = m.id; L.garder(); }
    page.innerHTML = '<div id="scene"><canvas id="toile" role="img" aria-label="' + (m.sorte === 'flocon' ? 'Le flocon' : m.sorte === 'quiz' ? 'Les cristaux' : 'Le verre et ses cristaux. Glisse le doigt pour tourner autour.') + '"></canvas><div id="dessus"></div></div><aside id="panneau">' + parle() + '<div id="actions"></div></aside>';
    ({ plein: plein, range: range, pousse: pousse, libre: pousse, duel: duel, pilote: pilote, quiz: quiz, flocon: flocon, diamant: diamant, ecran: ecranLcd })[m.sorte]();
  }
  L.ouvrir = ouvrir; L.accueil = accueil;

  /* ---------- l'image : une boucle, un doigt qui tourne autour ---------- */
  var raf = 0, toile = null, angle = 0.5, doigt = null, attentes = [];
  function arreter() { cancelAnimationFrame(raf); raf = 0; attentes.splice(0).forEach(clearTimeout); Son.taire(); }
  function apres(ms, f) { attentes.push(setTimeout(f, ms / PRESSE)); }
  function tour(t) { return angle + (CALME ? 0 : t * 0.16); }
  function anime(peindre) {
    cancelAnimationFrame(raf); toile = $('#toile'); var g = toile.getContext('2d'), avant = 0, debut = 0, w, h, k;
    toile.onpointerdown = function (e) { doigt = e.clientX; try { toile.setPointerCapture(e.pointerId); } catch (x) { /* rien */ } }; toile.onpointermove = function (e) { if (doigt === null) return; angle += (e.clientX - doigt) * 0.012; doigt = e.clientX; }; toile.onpointerup = toile.onpointercancel = function () { doigt = null; };
    (function image(t) {
      raf = requestAnimationFrame(image); if (!t) return; if (!debut) debut = avant = t; var dt = Math.min(0.05, (t - avant) / 1000); avant = t;
      if (toile.clientWidth !== w || toile.clientHeight !== h) { w = toile.clientWidth; h = toile.clientHeight; k = Math.min(2, window.devicePixelRatio || 1); toile.width = Math.max(1, Math.round(w * k)); toile.height = Math.max(1, Math.round(h * k)); }
      if (!w || !h) return; g.setTransform(k, 0, 0, k, 0, 0); g.clearRect(0, 0, w, h); peindre(g, w, h, dt, (t - debut) / 1000);
    })(0);
  }
  function actions(h) { $('#actions').innerHTML = h; }
  function gros(id, texte, cl, trait) { return '<button type="button" class="c-bouton gros ' + (cl === 'un' ? '' : 'second ') + (cl || '') + '" id="' + id + '">' + (trait ? I.trait(trait) : '') + '<span>' + L.insec(texte) + '</span></button>'; }

  /* ---------- la fin d'une mission ---------- */
  function fin(n, texte, encore) {
    var id = M.m.id, s = suivante(id), mots = ['Tu es allé au bout', 'Bien joué', 'Magnifique'][n - 1] + ' : ' + ['une étoile', 'deux étoiles', 'trois étoiles'][n - 1] + '.'; M.fini = true; if (n > nb(id)) { etoiles[id] = n; ecrire(CLE, { etoiles: etoiles }); } Son.fete();
    actions('<div class="ets" role="img" aria-label="' + mots + '">' + [1, 2, 3].map(function (i) { return I.etoile(i <= n); }).join('') + '</div><div class="rangee">' + gros('b-suite', s.nom, 'un', 'suite') + gros('b-encore', 'Encore', '', 'encore') + '</div>'); $('#panneau').classList.add('fini');
    dit(texte, 'bravo', mots); $('#b-suite').onclick = function () { ouvrir(s.id); }; $('#b-encore').onclick = encore || function () { ouvrir(id); };
  }
  function question(q, bon, ordre, suite) {      // une question : on peut se tromper et réessayer
    var l = q.choix.map(function (x, i) { return [x, i]; }), a = S.hasard(ordre * 77 + q.q.length); l.sort(function () { return a() - 0.5; }); actions(L.choix(l.map(function (x) { return x[0]; }))); dit(q.q);
    tous('.rep').forEach(function (b) { b.onclick = function () { if (b.disabled) return; if (l[+b.dataset.r][1] === bon) { Son.oui(); tous('.rep').forEach(function (x) { x.disabled = true; }); b.classList.add('oui'); suite(); } else { M.fautes++; Son.non(); b.disabled = true; b.classList.add('non'); dit(q.non || 'Pas tout à fait. Regarde encore les deux verres.'); } }; });
  }
  function continuer(texte, suite) { var d = document.createElement('div'); dit(texte, 'bravo'); d.className = 'rangee'; d.innerHTML = gros('b-continuer', 'Continuer', 'un', 'suite'); $('#actions').appendChild(d); $('#b-continuer').onclick = suite; $('#b-continuer').scrollIntoView({ block: 'nearest' }); }
  function serie(l, i, quand) { if (i >= l.length) { quand(); return; } var q = l[i]; if (q.avant) q.avant(); question(q, 0, i + 1, function () { if (i === l.length - 1) quand(q.oui); else continuer(q.oui, function () { serie(l, i + 1, quand); }); }); }

  /* ---------- 1. l'eau qui se remplit ---------- */
  function plein() {
    var s = new S.Sim({ plein: 0, ferme: true, graine: 11 }), n = 0; s.base = 260; M.sim = s; M.cuilleres = 0;
    anime(function (g, w, h, dt, t) { s.bouge(dt); for (var i = 0; i < PRESSE * 2; i++) s.avance(Math.min(0.03, dt * 0.55)); V.verre(g, [0, 0, w, h], s, { tour: tour(t), t: t }); var f = 0; s.cristaux.forEach(function (c) { f += c.n; }); M.fond = f; M.calme = f === n ? (M.calme || 0) + dt : 0; n = f; });
    actions('<div class="rangee">' + gros('b-sel', 'Une cuillère de sel', 'un', 'plus') + gros('b-plein', 'L’eau est pleine !') + '</div>'); dit(M.m.dit);
    $('#b-sel').onclick = function () { if (M.fini) return; if (M.cuilleres >= 6) { dit('Il y a déjà un gros tas au fond. L’eau n’en prend plus !'); return; } M.cuilleres++; Son.touche(); for (var i = 0; i < 3; i++) s.naitre(3); if (M.cuilleres === 1) dit('Regarde : les grains se défont, et les particules partent dans l’eau. Le sel est dissous, il n’est pas parti !'); if (M.cuilleres === 4) dit('Oh ! Regarde le fond du verre. Est-ce que tout disparaît encore ?'); };
    $('#b-plein').onclick = function () {
      if (M.fini) return; var tot = s.total(); if (tot <= s.combien()) { M.fautes++; Son.non(); dit(M.cuilleres ? 'Pas encore : l’eau peut tout prendre. Remets une cuillère !' : 'Il n’y a encore rien dedans. Mets une cuillère de sel !'); return; }
      fin(D.etoiles(M.fautes), 'Oui ! L’eau est pleine de sel : elle ne peut plus en prendre, et le reste attend au fond. On dit qu’elle est saturée.');
    };
  }

  /* ---------- 2. ranger soi-même ---------- */
  function range() {
    var A = [], i, j, k, n = 2, pousse = 0; for (j = 0; j < 2; j++) for (k = 0; k < 2; k++) for (i = 0; i < 3; i++) A.push([i - 1, j - 0.5, k - 0.5, (i + j + k) % 2]); var reste = []; for (j = 0; j < 5; j++) for (k = -2; k < 3; k++) for (i = -2; i < 3; i++) if (!(j < 2 && k > -1 && k < 2 && i > -2 && i < 2)) reste.push([i, j - 0.5, k - 0.5, Math.abs(i + 1 + j + k) % 2]);
    var faute = null; M.attendu = function () { return A[n] ? A[n][3] : -1; };
    anime(function (g, w, h, dt, t) {
      var l = A.slice(0, n).map(function (p) { return [p[0], p[1], p[2], p[3] ? 'na' : 'cl', p[3] ? 0.46 : 0.55]; }), a = 0.55 + Math.sin(t * 0.5) * 0.3 + angle - 0.5; if (n < A.length) { var p = A[n]; l.push([p[0], p[1], p[2], 'fantome', 0.5 + (CALME ? 0 : Math.sin(t * 4) * 0.05)]); if (faute) { faute.t += dt * 1.6; if (faute.t >= 1) faute = null; else l.push([p[0] + 0.5 + faute.t * 3, p[1] + 0.9 + faute.t * 1.4, p[2] + faute.t, faute.s ? 'na' : 'cl', faute.s ? 0.46 : 0.55]); } }
      else { pousse = Math.min(reste.length, pousse + dt * 34 * PRESSE); reste.slice(0, pousse | 0).forEach(function (p) { l.push([p[0], p[1], p[2], p[3] ? 'na' : 'cl', p[3] ? 0.46 : 0.55]); }); if (pousse < reste.length) Son.range(pousse | 0); }
      V.assemblage(g, [0, 0, w, h], { boules: l, large: n < A.length ? 4.4 : 7.4, c: n < A.length ? [0, 0, 0] : [0, 1.4, 0], prof: 3 }, { tour: a });
    });
    actions('<div class="rangee deux"><button type="button" class="bille" data-s="1" aria-label="Une particule violette"><i class="na"></i><span>Violette</span></button><button type="button" class="bille" data-s="0" aria-label="Une particule verte"><i class="cl"></i><span>Verte</span></button></div>'); dit(M.m.dit);
    tous('.bille').forEach(function (b) { b.onclick = function () {
      if (n >= A.length) return; var s = +b.dataset.s; if (s !== A[n][3]) { faute = { t: 0, s: s }; Son.non(); M.fautes++; dit('Deux pareilles côte à côte se repoussent. Essaie l’autre !'); return; }
      n++; Son.range(n * 3); Son.touche(); if (n === 6) dit('Oui ! Violette, verte, violette, verte : toujours pareil, dans tous les sens.'); if (n < A.length) return; tous('.bille').forEach(function (x) { x.disabled = true; }); dit('Et tout continue, toujours pareil…', 'bravo'); apres(4200, function () { fin(D.etoiles(M.fautes), 'Un cristal, c’est ça : des particules bien rangées, toujours de la même façon. Le sel se range en cube, et ses grains sont de petits cubes !'); });
    }; });
  }

  /* ---------- 3. faire pousser ---------- */
  function reglage(cle, r) { var q = cle === 'chaleur' && r.matiere === 'sucre' ? 'froid' : cle, R = cle === 'matiere' ? { nom: 'Dans l’eau', v: { sel: 'Du sel', sucre: 'Du sucre' } } : D.REGLAGES[q]; return '<fieldset><legend>' + R.nom + '</legend><div class="trois">' + Object.keys(R.v).map(function (v) { return '<button type="button" class="reg" data-k="' + cle + '" data-v="' + v + '" aria-pressed="' + (String(r[cle]) === v) + '">' + I.signe(v) + '<span>' + R.v[v] + '</span></button>'; }).join('') + '</div></fieldset>'; }
  function jauge() { return '<div id="jauge" role="img" aria-label="L’eau est-elle trop pleine ?"><b>Trop plein</b><i><u></u></i></div>'; }
  function aiguille(s) { var u = $('#jauge u'); if (u) u.style.left = Math.max(2, Math.min(98, (s.trop() - 1) / 0.24 * 100)) + '%'; }
  function voir(cl) { return '<button type="button" id="b-loupe" class="flot" aria-pressed="' + !!M.loin + '">' + I.trait('loupe') + '<span>' + (M.loin ? 'Voir les particules' : 'Voir de loin') + '</span></button>'; }
  function brancherLoupe() { var b = $('#b-loupe'); if (b) b.onclick = function () { M.loin = !M.loin; b.setAttribute('aria-pressed', M.loin); b.querySelector('span').textContent = M.loin ? 'Voir les particules' : 'Voir de loin'; }; }
  function dureeDe(j) { return ({ 2: 4, 7: 8, 9: 21, 21: 12 })[j] / PRESSE; }
  // fait passer les jours dans ces verres ; chaque image avance le temps du verre, pas l'inverse
  function passer(sims, jours, quand, pendant) {
    var fait = 0, dernierN = sims.map(function (s) { return s.cristaux.length; }), v = jours / dureeDe(jours);
    return function (dt) {
      if (fait >= jours) return; var dj = Math.min(jours - fait, dt * v); fait += dj; sims.forEach(function (s, i) { var n = s.total() && s.libres.length, k = Math.ceil(dj / 0.03), q; for (q = 0; q < k; q++) s.avance(dj / k); if (s.libres.length < n) Son.range(s.libres.length); if (s.cristaux.length > dernierN[i]) { dernierN[i] = s.cristaux.length; Son.naissance(); } });
      var c = $('#jour'); if (c) c.textContent = 'Jour ' + Math.min(jours, Math.floor(fait) + 1); if (pendant) pendant(jours - fait); if (jours - fait < 1e-6) { fait = jours; quand(); }
    };
  }
  function pousse() {
    var m = M.m, r = M.r, graine = 21 + M.essais * 13, sim, avance = null; M.loin = false;
    function neuf() { sim = M.sim = new S.Sim({ matiere: r.matiere, chaleur: r.chaleur, germe: r.germe, graine: graine }); } neuf();
    anime(function (g, w, h, dt, t) { sim.bouge(dt); if (avance) avance(dt); aiguille(sim); V.verre(g, [0, 0, w, h], sim, { tour: tour(t), t: t, vapeur: r.matiere === 'sel' && (!!avance || !M.fini), loin: M.loin }); });
    function choisir() {
      $('#panneau').classList.remove('fini'); $('#dessus').innerHTML = m.vise ? '<div class="vise">' + I.etoile(true) + '<span>' + m.vise + '</span></div>' : ''; actions('<div class="reglages n' + m.libre.length + '">' + m.libre.map(function (k) { return reglage(k, r); }).join('') + '</div>' + gros('b-pousse', 'Pousse !', 'un', 'suite'));
      tous('.reg').forEach(function (b) { b.onclick = function () { var k = b.dataset.k, v = b.dataset.v; r[k] = k === 'jours' ? +v : v; if (k === 'matiere') { r.chaleur = v === 'sucre' ? 'table' : 'tiede'; } Son.touche(); neuf(); choisir(); var n = $('.reg[data-k="' + k + '"][data-v="' + v + '"]'); if (n) n.focus({ preventScroll: true }); if (k === 'matiere') dit(v === 'sucre' ? 'Du sucre, dans de l’eau très chaude : un sirop. Il va refroidir.' : 'Du sel, dans de l’eau. Elle va s’en aller dans l’air.'); else Son.dire(b.textContent); }; });
      $('#b-pousse').onclick = function () { Son.touche(); M.essais++; actions(''); $('#dessus').innerHTML = '<div id="jour">Jour 1</div>' + jauge(); dit(r.matiere === 'sucre' ? 'Le sirop refroidit : l’eau ne peut plus tenir tout le sucre…' : 'L’eau s’en va dans l’air, mais pas le sel…'); M.marche = true; avance = passer([sim], r.jours, fini); };
    }
    function fini() {
      avance = null; M.marche = false; var n = sim.compte(), c = sim.cote(), t = D.raconte(r, n, c), oui = D.reussi(m.but, n, c); $('#dessus').innerHTML = voir(); brancherLoupe(); graine += 13;
      function encore() { Son.touche(); M.fini = false; M.loin = false; neuf(); choisir(); dit(m.dit); }
      if (m.sorte === 'libre') { actions('<div class="rangee">' + gros('b-encore', 'Un autre verre', 'un', 'encore') + '</div>'); dit(t, n ? 'bravo' : ''); $('#b-encore').onclick = encore; return; }
      if (oui) { fin(m.but ? D.etoiles(M.fautes) : 3, t, function () { ouvrir(m.id); }); return; }
      M.fautes++; actions('<div class="rangee">' + gros('b-encore', 'Change quelque chose', 'un', 'encore') + '</div>'); dit(t + ' Change quelque chose, et recommence.'); $('#b-encore').onclick = encore;
    }
    choisir(); dit(m.dit);
  }

  /* ---------- 4. deux verres côte à côte ---------- */
  function duel() {
    var m = M.m, a = new S.Sim(Object.assign({ graine: 21 }, m.a)), b = new S.Sim(Object.assign({ graine: 21 }, m.b)), avance = null, idee = ''; M.sims = [a, b];
    anime(function (g, w, h, dt, t) { a.bouge(dt); b.bouge(dt); if (avance) avance(dt); V.verre(g, [0, 0, w / 2, h], a, { tour: tour(t), t: t, vapeur: !M.passe, loin: M.loin }); V.verre(g, [w / 2, 0, w / 2, h], b, { tour: tour(t), t: t, vapeur: !M.passe, loin: M.loin }); });
    actions('<div class="rangee deux">' + ['frais', 'chaud'].map(function (c) { return '<button type="button" class="reg haut" data-i="' + (c === 'frais' ? 'a' : 'b') + '">' + I.signe(c) + '<span>' + D.REGLAGES.chaleur.v[c] + '</span></button>'; }).join('') + '</div>'); dit(m.dit);
    tous('[data-i]').forEach(function (x) { x.onclick = function () {
      idee = x.dataset.i; Son.touche(); actions(''); $('#dessus').innerHTML = '<div id="jour">Jour 1</div>'; dit('C’est noté. Regardons si tu as raison…');
      avance = passer([a, b], m.jours, function () { avance = null; M.passe = true; $('#dessus').innerHTML = voir(); brancherLoupe(); question({ q: (idee === m.bon ? 'Tu avais raison ! ' : 'Surprise ! Un savant se trompe souvent, et il apprend. ') + m.q, choix: m.choix, non: 'Pas tout à fait. Regarde : un gros d’un côté, plein de petits de l’autre.' }, 0, 3, function () { fin(D.etoiles(M.fautes), m.fin); }); });
    }; });
  }

  /* ---------- 5. piloter la chaleur ---------- */
  function pilote() {
    var m = M.m, sim = M.sim = new S.Sim({ germe: 'un', graine: 31 + Math.floor(Math.random() * 50) }), avance = null, alerte = 0;
    anime(function (g, w, h, dt, t) { sim.bouge(dt); if (avance) avance(dt); aiguille(sim); var j = $('#jauge'); if (j) j.classList.toggle('rouge', sim.trop() > 1.12); if (avance && sim.trop() > 1.12 && !alerte) { alerte = 1; dit('Attention, l’eau est trop pleine ! Mets vite le verre au frais.'); } V.verre(g, [0, 0, w, h], sim, { tour: tour(t), t: t, vapeur: !M.fini, loin: M.loin }); });
    $('#dessus').innerHTML = '<div id="jour">Jour 1</div>' + jauge(); actions('<div class="reglages n1">' + reglage('chaleur', sim) + '</div>' + gros('b-pousse', 'C’est parti !', 'un', 'suite')); dit(m.dit);
    tous('.reg').forEach(function (b) { b.onclick = function () { sim.chaleur = b.dataset.v; Son.touche(); tous('.reg').forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); }; });
    $('#b-pousse').onclick = function () { this.remove(); Son.taire(); M.marche = true; avance = passer([sim], m.jours, function () { avance = null; M.marche = false; var n = sim.compte(), c = sim.cote(), e = D.noterPilote(n, c); $('#dessus').innerHTML = voir(); brancherLoupe(); fin(e, e === 3 ? 'Quel pilote ! Un seul cristal, et tout gros. Quand il grandit, il attrape plus de particules : on peut chauffer un peu plus.' : n === 1 ? 'Un seul cristal, bravo ! Mais il pouvait grossir encore : quand il est grand, chauffe un peu plus.' : n + ' cristaux : l’eau a été trop pleine, et d’autres sont nés. Commence au frais, le temps que le tien grandisse.'); }); };
  }

  /* ---------- 6. les questions du savant ---------- */
  function petitVerre(v, tag, i) { return '<' + tag + ' class="verre"' + (tag === 'button' ? ' type="button" data-v="' + i + '" aria-label="' + ['matiere', 'chaleur', 'germe'].map(function (k) { return nomDe(k, v[k]); }).join(', ') + '"' : '') + '>' + ['matiere', 'chaleur', 'germe'].map(function (k) { return '<span>' + I.signe(v[k]) + '<b>' + nomDe(k, v[k]) + '</b></span>'; }).join('') + '</' + tag + '>'; }
  function nomDe(k, v) { return k === 'matiere' ? { sel: 'Sel', sucre: 'Sucre' }[v] : k === 'germe' ? { aucun: 'Sans germe', un: 'Un germe', poignee: 'Une poignée' }[v] : D.REGLAGES.chaleur.v[v]; }
  function quiz() {
    var m = M.m, i = -1; $('#scene').innerHTML = '<div id="tableau"></div>'; $('#panneau').classList.add('quiz'); actions(gros('b-pousse', 'C’est parti !', 'un', 'suite')); $('#tableau').innerHTML = '<div class="affiche">' + I.mission(m.id) + '</div>'; dit(m.dit); $('#b-pousse').onclick = pas;
    function apresJuste(q, texte) { if (i === m.questions.length - 1) fin(D.etoiles(M.fautes), texte); else continuer(texte, pas); }
    function pas() {
      i++; var q = m.questions[i], T = $('#tableau'); M.q = i;
      if (q.barres) T.innerHTML = '<div class="barres" role="img" aria-label="' + q.barres.map(function (b) { return b[0] + ' : ' + b[3]; }).join(', ') + '">' + q.barres.map(function (b, k) { return '<div class="barre b' + k + '"><b>' + b[3] + '</b><i style="height:' + b[1] / b[2] * 100 + '%"></i><span>' + b[0] + '</span></div>'; }).join('') + '</div>';
      if (q.paire) T.innerHTML = '<div class="paire">' + q.paire.map(function (v) { return petitVerre(v, 'div'); }).join('') + '</div>';
      if (q.choix) { question(q, 0, i + 3, function () { apresJuste(q, q.oui); }); return; }
      T.innerHTML = '<div class="paire un"><em>Le premier verre</em>' + petitVerre(q.de, 'div') + '</div>'; actions('<div class="verres">' + q.v.map(function (v, k) { return petitVerre(v, 'button', k); }).join('') + '</div>'); dit(q.q);
      tous('.verres .verre').forEach(function (b) { b.onclick = function () {
        var v = q.v[+b.dataset.v], l = Object.keys(q.de).filter(function (k) { return v[k] !== q.de[k]; }); if (l.length === 1 && l[0] === q.change) { Son.oui(); b.classList.add('oui'); tous('.verres .verre').forEach(function (x) { x.disabled = true; }); apresJuste(q, 'Oui ! Une seule chose change. S’il pousse autrement, on saura pourquoi.'); return; }
        M.fautes++; Son.non(); b.disabled = true; b.classList.add('non'); dit(!l.length ? 'Ce verre est pareil que le premier : on n’apprendra rien.' : l.length > 1 ? 'Deux choses changent : on ne saura pas laquelle a compté.' : 'Une seule chose change, mais ce n’est pas celle de la question.');
      }; });
    }
  }

  /* ---------- 7. le flocon ---------- */
  function flocon() {
    var m = M.m, mis = [], etape = 0, F = null, fait = {}, cumul = 0, R = 2.1, places = [0, 1, 2, 3, 4, 5].map(function (i) { return [Math.sin(i * 1.0472) * R, Math.cos(i * 1.0472) * R]; }), e = 1;
    function placer() { tous('.place').forEach(function (b) { var p = places[+b.dataset.p]; b.style.left = 'calc(50% + ' + p[0] * e + 'px)'; b.style.top = 'calc(50% - ' + p[1] * e + 'px)'; }); }
    anime(function (g, w, h, dt, t) {
      if (!etape) { e = Math.min(w, h) / 7.4; placer(); var l = [[0, 0, 0, 'eau', 0.85]], li = []; mis.forEach(function (i) { var p = places[i]; l.push([p[0], p[1], 0, 'eau', 0.85]); li.push([[0, 0, 0], [p[0], p[1], 0], 'rgba(180,230,255,.55)']); }); V.assemblage(g, [0, 0, w, h], { boules: l, liens: li, large: 7.4, prof: 3 }, { tour: 0, haut: 0 }); return; }
      if (F) { cumul += dt * 60; var q = 0; while (cumul >= 1 && q < 6 * PRESSE) { cumul--; q++; if (F.va) F.va = F.f.avance(); } if (q) F.f.peindre(); var T = Math.min(w, h) * 0.98; g.save(); g.translate(w / 2, h / 2); if (!CALME) g.rotate(Math.sin(t * 0.3) * 0.05); g.shadowColor = 'rgba(150,220,255,.8)'; g.shadowBlur = 18; g.drawImage(F.f.toile, -T / 2, -T / 2, T, T); g.restore(); if (!F.va && !F.dit) { F.dit = 1; fini(); } }
    });
    $('#dessus').innerHTML = places.map(function (p, i) { return '<button type="button" class="place" data-p="' + i + '" aria-label="Place ' + (i + 1) + '"></button>'; }).join(''); dit(m.dit);
    tous('.place').forEach(function (b) { b.onclick = function () { mis.push(+b.dataset.p); Son.range(mis.length); Son.touche(); b.remove(); if (mis.length === 6) { dit('Six voisines : un hexagone !', 'bravo'); apres(2600, choisir); } }; });
    function choisir() { etape = 1; $('#dessus').innerHTML = ''; actions('<div class="rangee deux"><button type="button" class="reg haut" data-h="sec"><svg viewBox="0 0 40 40" aria-hidden="true"><path d="M20 12l8 13a9.300 9.300 0 1 1-16 0z" fill="#7fd4ff"/></svg><span>Air presque sec</span></button><button type="button" class="reg haut" data-h="humide"><svg viewBox="0 0 40 40" aria-hidden="true"><path d="M12 4l6 10a7 7 0 1 1-12 0zM28 14l6 10a7 7 0 1 1-12 0z" fill="#7fd4ff"/></svg><span>Air très humide</span></button></div>'); dit('Maintenant, il fait très froid dans le nuage. L’air est-il presque sec, ou très humide ?'); tous('[data-h]').forEach(function (b) { b.onclick = function () { pousser(b.dataset.h); }; }); }
    function pousser(h) { Son.touche(); actions(''); F = { f: h === 'sec' ? new V.Flocon(0.95, 0) : new V.Flocon(0.4, 0.001), va: true }; F.h = h; fait[h] = 1; M.flocon = F; dit('Les particules d’eau de l’air viennent se ranger, une par une…'); }
    function fini() {
      var autre = F.h === 'sec' ? 'humide' : 'sec'; if (!fait[autre]) { actions(gros('b-continuer', autre === 'sec' ? 'Et dans l’air presque sec ?' : 'Et dans l’air très humide ?', 'un', 'suite')); dit(F.h === 'sec' ? 'Peu d’eau dans l’air : une plaque à six côtés, toute simple.' : 'Beaucoup d’eau dans l’air : une étoile avec des branches et des dentelles !', 'bravo'); $('#b-continuer').onclick = function () { pousser(autre); }; return; }
      if (F.h === 'sec') { var f = new V.Flocon(0.4, 0.001); while (f.avance()) { /* on montre l'étoile pour la question */ } f.peindre(); F.f = f; } question({ q: m.q, choix: m.choix, non: m.non }, 0, 5, function () { fin(D.etoiles(M.fautes), m.oui); });
    }
  }

  /* ---------- 8. le diamant et la mine de crayon ---------- */
  function diamant() {
    var m = M.m, A = V.diamant(), g0 = 0, but = 0, sec = 0, vu = {};
    anime(function (g, w, h, dt, t) { g0 += (but - g0) * Math.min(1, dt * 4); sec = Math.max(0, sec - dt * 2); var x = Math.sin(sec * 30) * sec * 4, bas = h * 0.88; V.assemblage(g, [x, 0, w / 2, bas], A, { tour: 0.35 + Math.sin(t * 0.3) * (CALME ? 0 : 0.3) + angle - 0.5, haut: 0.3 }); var N = $('.noms'); if (N) N.style.top = Math.min(h - 34, bas / 2 + Math.min(w / 2, bas) * 0.5) + 'px'; V.assemblage(g, [w / 2, 0, w / 2, bas], V.graphite(g0), { tour: 0.35 + Math.sin(t * 0.3) * (CALME ? 0 : 0.2) + angle - 0.5, haut: 0.3 }); });
    $('#dessus').innerHTML = '<div class="noms"><b>Diamant</b><b>Graphite</b></div>'; actions('<div class="rangee deux">' + gros('b-dia', 'Appuyer sur le diamant', 'un') + gros('b-gra', 'Appuyer sur le graphite', 'un') + '</div>'); dit(m.dit);
    function pret() { if (vu.d && vu.g && !$('#b-continuer')) { var d = document.createElement('div'); d.className = 'rangee'; d.innerHTML = gros('b-continuer', 'Continuer', '', 'suite'); $('#actions').appendChild(d); $('#b-continuer').onclick = function () { serie(m.questions, 0, function (t) { fin(D.etoiles(M.fautes), t); }); }; } }
    $('#b-dia').onclick = function () { sec = 1; vu.d = 1; Son.touche(); dit('Le diamant ne bouge pas : chaque atome en tient quatre autres, de tous les côtés.'); pret(); }; $('#b-gra').onclick = function () { but = but ? 0 : 1; vu.g = 1; Son.touche(); dit('Le graphite glisse ! Ses atomes forment des feuilles, posées l’une sur l’autre.'); pret(); };
  }

  /* ---------- 9. l'écran ---------- */
  function ecranLcd() {
    var m = M.m, but = m.dessin.join(''), ici = Array(but.length + 1).join('0').split(''), leve = 0, vise = 0, fait = false;
    $('#scene').classList.add('moitie'); $('#dessus').innerHTML = '<div class="modele" role="img" aria-label="Le dessin à refaire">' + but.split('').map(function (x) { return '<i class="' + (x === '1' ? 'on' : '') + '"></i>'; }).join('') + '</div>';
    anime(function (g, w, h, dt) { leve += (vise - leve) * Math.min(1, dt * 5); V.batonnets(g, [0, 0, w, h], leve); });
    actions('<div class="pixels" role="group" aria-label="L’écran">' + ici.map(function (_, i) { return '<button type="button" class="pix" data-p="' + i + '" aria-pressed="false" aria-label="Ligne ' + ((i / 5 | 0) + 1) + ', point ' + (i % 5 + 1) + '"></button>'; }).join('') + '</div>'); dit(m.dit);
    tous('.pix').forEach(function (b) { b.onclick = function () {
      if (fait) return; var i = +b.dataset.p; ici[i] = ici[i] === '1' ? '0' : '1'; vise = +ici[i]; b.setAttribute('aria-pressed', ici[i] === '1'); Son.touche(); if (ici[i] === '1' && but[i] === '0') { M.fautes += 0.5; dit('Ce point-là reste allumé sur le modèle. Touche-le encore : le courant s’arrête, et la lumière repasse.'); }
      if (ici.join('') === but) { fait = true; Son.oui(); tous('.pix').forEach(function (x) { x.disabled = true; }); dit('C’est le même dessin ! Un vrai écran a des millions de points comme ceux-là.', 'bravo'); apres(3800, function () { serie(m.questions, 0, function (t) { fin(D.etoiles(M.fautes), t); }); }); }
    }; });
  }
  L.etat = function () { return M ? { id: M.m.id, sorte: M.m.sorte, fautes: M.fautes, fini: M.fini, marche: !!M.marche, r: M.r, n: M.sim ? M.sim.compte() : 0, cote: M.sim ? M.sim.cote() : 0, trop: M.sim ? M.sim.trop() : 0, attendu: M.attendu ? M.attendu() : null, etoiles: etoiles } : { id: '', etoiles: etoiles }; };
  accueil();
})();
