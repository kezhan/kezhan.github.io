/* Le tour du monde des sports : l'accueil, les missions, les questions et l'esprit du sport. Les gestes sont dans gestes.js, ce qui se dit dans donnees.js.
 * Gardé sur l'appareil :
 *   tour-sports-v1          { etoiles: { 'judo-2': 3 } } : ce qui est réussi (joueurs.js en fait des points)
 *   tour-sports-v1-journal  le son, la dernière mission, les situations déjà ouvertes (sans note ni point : personne n'y a tort) */
(function () {
  'use strict';
  var D = window.Donnees, S = window.Simulation, I = window.Images, P = window.Perso, Son = window.Son, CLE = 'tour-sports-v1', JOURNAL = 'tour-sports-v1-journal';
  var PRESSE = /[?&]presse/.test(location.search) ? 4 : 1, CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'sport');      // the common style: letters, sizes and inks follow the age
  function $(s) { return document.querySelector(s); } function tous(s) { return [].slice.call(document.querySelectorAll(s)); } var page = $('#page');
  function insec(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})\b/g, '$1\u00a0$2'); }
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }
  function lire(k) { try { return objet(JSON.parse(localStorage.getItem(k))); } catch (e) { return {}; } }
  function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var etoiles = {}, J = lire(JOURNAL); J.muet = !!J.muet; J.esprit = objet(J.esprit); function garder() { ecrire(JOURNAL, J); }
  (function (e) { D.MISSIONS.forEach(function (m) { if (e[m.id] === 1 || e[m.id] === 2 || e[m.id] === 3) etoiles[m.id] = e[m.id]; }); })(objet(lire(CLE).etoiles)); Son.muet = J.muet;

  /* ---------- Plume parle : la bulle et la voix disent la même chose ---------- */
  var dernier = '';
  function dit(t, humeur, suite) { var b = $('#bulle'), m = $('#plume'); if (b) b.textContent = insec(t); if (m) m.innerHTML = I.plume(humeur || ''); dernier = suite ? t + ' ' + suite : t; Son.dire(dernier); }
  $('#redire').onclick = function () { Son.dire(dernier); };
  function sonBouton() { $('#son').setAttribute('aria-pressed', J.muet); $('#son').setAttribute('aria-label', J.muet ? 'Remettre le son' : 'Couper le son'); } sonBouton();
  $('#son').onclick = function () { J.muet = Son.muet = !J.muet; if (J.muet) Son.taire(); else Son.ouvrir(); garder(); sonBouton(); };
  function parle() { return '<div id="parle"><div id="plume" aria-hidden="true"></div><p id="bulle" aria-live="polite"></p></div>'; }
  function gros(id, texte, cl, trait) { return '<button type="button" class="gros ' + (cl || '') + '" id="' + id + '">' + (trait ? I.trait(trait) : '') + '<span>' + insec(texte) + '</span></button>'; }
  function actions(h) { $('#actions').innerHTML = h; }

  /* ---------- les images : une boucle par toile ---------- */
  var raf = 0, attentes = [];
  function arreter() { cancelAnimationFrame(raf); raf = 0; attentes.splice(0).forEach(clearTimeout); Son.taire(); }
  function preparer(c) { var k = Math.min(2, window.devicePixelRatio || 1), w = c.clientWidth, h = c.clientHeight; if (c.width !== Math.round(w * k) || c.height !== Math.round(h * k)) { c.width = Math.max(1, Math.round(w * k)); c.height = Math.max(1, Math.round(h * k)); } var g = c.getContext('2d'); g.setTransform(k, 0, 0, k, 0, 0); g.clearRect(0, 0, w, h); return w && h ? [g, w, h] : null; }
  function anime(peindre) { cancelAnimationFrame(raf); var avant = 0, debut = 0; (function image(t) { raf = requestAnimationFrame(image); if (!t) return; if (!debut) debut = avant = t; var dt = Math.min(0.05, (t - avant) / 1000), c = $('#toile'), x = c && preparer(c); avant = t; if (x) peindre(x[0], x[1], x[2], dt, (t - debut) / 1000); })(0); }

  // chaque enfant dans son geste : pour les cartes, les questions et la vitrine
  function pose(id, g, x, sol, k, t, joie) {
    function q(nom, p, dx) { p.temps = t; if (joie) p.humeur = 'joie'; g.save(); g.translate(x + (dx || 0) * k, sol); g.scale(k, k); P.ombre(g, 0, 0, 0.3); if (nom === 'Maya') P.fauteuil(g, nom, p); else P.dessine(g, nom, p); g.restore(); }
    var s = Math.sin(t * 2);
    if (id === 'karate') q('Hina', { h: [0, 0.6 + s * 0.01], pA: [0.36, 0.05], pB: [-0.36, 0.05], mA: [0.42, 0.86], mB: [-0.05, 0.66], poing: true });
    else if (id === 'judo') { q('Yuto', { sens: -1, mA: [0.36, 0.98], mB: [0.36, 0.86], poing: true, b: 0.08 }, 0.36); q('Amina', { mA: [0.34, 0.98], mB: [0.34, 0.86], h: [0, 0.76], pA: [0.14, 0.05], pB: [-0.18, 0.05], b: 0.08, poing: true }, -0.3); }
    else if (id === 'capoeira') q('Luana', { face: 0.11, f: s * 0.03, h: [s * 0.12, 0.7], b: s * 0.1, pA: [0.26, 0.05], pB: [-0.26, 0.05], gB: 1, mA: [0.3 + s * 0.08, 1.0], mB: [-0.24 + s * 0.08, 0.86], cA: -1 });
    else if (id === 'foot') { q('Sam', { h: [0, 0.82], b: -0.12, pB: [-0.05, 0.05], pA: [0.36, 0.3 + s * 0.02], aA: -0.5, mA: [-0.2, 0.92], mB: [0.3, 1.0] }, -0.12); P.ballon(g, x + 0.44 * k, sol - (0.42 + Math.abs(s) * 0.16) * k, 0.115 * k, t, 'foot'); }
    else if (id === 'fauteuil') { q('Maya', { a: t * 0.8, main: 0.35 + s * 0.05 }); P.ballon(g, x + 0.24 * k, sol - 0.68 * k, 0.115 * k, 0, 'basket'); }
    else if (id === 'patin') q('Aino', { h: [0, 0.83], b: 0.1, pB: [0, 0.08], pA: [-0.5, 0.5 + s * 0.02], aA: 0.9, gA: -1, mA: [0.42, 1.16], mB: [-0.34, 1.12], vole: 0.4 });
    else if (id === 'nage') q('Kai', { face: 0.11, f: 0.02, mA: [0.3, 1.42 + s * 0.03], mB: [-0.2, 0.84], cA: -1, gB: 1, pA: [0.09, 0.05], pB: [-0.09, 0.05] });
    else q('Chebet', { h: [0, 0.82], b: 0.14, pA: [0.27, 0.09], aA: -0.3, pB: [-0.32, 0.34], aB: 1.1, mA: [-0.14, 0.86], mB: [0.3, 1.04], poing: true });
  }
  function tableau(c, id, joie, t) { var x = preparer(c); if (!x) return; var g = x[0], w = x[1], h = x[2], sol = id === 'nage' ? h * 0.42 : h * 0.86; window.Decors.peindre(id, g, w, h, sol); if (id === 'nage') { g.fillStyle = '#e6edf4'; g.fillRect(0, h * 0.84, w, h * 0.16); g.fillStyle = '#b9c9d8'; g.fillRect(0, h * 0.84, w, 4); } pose(id, g, w * 0.5, h * 0.88, Math.min(h * 0.86 / 1.62, w / 1.7), t || 0, joie); }

  /* ---------- l'accueil ---------- */
  var M = null;
  function nb(id) { return etoiles[id] || 0; }
  function suivante(id) { var l = D.MISSIONS, i = l.findIndex(function (m) { return m.id === id; }), k; for (k = 1; k <= l.length; k++) if (!nb(l[(i + k) % l.length].id)) return l[(i + k) % l.length]; return l[(i + 1) % l.length]; }
  function tampon(e) { return [1, 2, 3].every(function (k) { return nb(e.id + '-' + k); }); }
  function ecran(nom, titre) { arreter(); document.body.className = 'cahier e-' + nom; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre').textContent = titre || ''; page.scrollTop = 0; }
  function rang(n) { return '<span class="rang-et">' + [1, 2, 3].map(function (i) { return I.etoile(i <= n); }).join('') + '</span>'; }
  function accueil() {
    ecran('accueil'); M = null; var p = suivante(J.ou && nb(J.ou) ? J.ou : D.MISSIONS[D.MISSIONS.length - 1].id);
    page.innerHTML = '<div class="tete"><div class="monde">' + I.carte(D.ETAPES, D.ETAPES.map(tampon)) + '</div><div class="mots"><h1>Le tour du monde des sports</h1>' + parle() + '<button type="button" class="gros un" id="partir">' + I.trait('suite') + '<span>' + insec(p.nom) + '<small>' + insec(p.etape.lieu) + '</small></span></button></div></div>'
      + '<div class="etapes">' + D.ETAPES.map(function (e) { return '<article class="etape' + (tampon(e) ? ' vu' : '') + '" style="--c:' + e.couleur + '"><button type="button" class="vue" data-m="' + (([1, 2, 3].map(function (k) { return e.id + '-' + k; }).filter(function (i) { return !nb(i); })[0]) || e.id + '-1') + '" aria-label="' + e.nom + ', ' + e.lieu + '"><canvas data-e="' + e.id + '" aria-hidden="true"></canvas></button><div class="nom"><b>' + e.nom + '</b><span>' + e.lieu + '</span></div><div class="puces">' + D.MISSIONS.filter(function (m) { return m.etape === e; }).map(function (m) { return '<button type="button" class="puce' + (m === p ? ' ici' : '') + '" data-m="' + m.id + '" aria-label="' + D.SORTES[m.sorte] + ' : ' + m.nom + '"><span>' + D.SORTES[m.sorte] + '</span>' + rang(nb(m.id)) + '</button>'; }).join('') + '</div></article>'; }).join('') + '</div>'
      + '<section class="esprit"><h2>L’esprit du sport</h2><p class="note">Que ferais-tu ? Ici, pas de note et pas une seule bonne réponse.</p><div class="cas">' + D.ESPRIT.map(function (x) { return '<button type="button" class="carte" data-x="' + x.id + '" style="--c:' + D.etape(x.sport).couleur + '"><b>' + insec(x.nom) + '</b>' + (J.esprit[x.id] ? '<i>déjà ouvert</i>' : '') + '</button>'; }).join('') + '</div></section>'
      + '<nav class="aussi" aria-label="D’autres jeux"><a href="../jeu-karate/">Apprends les vrais gestes : le dojo de karaté</a><a href="../jeu-olympiades/">Cours et saute : les olympiades des animaux</a><a href="../jeu-emotions/">Perdre, gagner, se fâcher : les émotions</a></nav>'
      + '<p class="note">Culture, au-delà du programme de l’école. Les corps sont simplifiés, les lois de la physique sont les vraies. Pour apprendre un sport en vrai, rien ne remplace un club et un professeur.</p>';
    $('#partir').onclick = function () { ouvrir(p.id); }; tous('[data-m]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.m); }; }); tous('[data-x]').forEach(function (b) { b.onclick = function () { esprit(b.dataset.x); }; });
    vignettes(); dit('Bonjour ! Moi, c’est Plume. Chaque année, je vole d’un bout du monde à l’autre. Viens, on essaie les sports de partout !');
  }
  function vignettes() { tous('canvas[data-e]').forEach(function (c) { tableau(c, c.dataset.e, false, 0.6); }); }
  window.addEventListener('resize', function () { if (document.body.className === 'e-accueil') vignettes(); });
  $('#maison').onclick = accueil;
  function ouvrir(id) {
    Son.ouvrir(); var m = D.MISSIONS.filter(function (x) { return x.id === id; })[0]; if (!m) return accueil(); ecran('jeu', m.nom); M = { m: m, fautes: 0, fini: false, gagne: false, scene: null, i: 0 }; J.ou = m.id; garder();
    page.innerHTML = '<div id="scene"><canvas id="toile" role="img" aria-label="' + insec(m.etape.nom + ' : ' + m.nom) + '"></canvas><div id="dessus"></div></div><aside id="panneau">' + parle() + '<div id="actions"></div></aside>';
    if (m.sorte === 'histoire') { questionScene(m.etape.id); serie(m.m.questions, 0, function (oui) { fin(oui, m.m.essai); }); } else geste();
  }

  /* ---------- un geste, avec le doigt ou avec les curseurs ---------- */
  function geste() {
    var defi = M.m.sorte === 'defi', c = $('#toile'), G, moi = M;
    var A = { son: Son, presse: PRESSE, calme: CALME, dit: function (t, h) { if (M === moi) dit(t, h); }, faute: function () { moi.fautes++; }, gagne: function () { if (moi.gagne || M !== moi) return; moi.gagne = true; Son.fete(); moi.fautes = Math.max(0, moi.fautes - (/foot|nage/.test(moi.m.etape.id) ? 2 : 1)); if (defi) continuer(moi.m.m.gagne, function () { questionScene(moi.m.etape.id); serie(moi.m.m.questions, 0, fin); }); else fin(moi.m.m.gagne); } };
    G = M.scene = window.Gestes[M.m.etape.id](defi, A);
    actions('<div class="reglages">' + G.reglages.map(function (r) { return '<label class="reg"><span class="nom">' + insec(r.nom) + '</span><span class="ligne"><i>' + r.a + '</i><input type="range" data-k="' + r.k + '" min="' + r.min + '" max="' + r.max + '" step="' + r.pas + '" aria-label="' + insec(r.nom) + ' : ' + r.a + ' ou ' + r.b + '"><i>' + r.b + '</i></span></label>'; }).join('') + '</div>' + (G.boutons.length ? '<div class="rangee n' + G.boutons.length + '">' + G.boutons.map(function (b) { return gros('b-' + b.k, b.nom, b.un ? 'un' : ''); }).join('') + '</div>' : ''));
    var cur = tous('#actions input'); function montrer() { cur.forEach(function (x) { if (document.activeElement !== x || G.tient) x.value = G.r[x.dataset.k]; }); } montrer();
    cur.forEach(function (x) { x.value = G.r[x.dataset.k]; x.oninput = function () { G.r[x.dataset.k] = +x.value; if (G.regle) G.regle(); }; if (x.dataset.k === 'appui') x.onpointerup = x.onpointercancel = function () { G.r.appui = 0; x.value = 0; }; }); G.boutons.forEach(function (b) { $('#b-' + b.k).onclick = function () { G.agir(b.k); }; });
    c.onpointerdown = function (e) { Son.ouvrir(); G.tient = true; try { c.setPointerCapture(e.pointerId); } catch (x) { /* rien */ } doigt('pose', e); }; c.onpointermove = function (e) { if (G.tient) doigt('bouge', e); }; c.onpointerup = c.onpointercancel = function (e) { doigt('leve', e); montrer(); G.tient = false; };
    function doigt(s, e) { if (moi.gagne) return; var r = c.getBoundingClientRect(); G.doigt(s, e.clientX - r.left, e.clientY - r.top, r.width, r.height); montrer(); }
    c.className = 'glisse'; anime(function (g, w, h, dt, t) { G.peindre(g, w, h, dt, t); }); dit(M.m.m.dit);
  }
  function questionScene(id) { M.scene = null; $('#toile').className = ''; $('#toile').onpointerdown = null; anime(function (g, w, h, dt, t) { var sol = id === 'nage' ? h * 0.4 : h * 0.86, k = Math.min(h * 0.8 / 1.62, w / 3.1); window.Decors.peindre(id, g, w, h, sol); if (id === 'nage') { g.fillStyle = '#e6edf4'; g.fillRect(0, h * 0.86, w, h * 0.14); } pose(id, g, w * 0.24, h * 0.9, k, CALME ? 0.6 : t, M && M.joie); }); }

  /* ---------- les questions ---------- */
  function question(q, suite) {      // on peut se tromper et réessayer ; la voix lit aussi les réponses
    var leg = q.sorte === 'legende', l = (leg ? D.LEGENDE : q.choix).map(function (x, i) { return [x, i]; }), bon = leg ? q.bon : 0, a = S.alea(q.q.length * 77 + 5); M.joie = false; M.bon = l[bon][0]; if (!leg) for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(a() * (i + 1)), x = l[i]; l[i] = l[j]; l[j] = x; }
    $('#dessus').innerHTML = q.objet ? '<div class="objet">' + I.objet(q.objet, M.m.etape.id) + '</div>' : ''; $('#panneau').scrollTop = 0;
    actions('<div class="choix">' + l.map(function (x, i) { return '<button type="button" class="rep" data-r="' + i + '">' + insec(x[0]) + '</button>'; }).join('') + '</div>'); dit(q.q, '', l.map(function (x) { return x[0] + (/[.!?…]$/.test(x[0]) ? '' : '.'); }).join(' '));
    tous('.rep').forEach(function (b) { b.onclick = function () { if (b.disabled) return; if (l[+b.dataset.r][1] === bon) { Son.oui(); M.joie = true; tous('.rep').forEach(function (y) { y.disabled = true; if (y !== b) y.hidden = true; }); b.classList.add('oui'); suite(); } else { M.fautes++; Son.non(); b.disabled = true; b.classList.add('non'); dit(q.non, 'oh'); } }; });
  }
  function continuer(texte, suite) { dit(texte, 'bravo'); var r = $('#actions .reglages'), k = $('#actions .rangee'); if (r) r.remove(); if (k) k.remove(); var d = document.createElement('div'); d.className = 'rangee'; d.innerHTML = gros('b-continuer', 'Continuer', 'un', 'suite'); $('#actions').appendChild(d); $('#b-continuer').onclick = suite; }
  function serie(l, i, quand) { if (i >= l.length) return quand(''); question(l[i], function () { if (i === l.length - 1) quand(l[i].oui); else continuer(l[i].oui, function () { serie(l, i + 1, quand); }); }); }
  function fin(texte, essai) {
    var id = M.m.id, n = D.etoiles(M.fautes), s = suivante(id), e = M.m.etape, deja = tampon(e), mots = ['une étoile', 'deux étoiles', 'trois étoiles'][n - 1]; M.fini = true; if (n > nb(id)) { etoiles[id] = n; ecrire(CLE, { etoiles: etoiles }); } if (M.m.sorte !== 'geste') Son.fete(); var neuf = !deja && tampon(e);
    actions('<div class="ets" role="img" aria-label="' + mots + '">' + [1, 2, 3].map(function (i) { return I.etoile(i <= n); }).join('') + '</div>' + (neuf ? '<p class="essai tamp">' + insec('Un tampon de plus dans ton carnet de voyage : ' + e.nom.toLowerCase() + ' !') + '</p>' : '') + (essai ? '<p class="essai">' + insec(essai) + '</p>' : '') + '<div class="rangee fin">' + gros('b-suite', s.nom, 'un', 'suite') + gros('b-encore', 'Encore', '', 'encore') + '</div>');
    dit(texte, 'bravo', mots + '.' + (neuf ? ' Un tampon de plus dans ton carnet de voyage !' : '') + (essai ? ' ' + essai : '')); $('#panneau').scrollTop = 0; $('#b-suite').onclick = function () { ouvrir(s.id); }; $('#b-encore').onclick = function () { ouvrir(id); };
  }

  /* ---------- l'esprit du sport : ni note, ni point, ni faute ---------- */
  function esprit(id) {
    Son.ouvrir(); var x = D.ESPRIT.filter(function (y) { return y.id === id; })[0], i = D.ESPRIT.indexOf(x), s = D.ESPRIT[(i + 1) % D.ESPRIT.length]; ecran('jeu', x.nom); M = { m: { id: 'esprit-' + id, etape: D.etape(x.sport), sorte: 'esprit' }, fautes: 0 }; J.esprit[id] = 1; garder();
    page.innerHTML = '<div id="scene"><canvas id="toile" role="img" aria-label="' + insec(x.nom) + '"></canvas><div id="dessus"></div></div><aside id="panneau">' + parle() + '<div id="actions"></div></aside>'; duo(x);
    actions('<div class="choix">' + x.choix.map(function (c, k) { return '<button type="button" class="rep" data-r="' + k + '">' + insec(c[0]) + '</button>'; }).join('') + '</div><div id="apres"></div>'); dit(x.q, '', x.choix.map(function (c) { return c[0] + '.'; }).join(' '));
    tous('.rep').forEach(function (b) { b.onclick = function () { M.choisi = +b.dataset.r; Son.touche(); tous('.rep').forEach(function (y) { y.classList.toggle('pris', y === b); }); var vu = $('#apres').innerHTML !== ''; $('#apres').innerHTML = '<p class="essai">' + insec(x.pense) + '</p>' + (x.vrai ? '<p class="essai vrai">' + insec(x.vrai) + '</p>' : '') + '<div class="rangee">' + gros('b-autre', s.nom, 'un', 'suite') + '</div>'; $('#b-autre').onclick = function () { esprit(s.id); }; dit(x.choix[+b.dataset.r][1], '', vu ? '' : x.pense + (x.vrai ? ' ' + x.vrai : '')); $('#panneau').scrollTop = 0; }; });
  }
  function duo(x) {
    var F = { main: ['Sam', 'Priya'], ligne: ['Kiptoo', 'Chebet'], perdu: ['Amina', 'Yuto'], cour: ['Leo', 'Leila'], juges: ['Aino', 'Onni'], partage: ['Kai', 'Ruby'], nouveau: ['Davi', 'Luana'], embete: ['Kenji', 'Hina'] }[x.id];
    anime(function (g, w, h, dt, t) {
      var nage = x.sport === 'nage', sol = nage ? h * 0.4 : h * 0.86, k = Math.min(h * 0.86 / 1.75, w / 2.5), Y = nage ? h * 0.9 : sol, c = M.choisi; window.Decors.peindre(x.sport, g, w, h, sol); if (nage) { g.fillStyle = '#e6edf4'; g.fillRect(0, h * 0.86, w, h * 0.14); }
      function un(q, X, p) { p.temps = t + X; g.save(); g.translate(X, Y); g.scale(k, k); P.ombre(g, 0, 0, 0.3); if (x.id === 'cour' && q === 'Leo') P.fauteuil(g, q, { a: 0.3, main: 0.3, temps: t, humeur: c === 0 ? 'joie' : '', sens: p.sens }); else P.dessine(g, q, p); g.restore(); }
      var h0 = c === undefined ? (x.id === 'embete' ? 'effort' : /perdu|juges/.test(x.id) ? 'oh' : '') : c === 0 ? 'joie' : c === 2 ? 'oh' : ''; un(F[0], w * 0.3, { sens: 1, humeur: h0, mA: x.id === 'ligne' ? [0.1, 0.78] : [0.2, 0.86] }); un(F[1], w * 0.7, { sens: -1, humeur: c === undefined ? 'oh' : c === 0 ? 'joie' : '', b: x.id === 'perdu' && c !== undefined && c < 2 ? 0.4 : 0, mA: c === 0 ? [0.34, 1.08] : [0.14, 0.78] }); if (x.id === 'main') P.ballon(g, w * 0.3 + 0.3 * k, sol - 0.115 * k, 0.115 * k, 0, 'foot'); if (x.id === 'cour') P.ballon(g, w * 0.7 - 0.5 * k, sol - 0.115 * k, 0.115 * k, 0, 'foot'); if (x.id === 'ligne') { g.fillStyle = '#fff'; var c0 = Math.max(6, k * 0.06), i; g.fillRect(w * 0.87, sol - 0.02 * k, c0 * 3, h); g.fillStyle = '#1d2550'; for (i = 0; i < 60; i++) if (i % 2) g.fillRect(w * 0.87 + (i % 3) * c0, sol - 0.02 * k + Math.floor(i / 3) * c0, c0, c0); }
    });
  }

  window.Sports = { ouvrir: ouvrir, accueil: accueil, esprit: esprit, etat: function () { return { id: M && M.m.id, fautes: M ? M.fautes : 0, fini: !!(M && M.fini), gagne: !!(M && M.gagne), bon: M && M.bon, etoiles: etoiles, scene: M && M.scene ? M.scene.etat() : null }; } };
  accueil();
})();
