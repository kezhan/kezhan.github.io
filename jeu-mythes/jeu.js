/* Le théâtre des mythes : l'accueil (huit affiches), un récit en quatre scènes jouées, puis ce qu'il voulait dire, les mots qu'il a laissés et une question sans bonne réponse.
 * « Raconter à mon tour » : remettre les quatre images dans l'ordre, puis trois questions.
 * Gardé sur l'appareil : mythes-v1 { 4: { récit joué: 1 }, 7: { récit raconté: 1 } } (joueurs.js en fait des points) ; mythes-v1-journal { muet }.
 * Six marches (etapes.js) : la même histoire, puis ce qui convient. Gardé dans la même sauvegarde : e4, e6, e7, e8, e11 { récit: 1 } ; la marche 9 est l'ancien parcours (liste 7).
 * Tout est ouvert dès le début. La marche montrée et l'affiche qui brille suivent le niveau (Joueurs.difficulte), jamais affiché. Tout ce qui est écrit dans la bulle est dit. */
(function () {
  'use strict';
  var D = window.Pantins, T = window.Theatre, S = window.Son, R = window.Recits, V = window.Vignettes, X = window.Etapes, J = window.Joueurs, CLE = 'mythes-v1', JOURNAL = 'mythes-v1-journal';
  var $ = function (s, z) { return (z || document).querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var LISTE = { 4: 'e4', 6: 'e6', 7: 'e7', 8: 'e8', 9: '7', 11: 'e11' }, memo = { 4: {}, 7: {}, e4: {}, e6: {}, e7: {}, e8: {}, e11: {} }, lu = lire(CLE); R.liste.forEach(function (r) { Object.keys(memo).forEach(function (s) { if (lu[s] && lu[s][r.id] === 1) memo[s][r.id] = 1; }); }); S.muet = lire(JOURNAL).muet === true;
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  document.body.insertAdjacentHTML('afterbegin', D.defs());
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'monde');      // the common style: letters, sizes and paper follow the age

  function niveau() { try { var n = J && J.difficulte ? J.difficulte() : null; return n > 0 ? n : 5; } catch (e) { return 5; } }
  function faits(m) { return R.liste.filter(function (x) { return memo[LISTE[m]][x.id]; }).length; }
  var marche = X.marche0(niveau(), faits(4) === R.liste.length);
  function conseil() { var n = niveau(), l = R.liste.filter(function (r) { return !memo[LISTE[marche]][r.id]; }); return l.filter(function (r) { return r.niv <= Math.min(n, marche); })[0] || l[0] || null; }
  function rangee(f) { var d = document.createElement('div'); d.className = 'marches'; X.MARCHES.forEach(function (m) { var b = document.createElement('button'), i = X.MARCHES.indexOf(m); b.type = 'button'; b.className = 'marche' + (faits(m[0]) === R.liste.length ? ' tout' : ''); b.textContent = m[1]; b.dataset.m = m[0]; b.setAttribute('aria-label', i ? 'Marche ' + i : 'Première marche'); if (m[0] === marche) b.setAttribute('aria-current', 'true'); b.onclick = function () { marche = m[0]; S.bruit('pose'); f(); }; d.appendChild(b); }); return d; }
  function resultat(net) { if (J && J.resultat) try { J.resultat(net); } catch (e) { /* sans joueur */ } }
  function gagne(serie, id) { if (memo[serie][id]) { if (J && J.mission) try { J.mission(false, serie === 'e4' ? 4 : serie > 0 ? serie : 7); } catch (e) { /* sans joueur */ } } else { memo[serie][id] = 1; garder(CLE, memo); } }

  /* ---------- la voix ---------- */
  var dernier = '';
  function dire(t) { dernier = t; S.dire(t); }
  function dit(t) { $('#bulle').textContent = insec(t); dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };

  /* ---------- changer d'écran ---------- */
  var r = null, k = 0, ecran = '', tour = 0;
  function va(nom, classe) { tour++; ecran = nom; T.vider(); S.taire(); document.body.className = 'cahier ' + classe; document.body.dataset.ecran = nom; document.body.style.setProperty('--ton', r ? D.COULEURS[r.id].ton : '#a8412a'); if (r) document.body.style.setProperty('--frise', V.frise(r.id)); $('#cadre').hidden = classe !== 'e-scene'; $('#page').hidden = classe === 'e-scene'; $('#page').innerHTML = ''; $('#suite').hidden = true; $('#maison').hidden = !r; $('#retour').hidden = !!r; $('#titre').textContent = r ? insec(r.nom) : 'Le théâtre des mythes'; scrollTo(0, 0); }
  function plusTard(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, T.VITE ? 10 : ms); }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + (cl || ''); b.textContent = insec(t); b.onclick = f; return b; }
  function rang(z, l) { var d = document.createElement('div'); d.className = 'rang'; l.forEach(function (b) { if (b) d.appendChild(b); }); z.appendChild(d); return d; }

  /* ---------- l'accueil ---------- */
  function accueil() {
    r = null; va('accueil', 'e-accueil'); if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    var ici = conseil(), n = faits(marche);
    $('#page').innerHTML = '<div class="affiches">' + R.liste.map(function (x) { return '<button type="button" class="affiche' + (x === ici ? ' ici' : '') + '" data-va="' + x.id + '" style="--frise:' + V.frise(x.id).replace(/"/g, '&quot;') + '"><span class="image">' + V.affiche(x.id) + '</span><b>' + insec(x.nom) + '</b><small>' + insec(x.peuple) + '</small>' + (memo[LISTE[marche]][x.id] ? '<span class="etoile" role="img" aria-label="Déjà joué"></span>' : '') + '</button>'; }).join('') + '</div>';
    $('#page').prepend(rangee(accueil)); qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; });
    dit(marche === 4 ? 'Touche une image !' : !ici ? 'Tu as joué les huit récits ! Choisis celui que tu veux rejouer, ou raconter à quelqu’un.' : n ? 'Te revoilà ! L’affiche qui brille t’attend, mais tu peux choisir celle que tu veux.' : 'Bienvenue au théâtre ! Ici, c’est toi qui joues les histoires du monde. Touche l’affiche qui brille, ou celle que tu veux.');
  }
  $('#maison').onclick = accueil;
  function ouvrir(id) { var x = R.un(id); if (!x) return accueil(); r = x; k = 0; history.replaceState(null, '', location.pathname + location.search + '#' + id); scene(); }

  /* ---------- une scène ---------- */
  function points(fait) { $('#points').setAttribute('aria-label', 'Scène ' + (k + 1) + ' sur 4'); $('#points').innerHTML = [0, 1, 2, 3].map(function (i) { return '<i class="' + (i < k || fait ? i <= k ? 'fait' : '' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function scene() {
    var s = r.scenes[k], p = marche === 4 && X.de[r.id].petit[k]; va('scene', 'e-scene'); $('#aide').hidden = false; points(false);
    T.ecoute(dit, function () {
      points(true); $('#aide').hidden = true; S.bruit('juste'); var b = $('#suite'); b.textContent = 'Suite'; b.hidden = false; b.focus({ preventScroll: true }); dit(p ? p[1] : s.fin);
      b.onclick = function () { if (k < 3) { k++; scene(); } else { gagne(4, r.id); apres(); } };
    });
    window.Scenes[r.id][k](T); dit(p ? p[0] : s.dit);
  }
  $('#aide').onclick = function () { dit(r.scenes[k].aide); T.guider(); };

  /* ---------- après l'histoire : ce que demande la marche ---------- */
  function apres() { ({ 4: avant, 6: compte, 7: lis, 8: calcul, 9: sens, 11: sens })[marche](); }
  function repond(t) { $('.reponse').textContent = insec(t); dire(t); }
  function suite(z, f, t) { var x = bouton(t || 'Suite', '', f); rang(z, [x]).scrollIntoView({ block: 'nearest' }); x.focus({ preventScroll: true }); }
  function images() { var muet = S.muet, l; S.muet = true; l = [0, 1, 2, 3].map(tableau); S.muet = muet; return l; }
  function secoue(b) { b.classList.remove('secoue'); void b.offsetWidth; b.classList.add('secoue'); S.bruit('non'); }
  function fini(net) { resultat(net); gagne(LISTE[marche], r.id); }
  // ★ : deux images de l'histoire, laquelle vient en premier ?
  var PAIRES = [[0, 1], [0, 2], [1, 3]];
  function avant(j, ims, net) {
    j = j || 0; ims = ims || images(); net = net !== false; var q = 'Qu’est-ce qui vient en premier ?', c = PAIRES[j], l = melange(c), su = false;
    var z = feuillet('avant', '<h2>' + insec(q) + '</h2><div class="deux">' + l.map(function (i, n) { return '<button type="button" class="tableau" data-i="' + i + '" data-j="' + (i === c[0] ? 1 : 0) + '" aria-label="Image ' + (n + 1) + '">' + ims[i] + '</button>'; }).join('') + '</div><p class="reponse" aria-live="polite"></p>'); document.body.dataset.question = j;
    qsa('.tableau').forEach(function (b) { b.onclick = function () { if (su) return; if (b.dataset.j !== '1') { net = false; secoue(b); repond('Ça, c’est après. Touche l’autre !'); return; }
      su = true; b.classList.add('fait'); S.bruit('juste'); repond('Oui ! C’est d’abord.'); if (j === 2) fini(net); suite(z, function () { if (j < 2) avant(j + 1, ims, net); else bout(); }); }; });
    dire(q);
  }
  // 1 : compter du doigt, puis choisir le nombre ; ensuite, les quatre images dans l'ordre
  function compte() {
    var c = X.de[r.id].compte, t = c.n + (c.plus || 0), bon = t - (c.moins || 0), n = 0, net = true, su = false, h = '';
    for (var i = 0; i < t; i++) h += '<button type="button" class="objet' + (i >= bon ? ' parti' : '') + (c.plus && i >= c.n ? ' plus' : '') + '"' + (i >= bon ? ' disabled' : '') + ' aria-label="' + (i + 1) + '">' + V.image(c.img) + '</button>';
    var z = feuillet('compte', '<h2>' + insec(c.q) + '</h2><div class="objets">' + h + '</div><div class="nombres">' + c.choix.map(function (x) { return '<button type="button" class="nombre" data-j="' + (x === bon ? 1 : 0) + '">' + x + '</button>'; }).join('') + '</div><p class="reponse" aria-live="polite">Touche les images une par une pour compter.</p>');
    qsa('.objet').forEach(function (b) { b.onclick = function () { if (b.querySelector('i') || su) return; n++; b.insertAdjacentHTML('beforeend', '<i>' + n + '</i>'); S.bruit('pose'); dire(String(n)); }; });
    qsa('.nombre').forEach(function (b) { b.onclick = function () { if (su) return; if (b.dataset.j !== '1') { net = false; secoue(b); b.classList.add('faux'); repond('Pas encore. Compte avec ton doigt.'); return; }
      su = true; b.classList.add('juste'); S.bruit('juste'); resultat(net); repond('Oui ! ' + c.dit); suite(z, raconter); }; });
    dire(c.q + ' Touche les images une par une pour compter.');
  }
  // 2 : lire une phrase, qui n'est jamais dite, et trouver son image
  function lis(j, ims, ordre, net) {
    j = j || 0; ims = ims || images(); ordre = ordre || melange([0, 1, 2, 3]).slice(0, 3); net = net !== false; var i0 = ordre[j], su = false, q = 'Lis la phrase. Touche son image.';
    var z = feuillet('lis', '<h2>' + q + '</h2><p class="lire">' + insec(X.de[r.id].lis[i0]) + '</p><div class="images">' + melange([0, 1, 2, 3]).map(function (i, n) { return '<button type="button" class="tableau" data-i="' + i + '" data-j="' + (i === i0 ? 1 : 0) + '" aria-label="Image ' + (n + 1) + '">' + ims[i] + '</button>'; }).join('') + '</div><p class="reponse" aria-live="polite"></p>'); document.body.dataset.question = j;
    qsa('.tableau').forEach(function (b) { b.onclick = function () { if (su) return; if (b.dataset.j !== '1') { net = false; secoue(b); repond('Pas celle-là. Relis la phrase doucement.'); return; }
      su = true; b.classList.add('fait'); S.bruit('juste'); repond('Oui, c’est cette image !'); if (j === 2) fini(net); suite(z, function () { if (j < 2) lis(j + 1, ims, ordre, net); else bout(); }); }; });
    dire(q);
  }
  // 3 : un calcul à écrire, puis un pourquoi
  function calcul() {
    var c = X.de[r.id].calcul, v = '', rate = 0, su = false, z = feuillet('calcul', '<h2>' + insec(c.q) + '</h2><output class="ecran" aria-live="polite"></output><div class="clavier">' + [1, 2, 3, 4, 5, 6, 7, 8, 9, 'C', 0, 'OK'].map(function (x) { return '<button type="button" class="pave' + (x === 'OK' ? ' ok' : '') + '" data-t="' + x + '"' + (x === 'C' ? ' aria-label="Effacer"' : '') + '>' + x + '</button>'; }).join('') + '</div><p class="reponse" aria-live="polite">Écris le nombre, puis touche OK.</p>');
    qsa('.pave').forEach(function (b) { b.onclick = function () { if (su) return; var t = b.dataset.t; if (t === 'C') v = ''; else if (t !== 'OK') { if (v.length < 3) v += t; } else if (v) {
      if (+v === c.bon) { su = true; $('.ecran').classList.add('juste'); S.bruit('juste'); resultat(!rate); repond('Oui ! ' + c.dit); $('.clavier').hidden = true; suite(z, cause); return; }
      rate++; secoue($('.ecran')); v = ''; repond(rate < 3 ? 'Pas encore. ' + c.aide : 'Regarde : ' + c.dit + ' Écris-le !'); } $('.ecran').textContent = v; }; });
    dire(c.q + ' Écris le nombre, puis touche OK.');
  }
  function cause() {
    var c = X.de[r.id].cause, l = melange([c.bon].concat(c.faux)), net = true, su = false, z = feuillet('cause', '<h2>' + insec(c.q) + '</h2>' + l.map(function (a, i) { return '<button type="button" class="rep" data-j="' + (a === c.bon ? 1 : 0) + '"><i style="background:' + TEINTES[i][1] + '"></i><span>' + insec(a) + '</span></button>'; }).join('') + '<p class="reponse" aria-live="polite"></p>');
    qsa('.rep').forEach(function (b) { b.onclick = function () { if (su || b.classList.contains('faux')) return; if (b.dataset.j !== '1') { net = false; b.classList.add('faux'); S.bruit('non'); repond('Pas tout à fait. Essaie une autre couleur !'); return; }
      su = true; b.classList.add('juste'); S.bruit('juste'); repond('Oui ! ' + c.dit); fini(net); suite(z, bout); }; });
    dire(c.q + ' ' + l.map(function (a, i) { return TEINTES[i][0] + ' : ' + a + '.'; }).join(' '));
  }
  // 5 : ce que le récit raconte, et ce que l'on peut vérifier ; puis la question ouverte
  function tri(j, net) {
    j = j || 0; net = net !== false; var l = X.de[r.id].tri, c = l[j], su = false, q = 'Le récit le raconte, ou on peut le vérifier ?', C = ['Le récit le raconte', 'On peut le vérifier'];
    var z = feuillet('tri', '<h2>' + insec(q) + '</h2><p class="lire">' + insec(c[0]) + '</p><div class="choix">' + C.map(function (a, i) { return '<button type="button" class="avis" data-j="' + (i === c[1] ? 1 : 0) + '">' + V.image(i ? 'loupe' : 'livre') + '<span>' + a + '</span></button>'; }).join('') + '</div><p class="reponse" aria-live="polite"></p>'); document.body.dataset.question = j;
    qsa('.avis').forEach(function (b) { b.onclick = function () { if (su) return; if (b.dataset.j !== '1') { net = false; secoue(b); repond('Réfléchis : comment pourrait-on le savoir ?'); return; }
      su = true; b.setAttribute('aria-pressed', 'true'); S.bruit('juste'); repond(c[1] ? 'Oui : dans des livres, dans la langue ou chez les gens d’aujourd’hui, on en trouve des traces.' : 'Oui : cela fait partie de l’histoire. On la raconte pour ce qu’elle veut dire, pas comme une preuve.'); if (j === 3) fini(net); suite(z, function () { if (j < 3) tri(j + 1, net); else question(); }); }; });
    dire(q + ' ' + c[0]);
  }

  /* ---------- après l'histoire : le sens, les mots, la question ---------- */
  function feuillet(nom, h) { va(nom, 'e-page'); $('#page').innerHTML = '<article class="feuillet">' + h + '</article>'; return $('.feuillet'); }
  function sens() {
    var titre = 'Ce que ce récit voulait dire', z = feuillet('sens', '<div class="portrait">' + V.affiche(r.id) + '</div><h2>' + titre + '</h2><p>' + insec(r.sens) + '</p><div class="savoir"></div>'), i = 0, l = [r.loin, r.versions], T2 = ['Plus loin', 'D’autres versions'];
    var plus = bouton(T2[0], 'clair', function () { $('.savoir').insertAdjacentHTML('beforeend', '<p class="plus">' + insec(l[i]) + '</p>'); dire(l[i]); $('.savoir').lastChild.scrollIntoView({ block: 'nearest' }); i++; if (i < 2) plus.textContent = T2[1]; else plus.hidden = true; });
    var x = bouton('Suite', '', marche === 11 ? function () { tri(); } : mots); rang(z, [x, plus]); x.focus({ preventScroll: true }); dire(titre + '. ' + r.sens);
  }
  function mots() {
    var titre = 'Il nous a laissé des mots et des images', z = feuillet('mots', '<h2>' + titre + '</h2><div class="mots">' + r.reste.map(function (m, i) { return '<button type="button" class="mot" aria-pressed="false" data-i="' + i + '">' + V.image(m.img) + '<span>' + insec(m.mot) + '</span></button>'; }).join('') + '</div><p class="reponse" aria-live="polite">Touche une image pour savoir.</p>');
    qsa('.mot').forEach(function (b) { b.onclick = function () { qsa('.mot').forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); S.bruit('pose'); var m = r.reste[+b.dataset.i]; $('.reponse').textContent = insec(m.dit); dire(m.dit); }; });
    rang(z, [bouton('Suite', '', question)]); dire(titre + '. Touche une image pour savoir.');
  }
  function question() {
    var q = r.question, l = q.r.concat([['J’y réfléchis encore', 'Très bien : c’est une question qu’on peut garder longtemps. Demande donc à quelqu’un ce qu’il en pense !', 'livre']]);
    var z = feuillet('question', '<h2>' + insec(q.q) + '</h2><div class="choix">' + l.map(function (a, i) { return '<button type="button" class="avis" aria-pressed="false" data-i="' + i + '">' + V.image(a[2]) + '<span>' + insec(a[0]) + '</span></button>'; }).join('') + '</div><p class="reponse" aria-live="polite">Il n’y a pas de bonne réponse : dis ce que tu penses.</p>');
    qsa('.avis').forEach(function (b) { b.onclick = function () { qsa('.avis').forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); S.bruit('pose'); var a = l[+b.dataset.i]; $('.reponse').textContent = insec(a[1]); dire(a[0] + '. ' + a[1]); }; });
    rang(z, [bouton('Suite', '', bout)]); dire(q.q + ' Il n’y a pas de bonne réponse : dis ce que tu penses.');
  }
  function bout() {
    var su = conseil(), t = 'Bravo ! Ce récit est à toi, maintenant. Raconte-le à quelqu’un !', z = feuillet('fin', '<div class="portrait">' + V.affiche(r.id) + '</div><h2><span class="etoile" aria-hidden="true"></span> Bravo !</h2><p>' + insec(t.slice(8)) + '</p>'), id = r.id;
    var autre = su && bouton('Un autre récit', marche === 9 ? 'clair' : '', function () { ouvrir(su.id); }), conte = bouton('Raconter à mon tour', marche === 9 ? '' : 'clair', raconter), sien = marche < 9 && marche > 4 && bouton('Ce qu’il voulait dire', 'clair', sens);
    rang(z, [marche === 9 ? conte : autre, marche === 9 ? autre : marche > 4 && conte, sien, bouton('Rejouer', 'clair', function () { ouvrir(id); })]);
    z.insertAdjacentHTML('beforeend', '<p class="encore">Avec ce récit, essaie aussi :</p>'); z.appendChild(rangee(apres));
    z.insertAdjacentHTML('beforeend', '<div class="liens">' + r.liens.map(function (l) { return '<a href="' + l[0] + '">' + insec(l[1]) + '</a>'; }).join('') + '</div>'); if (marche === 4) return dire('Bravo !'); dire(t + (marche !== 9 ? '' : ' Touche Raconter à mon tour, si tu veux remettre les images dans l’ordre.'));
  }

  /* ---------- raconter à son tour ---------- */
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = l[i]; l[i] = l[j]; l[j] = x; } return l; }
  // chaque image est la vraie scène, montée puis recopiée sans ses boutons
  function tableau(i) { T.vider(); T.ecoute(function () {}, function () {}); window.Scenes[r.id][i](T); var s = $('#scene svg').cloneNode(true); T.vider(); qsa('[role],[tabindex],[aria-label]', s).forEach(function (e) { e.removeAttribute('role'); e.removeAttribute('tabindex'); e.removeAttribute('aria-label'); }); ['role', 'aria-label'].forEach(function (x) { s.removeAttribute(x); }); $('#main', s).remove(); qsa('.zone', s).forEach(function (e) { e.remove(); }); s.setAttribute('preserveAspectRatio', 'xMidYMid slice'); s.setAttribute('aria-hidden', 'true'); return s.outerHTML; }
  function raconter() {
    var ims = images(), ordre, court = marche === 6; do { ordre = melange([0, 1, 2, 3]); } while (ordre.join('') === '0123');
    var titre = 'Remets l’histoire dans l’ordre', z = feuillet('raconter', '<h2>' + titre + '</h2><div class="images">' + ordre.map(function (i, j) { return '<button type="button" class="tableau" data-i="' + i + '" aria-label="Image ' + (j + 1) + '">' + ims[i] + '</button>'; }).join('') + '</div><p class="reponse" aria-live="polite">Que se passe-t-il en premier ? Touche l’image.</p>'), n = 0, net = true;
    qsa('.tableau').forEach(function (b) { b.onclick = function () {
      var i = +b.dataset.i, t; if (i < n || n > 3) return; if (i !== n) { net = false; b.classList.remove('secoue'); void b.offsetWidth; b.classList.add('secoue'); S.bruit('non'); t = 'Pas encore : quelque chose se passe avant cette image.'; $('.reponse').textContent = insec(t); dire(t); return; }
      n++; b.classList.add('fait'); b.insertAdjacentHTML('beforeend', '<i>' + n + '</i>'); b.setAttribute('aria-label', n + ' : ' + r.scenes[i].nom); S.bruit('pose'); t = r.scenes[i].nom + ' !' + (n < 4 ? ' Et après ?' : court ? ' Voilà toute l’histoire !' : ' Voilà toute l’histoire. Trois questions, maintenant : touche Suite.'); $('.reponse').textContent = insec(t); dire(t);
      if (n === 4) { if (court) fini(net); else resultat(net); S.bruit('juste'); rang(z, [bouton('Suite', '', function () { if (court) bout(); else quiz(0); })]); $('.rang', z).scrollIntoView({ block: 'nearest' }); }
    }; });
    dire(titre + '. Que se passe-t-il en premier ? Touche l’image.');
  }
  var TEINTES = [['Rouge', '#d8453a'], ['Bleu', '#2a78c2'], ['Jaune', '#f2b92c']];
  function quiz(j) {
    var q = r.quiz[j], l = melange([q[1]].concat(q[2])), z = feuillet('quiz', '<h2>' + insec(q[0]) + '</h2>' + l.map(function (a, i) { return '<button type="button" class="rep" data-j="' + (a === q[1] ? 1 : 0) + '"><i style="background:' + TEINTES[i][1] + '"></i><span>' + insec(a) + '</span></button>'; }).join('') + '<p class="reponse" aria-live="polite"></p>'), net = true, fini = false; document.body.dataset.question = j;
    qsa('.rep').forEach(function (b) { b.onclick = function () {
      if (fini || b.classList.contains('faux')) return; var t; if (b.dataset.j !== '1') { net = false; b.classList.add('faux'); S.bruit('non'); t = 'Pas tout à fait. Essaie une autre couleur !'; $('.reponse').textContent = insec(t); dire(t); return; }
      fini = true; b.classList.add('juste'); S.bruit('juste'); resultat(net); t = 'Oui ! ' + q[3]; $('.reponse').textContent = insec(t); dire(t); if (j === 2) gagne(7, r.id);
      var x = bouton(j < 2 ? 'Suite' : 'Terminer', '', function () { if (j < 2) quiz(j + 1); else conteur(); }); rang(z, [x]).scrollIntoView({ block: 'nearest' }); x.focus({ preventScroll: true });
    }; });
    dire(q[0] + ' ' + l.map(function (a, i) { return TEINTES[i][0] + ' : ' + a + '.'; }).join(' '));
  }
  function conteur() {
    var su = conseil(), t = 'Te voilà conteur, ou conteuse ! Choisis quelqu’un, installe-toi près de lui, et raconte : « On raconte que… »', z = feuillet('conteur', '<div class="portrait">' + V.affiche(r.id) + '</div><h2><span class="etoile" aria-hidden="true"></span> À toi de raconter !</h2><p>' + insec(t) + '</p>');
    rang(z, [bouton(su ? 'Un autre récit' : 'Tous les récits', '', function () { if (su) ouvrir(su.id); else accueil(); }), bouton('Les affiches', 'clair', accueil)]); dire('À toi de raconter ! ' + t);
  }

  window.addEventListener('hashchange', function () { var x = R.un(location.hash.slice(1)); if (x) ouvrir(x.id); });
  window.Jeu = { ouvrir: ouvrir, marche: function (m) { marche = m; accueil(); }, accueil: accueil, scene: function (id, i) { r = R.un(id); k = i; scene(); }, page: function (id, n) { r = R.un(id); ({ sens: sens, mots: mots, question: question, fin: bout, raconter: raconter, avant: function () { avant(); }, compte: compte, lis: function () { lis(); }, calcul: calcul, cause: cause, tri: function () { tri(); }, conteur: conteur, quiz: function () { quiz(0); } })[n](); }, etat: function () { return { marche: marche, ecran: ecran, recit: r && r.id, k: k, dernier: dernier, theatre: ecran === 'scene' ? T.etat() : null }; }, memo: memo };
  var h = R.un(location.hash.slice(1)); if (h) ouvrir(h.id); else accueil();
})();
