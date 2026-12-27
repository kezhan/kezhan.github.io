/* La carte des idées : la carte (les cases et leurs liens) et l'écran d'une case (dessin à manipuler, idée, question, avant, après, texte officiel, jeux).
 * Gardé dans « notions-v1 » : { vus: { case: 1 }, muet }. Une case de l'université n'est pas un exercice : une erreur ici ne change pas le niveau de l'enfant. */
(function () {
  'use strict';
  var CLE = 'notions-v1', N = window.Notions, $ = function (s) { return document.querySelector(s); }, NIV = {}, CASES = {}, ici = null, memo = { vus: {}, muet: false };
  N.niveaux.forEach(function (n, i) { NIV[n[0]] = { nom: n[1], ton: n[2], rang: i }; }); var notion = N.notions[0]; N.notions.forEach(function (n) { n.cases.forEach(function (c) { CASES[c.id] = c; c.apres = []; c.notion = n; }); }); N.notions.forEach(function (n) { n.cases.forEach(function (c) { c.avant.forEach(function (a) { CASES[a].apres.push(c.id); }); }); });
  try { var lu = JSON.parse(localStorage.getItem(CLE)); if (lu && lu.vus && typeof lu.vus === 'object') Object.keys(lu.vus).forEach(function (k) { if (CASES[k]) memo.vus[k] = 1; }); if (lu) { memo.muet = !!lu.muet; N.notions.forEach(function (n) { if (n.id === lu.notion) { memo.notion = n.id; notion = n; } }); } } catch (e) { /* mémoire refusée ou abîmée */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }
  function el(t, x, c) { var e = document.createElement(t); if (x !== undefined) e.textContent = x; if (c) e.className = c; return e; }
  function bouton(x, c, f) { var b = el('button', x, c); b.type = 'button'; b.onclick = f; return b; }
  function propre(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/ ([+−=×]) /g, '\u00a0$1 ').replace(/(\d) (?=\d{3}|Hz|%|cm|m\b)/g, '$1\u00a0'); }
  function dire(t) { if (!memo.muet) Planche.dire(t); }

  Planche.fini = function (t) { if (ici && !NIV[ici.niv].ton) dire(t); };      // pour les petits, le résultat se dit aussi

  /* ---------- la carte ---------- */
  function presenter() { dire(notion.nom + '. ' + notion.intro + ' Touche une idée.'); }      // qui ne lit pas encore entend ce qu'il a touché
  function carte() {
    Planche.arreter(); ici = null; document.body.dataset.ton = 'carte'; $('#carte').hidden = false; $('#case').hidden = true; $('#plan').hidden = true; if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    var n = notion.cases.filter(function (c) { return memo.vus[c.id]; }).length, z = $('#etages'), suite = notion.cases.filter(function (c) { return !memo.vus[c.id]; })[0]; $('#intro').textContent = propre(notion.intro); $('#matieres').innerHTML = ''; N.notions.map(function (x) { return x.matiere; }).filter(function (m, i, l) { return l.indexOf(m) === i; }).forEach(function (m) { $('#matieres').appendChild(el('h2', m)); N.notions.forEach(function (x) { if (x.matiere !== m) return; var b = bouton(x.nom, 'matiere', function () { notion = x; memo.notion = x.id; garder(); retour = 0; carte(); presenter(); }); b.dataset.notion = x.id; b.setAttribute('aria-pressed', String(x === notion)); $('#matieres').appendChild(b); }); }); $('#combien').textContent = n ? n + ' idée' + (n > 1 ? 's' : '') + ' découverte' + (n > 1 ? 's' : '') + ' sur ' + notion.cases.length : notion.cases.length + ' idées, ' + (notion.cases[0].niv === 'mat' ? 'de la maternelle à l’université' : 'du collège au lycée'); z.querySelectorAll('.etage').forEach(function (e) { e.remove(); });
    N.niveaux.forEach(function (v) { var l = notion.cases.filter(function (c) { return c.niv === v[0]; }), e = el('section', undefined, 'etage ' + v[0]), r = el('div', undefined, 'rangee'); if (!l.length) return; e.appendChild(el('h2', v[1])); l.forEach(function (c) { var b = bouton('', 'noeud' + (memo.vus[c.id] ? ' vu' : '') + (c === suite ? ' suite' : ''), function () { ouvrir(c.id); }); b.dataset.id = c.id; b.appendChild(el('b', propre(c.nom))); b.appendChild(el('span', propre(c.court))); r.appendChild(b); }); e.appendChild(r); z.appendChild(e); }); relier(); window.scrollTo(0, retour);
  }
  var retour = 0;
  function relier() {      // les liens, dessinés d'après la place réelle des cases
    if (ici) return; var z = $('#etages'), s = $('#liens'), R = z.getBoundingClientRect(), d = ''; s.setAttribute('viewBox', '0 0 ' + R.width + ' ' + R.height); s.style.height = R.height + 'px';
    notion.cases.forEach(function (c) { var b = z.querySelector('[data-id="' + c.id + '"]').getBoundingClientRect(); c.avant.filter(function (a) { return CASES[a].notion === notion; }).forEach(function (a) { var p = z.querySelector('[data-id="' + a + '"]').getBoundingClientRect(), x = p.left + p.width / 2 - R.left, y = p.bottom - R.top, X = b.left + b.width / 2 - R.left, Y = b.top - R.top; if (Y < y) { Y = b.top + b.height / 2 - R.top; y = p.top + p.height / 2 - R.top; } d += '<path class="' + (memo.vus[a] && memo.vus[c.id] ? 'vu' : NIV[c.niv].ton === 2 ? 'nuit' : '') + '" d="M' + x.toFixed(1) + ' ' + y.toFixed(1) + 'C' + x.toFixed(1) + ' ' + ((y + Y) / 2).toFixed(1) + ' ' + X.toFixed(1) + ' ' + ((y + Y) / 2).toFixed(1) + ' ' + X.toFixed(1) + ' ' + Y.toFixed(1) + '"/>'; }); }); s.innerHTML = d;
  }
  window.addEventListener('resize', relier); if (document.fonts && document.fonts.ready) document.fonts.ready.then(relier);

  /* ---------- une case ---------- */
  function ouvrir(id) {
    var c = CASES[id]; if (!c) return; if (!ici) retour = window.scrollY; Planche.arreter(); ici = c; notion = c.notion; var v = NIV[c.niv]; document.body.dataset.ton = v.ton; $('#carte').hidden = true; $('#case').hidden = false; $('#plan').hidden = false; history.replaceState(null, '', '#' + id); $('#niveau').textContent = notion.nom + ' · ' + v.nom; $('#nom').textContent = propre(c.nom); $('#idee').textContent = propre(c.idee); $('#plus').textContent = propre(c.plus); $('#sais').textContent = propre(window.NotionsParents[id][0]); $('#parents p').textContent = propre(window.NotionsParents[id][1]); $('#parents').open = false;
    Planche.poser(c.dessin); quiz(c); liens('#avant', c.avant, 'L’idée vient de là'); liens('#apres', c.apres, 'On la revoit plus loin');
    var o = $('#officiel'); o.textContent = ''; if (c.officiel) { o.appendChild(el('b', 'Au programme : ')); o.appendChild(document.createTextNode('« ' + c.officiel[0].replace(/^- /, '').replace(/\.$/, '') + ' ». ' + c.officiel[1] + '.' + (c.officiel[2] ? ' En français : ' + c.officiel[2] + '.' : ''))); } else o.textContent = v.rang <= NIV.cm.rang ? 'Cette étape n’est pas une ligne du programme : elle prépare les suivantes.' : 'Le texte officiel de cette étape n’a pas encore été relu ligne par ligne.';
    var j = $('#jeux'); j.innerHTML = ''; if (c.jeux.length) { j.appendChild(el('h3', 'Jouer avec cette idée')); c.jeux.forEach(function (g) { var a = el('a', g[1], 'btn clair'); a.href = '../' + g[0]; j.appendChild(a); }); } window.scrollTo(0, 0); if (!v.ton) dire(c.idee);
  }
  function liens(ou, l, titre) { var z = $(ou); z.innerHTML = ''; z.hidden = !l.length; if (!l.length) return; z.appendChild(el('h3', titre)); l.forEach(function (i) { var b = bouton('', 'saut', function () { ouvrir(i); }); b.dataset.vers = i; b.appendChild(el('small', (CASES[i].notion === notion ? '' : CASES[i].notion.nom + ' · ') + NIV[CASES[i].niv].nom)); b.appendChild(el('b', propre(CASES[i].nom))); z.appendChild(b); }); }
  function quiz(c) {
    var z = $('#quiz'), q = c.quiz, o = [1, 2, 3].sort(function () { return Math.random() - 0.5; }), r = el('p', '', 'explique'); z.innerHTML = ''; z.className = ''; z.appendChild(el('h3', memo.vus[c.id] ? 'Trouvé ✓' : 'À toi')); z.appendChild(el('p', propre(q[0]))); if (!NIV[c.niv].ton) { var lire = bouton('🔊 Écouter la question', 'btn lire', function () { Planche.dire(propre(q[0] + ' ' + o.map(function (i) { return q[i]; }).join(' ? Ou : ') + ' ?')); }); z.appendChild(lire); } var g = el('div', undefined, 'choix'); r.setAttribute('aria-live', 'polite'); r.hidden = true;
    o.forEach(function (i) { var b = bouton(propre(q[i]), 'rep', function () { if (i === 1) { b.classList.add('bon'); g.querySelectorAll('button').forEach(function (x) { x.disabled = true; }); if (!memo.vus[c.id]) { memo.vus[c.id] = 1; garder(); } z.firstChild.textContent = 'Trouvé ✓'; r.textContent = propre(q[4]); } else { b.classList.add('faux'); b.disabled = true; r.textContent = 'Pas encore. Reprends le dessin, puis essaie une autre réponse.'; } r.hidden = false; if (!NIV[c.niv].ton) dire(r.textContent); }); if (i === 1) b.dataset.bon = 1; g.appendChild(b); }); z.appendChild(g); z.appendChild(r);
  }

  function muet() { $('#son').setAttribute('aria-pressed', memo.muet); $('#son').setAttribute('aria-label', memo.muet ? 'Remettre la voix' : 'Couper la voix'); }
  $('#son').onclick = function () { memo.muet = !memo.muet; if (memo.muet) Planche.taire(); garder(); muet(); }; muet(); $('#plan').onclick = carte; $('#redire').onclick = function () { if (ici) dire(ici.idee + ' ' + ici.plus); else presenter(); };
  window.addEventListener('hashchange', function () { var h = location.hash.slice(1); if (CASES[h]) ouvrir(h); });
  window.Carte = { ouvrir: ouvrir, carte: carte, etat: function () { return Planche.etat(); }, memo: memo }; if (CASES[location.hash.slice(1)]) ouvrir(location.hash.slice(1)); else carte();
})();
