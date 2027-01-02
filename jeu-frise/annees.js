/* « Pourquoi cette année-là ? » : une année seule ne se retient pas, alors on la relie. On devine quand, on lit la réponse, on cherche pourquoi cette année-là, on range l'avant et l'après, et le grand mouvement a un nom.
 * Quand une année est connue, elle se redemande d'abord (« Tu t'en souviens ? ») : c'est ainsi qu'elle reste. Les textes sont dans liste-annees.js.
 * Gardé sur l'appareil : frise-v1-annees { faits: { id: 1 } } ; le son coupé est celui de la frise (frise-v1-journal). Deviner l'année ne donne ni tort ni point. Tout est ouvert. */
(function () {
  'use strict';
  var L = window.Annees.liste, D = window.Dessins, S = window.Son, J = window.Joueurs, CLE = 'frise-v1-annees', JOURNAL = 'frise-v1-journal', NOW = new Date().getFullYear(), DEB = 1400, $ = function (s) { return document.querySelector(s); }, Z = $('#page');
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var faits = {}, lu = lire(CLE).faits; L.forEach(function (x) { if (lu && lu[x.id] === 1) faits[x.id] = 1; }); S.muet = lire(JOURNAL).muet === true;
  var N = (function () { try { var d = J && J.actif() && J.difficulte ? J.difficulte() : null; return d === null || isNaN(d) ? 7 : +d; } catch (e) { return 7; } })(), petit = N < 6.5;
  function insec(t) { return String(t).replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = insec(t); return e; }
  function bouton(c, t, f) { var b = el('button', c, t); b.type = 'button'; b.onclick = f; return b; }
  document.body.insertAdjacentHTML('afterbegin', D.defs());
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'monde');      // the common style: letters, sizes and inks follow the age

  var dernier = '', humeur = '', x = null, k = 0, faute = 0;
  function dit(t, h) { dernier = t; $('#bulle').textContent = insec(t); h = h || 'content'; if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.pelote(h); } S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };
  function resultat(ok) { try { if (J && J.actif()) J.resultat(ok); } catch (e) { /* sans joueur */ } }
  function pas(i, n) { k = i; var p = $('#points'); p.setAttribute('aria-label', n ? 'Étape ' + (i + 1) + ' sur ' + n : ''); p.innerHTML = ''; for (var a = 0; a < (n || 0); a++) p.appendChild(el('i', a < i ? 'fait' : a === i ? 'ici' : '')); }
  function page(c) { Z.textContent = ''; scrollTo(0, 0); var z = c ? el('div', c) : Z; if (c) Z.appendChild(z); return z; }
  function image(z, an) { var v = el('div', 'vue'), i = el('img'); i.src = x.img; i.alt = ''; v.appendChild(i); if (an) v.appendChild(el('b', 'an', an)); z.appendChild(v); return v; }

  /* ---------- le ruban : de 1400 à aujourd'hui ; un siècle a toujours la même longueur ---------- */
  function px(a) { return 14 + (a - DEB) / (NOW - DEB) * 672; }
  function ruban(marques) {      // [[année, couleur, texte ou '']]
    var z = el('div', 'ruban'), s = '<svg viewBox="0 0 700 92" role="img" aria-label="Le ruban du temps, de 1400 à aujourd’hui"><rect x="14" y="42" width="672" height="12" rx="6" fill="#cdb98c"/>', a;
    for (a = 1400; a <= 2000; a += 100) s += '<path d="M' + px(a) + ' 38v20" stroke="#8a744a" stroke-width="3"/><text x="' + Math.max(30, px(a)) + '" y="80" text-anchor="middle" font-size="21" fill="#5a4526">' + a + '</text>';
    marques.forEach(function (m) { var X = px(m[0]); if (m[0] < DEB) return; s += '<circle cx="' + X + '" cy="48" r="' + (m[2] ? 13 : 8) + '" fill="' + m[1] + '" stroke="#fff" stroke-width="3"/>'; if (m[2]) s += '<text x="' + Math.min(652, Math.max(48, X)) + '" y="25" text-anchor="middle" font-size="26" fill="' + m[1] + '">' + m[2] + '</text>'; });
    z.innerHTML = s + '</svg>'; return z;
  }

  /* ---------- l'accueil : les douze années ; celles qu'on connaît sont sur le ruban ---------- */
  function conseil() { var l = L.filter(function (y) { return !faits[y.id]; }).sort(function (a, b) { return a.niv - b.niv; }); return l.filter(function (y) { return y.niv >= N - 2; })[0] || l[l.length - 1] || null; }
  function accueil() {
    x = null; S.taire(); document.body.dataset.ecran = 'accueil'; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = insec('Pourquoi cette année-là ?'); if (location.hash) history.replaceState(null, '', location.pathname + location.search); pas(0, 0);
    var z = page(), ici = conseil(), g = el('div', 'annees'), nf = L.filter(function (y) { return faits[y.id]; });
    if (nf.length) z.appendChild(ruban(nf.map(function (y) { return [y.an, '#a34a24', '']; })));
    L.forEach(function (y) { var b = bouton(y === ici ? 'ici' : '', null, function () { ouvrir(y.id); }), i = el('img'); i.src = y.img; i.alt = ''; i.loading = 'lazy'; b.dataset.id = y.id; b.appendChild(i); b.appendChild(el('b', '', faits[y.id] ? y.an : '?')); b.appendChild(el('span', '', y.nom)); g.appendChild(b); }); z.appendChild(g);
    dit(!nf.length ? 'Une année toute seule, on l’oublie. Reliée aux autres, elle reste. Choisis une image !' : nf.length < L.length ? 'Tes années sont sur le ruban. Vois-tu celles qui se serrent ?' : 'Les douze années sont là ! Touche-les : t’en souviens-tu ?');
  }
  $('#maison').onclick = accueil;

  function ouvrir(id) {
    x = window.Annees.un(id); if (!x) return accueil(); faute = 0; document.body.dataset.ecran = 'question'; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.nom); history.replaceState(null, '', '#' + id); S.bruit('pose');
    if (faits[id]) rappel(); else if (petit) dabord(); else deviner();
  }

  /* ---------- 1. quand ? ---------- */
  function deviner() {
    var z = page('devine'), a = 1700, v, r, g = el('div', 'regle'), i = el('input'), R; pas(0, 4); v = image(z, a);
    function maj(b) { a = Math.max(DEB, Math.min(NOW, b)); i.value = a; v.lastChild.textContent = a; var n = ruban([[a, '#e0603f', 'ici ?']]); R.replaceWith(n); R = n; i.setAttribute('aria-valuetext', 'année ' + a); }
    R = ruban([[a, '#e0603f', 'ici ?']]); z.appendChild(R); i.type = 'range'; i.min = DEB; i.max = NOW; i.step = 1; i.value = a; i.id = 'curseur'; i.setAttribute('aria-label', 'L’année'); i.oninput = function () { maj(+i.value); };
    r = bouton('', '−', function () { maj(a - 10); }); r.setAttribute('aria-label', 'Dix ans avant'); g.appendChild(r); g.appendChild(i); r = bouton('', '+', function () { maj(a + 10); }); r.setAttribute('aria-label', 'Dix ans après'); g.appendChild(r); z.appendChild(g);
    z.appendChild(bouton('gros', 'Je dis cette année', function () { S.bruit('pose'); reponse(a); })); dit(x.q + ' Devine, même si tu ne sais pas : on n’a jamais tort de deviner.', 'cherche');
  }
  // pour les petits : pas d'année à trouver, mais un ordre
  function dabord() {
    var z = page('devine simple'), b = x.apres[1], g = el('div', 'rep'); pas(0, 4); image(z); melange([[x.nom, 1], [b[1], 0]]).forEach(function (q) { var o = bouton('', q[0], function () { if (q[1]) { S.bruit('pose'); if (!faute) resultat(true); reponse(null); } else { o.classList.add('non'); o.disabled = true; if (!faute++) resultat(false); dit('Non, ça, c’est venu après. Et l’autre ?', 'cherche'); } }); o.dataset.bon = q[1]; g.appendChild(o); }); z.appendChild(g);
    dit('Qu’est-ce qui est arrivé d’abord ? ' + g.children[0].textContent + ' ? Ou : ' + g.children[1].textContent + ' ?', 'cherche');
  }
  function rappel() {      // une année déjà vue : on la retrouve de tête
    var z = page('devine simple'), g = el('div', 'rep quatre'), l = [x.an], c = melange(L.map(function (y) { return y.an; }).concat([x.an - 100, x.an + 30])); c.forEach(function (a) { if (l.length < 4 && a < NOW && l.every(function (b) { return Math.abs(a - b) > 15; })) l.push(a); }); pas(0, 1); image(z);
    l.sort(function (a, b) { return a - b; }).forEach(function (a) { var o = bouton('', a, function () { if (a === x.an) { S.bruit('pose'); if (!faute) resultat(true); fin(true); } else { o.classList.add('non'); o.disabled = true; if (!faute++) resultat(false); var p = x.avant[1]; dit('Pas celle-là. Pense à ce qui venait avant : ' + p[1] + ', en ' + p[0] + '.', 'cherche'); } }); o.dataset.bon = a === x.an ? 1 : 0; g.appendChild(o); }); z.appendChild(g); dit('Tu t’en souviens ? ' + x.q, 'cherche');
  }

  /* ---------- 2. la réponse, et pourquoi cette année-là ---------- */
  function ecart(a) { var d = Math.abs(a - x.an); return d === 0 ? 'Exactement !' : d <= 10 ? 'Tout près !' : d <= 50 ? 'Pas loin : ' + d + ' ans d’écart.' : 'Tu avais dit ' + a + ', ' + d + ' ans ' + (a < x.an ? 'plus tôt' : 'plus tard') + '.'; }
  function reponse(a) {
    var z = page('suite'), d, g = el('div', 'rep'), n = Math.round((NOW - x.an) / 25); pas(1, 4); faute = 0; d = el('div'); d.style.cssText = 'display:grid;grid-template-rows:minmax(100px,1fr) auto;gap:10px;min-height:0'; image(d, x.an); if (!petit) d.appendChild(ruban((a ? [[a, '#b79a63', '']] : []).concat([[x.an, '#a34a24', x.an]]))); z.appendChild(d);
    melange(x.pq.map(function (t, i) { return [t, i]; })).forEach(function (q) { var o = bouton('', q[0], function () { if (q[1]) { o.classList.add('non'); o.disabled = true; if (!faute++) resultat(false); return dit('Pas pour ça. Qu’est-ce qui avait changé, juste avant ?', 'cherche'); } S.bruit('pose'); if (!faute) resultat(true); raison(); }); o.dataset.bon = q[1] ? 0 : 1; g.appendChild(o); }); z.appendChild(g);
    dit((a ? ecart(a) + ' ' : 'Oui ! ') + 'C’était en ' + x.an + (petit ? ', il y a très longtemps' : ', il y a ' + (NOW - x.an) + ' ans : environ ' + n + ' fois' + ' le temps qui va des parents aux enfants') + '. Mais pourquoi cette année-là ?', 'cherche');
  }
  function raison() { var z = page('suite'); pas(2, 4); image(z, x.an); z.appendChild(bouton('gros', 'Et avant ? Et après ?', chaine)); dit(x.dit); }

  /* ---------- 3. l'avant et l'après : on range, du plus ancien au plus récent ---------- */
  function chaine() {
    var z = page('cote'), F = el('div', 'file'), B = el('div', 'ligne'), av = petit ? x.avant.slice(1) : x.avant, ap = petit ? x.apres.slice(0, 1) : x.apres, l = av.concat([[x.an, x.nom, 1]], ap), n = 0, cases; pas(3, 4); faute = 0;
    cases = l.map(function (q) { var d = el('div', 'vide'); d.appendChild(el('b', '', '?')); d.appendChild(el('span', '', '')); F.appendChild(d); return d; });
    function poser(i) { var d = cases[i]; d.className = l[i][2] ? 'lui' : ''; d.firstChild.textContent = l[i][0]; d.lastChild.textContent = insec(l[i][1]); }
    poser(av.length);
    melange(l.filter(function (q) { return !q[2]; })).forEach(function (q) { var i = l.indexOf(q), b = bouton('', q[1], function () { if (n === av.length) n++; if (i !== n) { b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); if (!faute++) resultat(false); return dit('Il y a quelque chose d’encore plus ancien.', 'cherche'); } S.bruit('pose'); poser(n); b.remove(); n++; if (n === av.length) n++; if (n < l.length) return dit(n > av.length && i < av.length ? 'Voilà l’avant ! Et après ' + x.an + ', qu’est-ce qui vient d’abord ?' : 'Oui, en ' + q[0] + '. Et ensuite ?'); if (!faute) resultat(true); setTimeout(function () { if (x && cases[0].isConnected) fin(); }, 900); }); b.dataset.rang = i; B.appendChild(b); });
    z.appendChild(F); z.appendChild(B); dit('Range l’histoire. Touche d’abord ce qui est le plus ancien.', 'cherche');
  }

  /* ---------- 4. le grand mouvement a un nom ---------- */
  function fin(deja) {
    faits[x.id] = 1; garder(CLE, { faits: faits }); var z = page('cote'), F = el('div', 'file'), d = el('div'), m = el('div', 'mvt'), t = el('div', 'truc'), b = el('div', 'bas'), s = el('a', 'src', 'La source'), n = conseil(); pas(deja ? 1 : 4, deja ? 1 : 4); d.style.cssText = 'display:grid;gap:10px';
    (petit ? x.avant.slice(1) : x.avant).concat([[x.an, x.nom, 1]], petit ? x.apres.slice(0, 1) : x.apres).forEach(function (q) { var y = el('div', q[2] ? 'lui' : ''); y.appendChild(el('b', '', q[0])); y.appendChild(el('span', '', q[1])); F.appendChild(y); }); z.appendChild(F);
    m.innerHTML = '<b></b><span></span>'; m.firstChild.textContent = insec(x.mvt); var v = L.filter(function (y) { return y !== x && y.mvt === x.mvt; })[0]; m.lastChild.textContent = insec(v ? 'le même mouvement que « ' + v.nom + ' »' : 'le grand mouvement autour de ' + x.an); d.appendChild(m); t.innerHTML = '<b>Pour s’en souvenir. </b>'; t.appendChild(document.createTextNode(insec(x.truc))); d.appendChild(t);
    s.href = x.src; s.target = '_blank'; s.rel = 'noopener'; b.appendChild(s); b.appendChild(bouton('gros', n ? 'Une autre année' : 'Toutes les années', function () { var q = conseil(); if (q) ouvrir(q.id); else accueil(); })); d.appendChild(b); z.appendChild(d);
    dit((deja ? 'Oui, ' + x.an + ' ! ' : 'Tout se tient ! ') + x.truc);
  }
  window.addEventListener('hashchange', function () { var id = location.hash.slice(1); if (id && (!x || x.id !== id)) ouvrir(id); });
  window.PagesAnnees = { etat: function () { return { id: x && x.id, k: k, faits: faits, petit: petit, ecran: document.body.dataset.ecran }; }, ouvrir: ouvrir };
  if (window.Annees.un(location.hash.slice(1))) ouvrir(location.hash.slice(1)); else accueil();
})();
