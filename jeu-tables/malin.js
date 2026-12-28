/* « Calculer malin » : la carte des ruses (l'ensemble d'abord), puis pour chacune : voir pourquoi elle marche, comparer trois chemins, faire seul, prendre du recul. Les textes et les tirages sont dans ruses.js.
 * Choisir un chemin long n'est pas une erreur : il marche. Seuls un chemin faux et un mauvais résultat comptent.
 * Quand trois ruses sont sues, le milieu de la carte s'ouvre : des calculs mélangés, et l'enfant choisit sa ruse.
 * Avant 7 ans, la page s'ouvre sur les petites ruses, en images et sans nom (petits.js) ; un bouton mène de l'une à l'autre.
 * Un autre jeu peut envoyer un calcul raté : malin.html?calcul=9x8&de=jeu-calcul#neuf (Ruses.lien) ; la ruse s'explique alors sur ce calcul-là, et le retour mène à ce jeu.
 * Gardé sur l'appareil : tables-progres-malin { faits: { id: 1 }, petits: { id: 1 }, muet }. Tout est ouvert. */
(function () {
  'use strict';
  var R = window.Ruses, L = R.liste, D = window.Dessin, S = window.Son, J = window.Joueurs, CLE = 'tables-progres-malin', $ = function (s) { return document.querySelector(s); }, Z = $('#page'), NS = 'http://www.w3.org/2000/svg';
  function lire() { try { var v = JSON.parse(localStorage.getItem(CLE)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  var lu = lire(), faits = {}; L.forEach(function (x) { if (lu.faits && lu.faits[x.id] === 1) faits[x.id] = 1; }); var petits = {}; ['p-boite', 'p-papillon', 'p-panier'].forEach(function (k) { if (lu.petits && lu.petits[k] === 1) petits[k] = 1; }); S.muet = lu.muet === true;
  function garder() { try { localStorage.setItem(CLE, JSON.stringify({ faits: faits, petits: petits, muet: S.muet })); } catch (e) { /* on joue sans mémoire */ } }
  var N = (function () { try { var d = J && J.actif() && J.difficulte ? J.difficulte() : null; return d === null || isNaN(d) ? 8 : +d; } catch (e) { return 8; } })();
  function insec(t) { return String(t).replace(/ ([?!:;»%€=+−×÷])/g, '\u00a0$1').replace(/([−+×]) (\d)/g, '$1\u00a0$2').replace(/« /g, '«\u00a0'); }
  function parler(t) { return t.replace(/×/g, 'fois').replace(/−/g, 'moins').replace(/%/g, 'pour cent').replace(/÷/g, 'divisé par').replace(/(\d) (\d{3})/g, '$1$2'); }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = insec(t); return e; }
  function bouton(c, t, f) { var b = el('button', c, t); b.type = 'button'; b.onclick = f; return b; }

  // d'où l'on vient, et le calcul qu'on y a raté
  var AILLEURS = { 'jeu-calcul': 'Les dragons', 'jeu-tables': 'Potions', 'jeu-programme': 'Mon cahier' }, de = (location.search.match(/[?&]de=([a-z-]+)/) || [])[1], venu = (location.search.match(/[?&]calcul=(\d{1,3})([pmx])(\d{1,3})/) || null);
  if (AILLEURS[de]) { $('#retour').href = '../' + de + '/'; $('#retour').setAttribute('aria-label', 'Retour : ' + AILLEURS[de]); $('#retour span').textContent = AILLEURS[de]; }
  if (venu) venu = [+venu[1], { p: '+', m: '−', x: '×' }[venu[2]], +venu[3]];

  var dernier = '', x = null, z = null, etape = '', attend = 0, etat = {};
  $('#ami').innerHTML = D.mirette();
  function dit(t, ecrit) { dernier = t; $('#bulle').textContent = insec(ecrit || t); S.dire(parler(t)); }      // ecrit : ce que montre la bulle quand la suite est déjà sur la page
  $('#redire').onclick = function () { S.dire(parler(dernier)); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(); boutonSon(); };
  function resultat(ok) { try { if (J && J.actif()) J.resultat(ok); } catch (e) { /* sans joueur */ } }
  function points(i, n) { var p = $('#points'); p.setAttribute('aria-label', n ? 'Étape ' + (i + 1) + ' sur ' + n : ''); p.innerHTML = ''; for (var a = 0; a < (n || 0); a++) p.appendChild(el('i', a < i ? 'fait' : a === i ? 'ici' : '')); }
  function page(c, e) { clearTimeout(attend); Z.textContent = ''; Z.className = c; etape = e; document.body.dataset.ecran = e; scrollTo(0, 0); return Z; }

  /* ---------- la carte : le milieu, trois branches, les ruses au bout ---------- */
  function sues() { return L.filter(function (y) { return faits[y.id]; }); }
  function conseil() { var l = L.filter(function (y) { return !faits[y.id]; }).sort(function (a, b) { return a.niv - b.niv; }); return l.filter(function (y) { return y.niv >= N - 1.5; })[0] || l[l.length - 1] || null; }
  function carte() {
    x = null; S.taire(); $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'Calculer malin'; if (location.hash) history.replaceState(null, '', location.pathname + location.search); points(0, 0);
    var p = page('carte', 'carte'), tronc = el('div', 'tronc'), n = sues().length, ici = conseil(), m = bouton('milieu' + (n >= 3 ? ' ouvert' : ''), null, function () { if (n >= 3) melanger(); else dit('Change le calcul en un plus facile, sans changer la réponse. Quand tu sauras trois ruses, touche-moi encore !'); });
    m.appendChild(el('b', '', 'Change le calcul, pas la réponse')); m.appendChild(el('span', '', n >= 3 ? 'Touche : choisis ta ruse !' : 'l’idée de toutes les ruses')); tronc.appendChild(m); var pt = bouton('versPetits', null, function () { S.bruit('pose'); Petits.accueil(); }); pt.setAttribute('aria-label', 'Les ruses en images'); pt.innerHTML = Petits.vignette('p-papillon'); tronc.appendChild(pt); p.appendChild(tronc);
    R.familles.forEach(function (f) {
      var c = el('div', 'branche ' + f[0]), t = el('div', 'tete'); c.style.setProperty('--f', f[3]); t.appendChild(el('i', '', f[2])); t.appendChild(el('b', '', f[1])); c.appendChild(t);
      L.filter(function (y) { return y.fam === f[0]; }).forEach(function (y) { var b = bouton('ruse' + (faits[y.id] ? ' sue' : '') + (y === ici ? ' ici' : ''), null, function () { ouvrir(y.id); }); b.dataset.id = y.id; b.appendChild(el('b', '', y.ex)); b.appendChild(el('span', '', y.nom)); if (faits[y.id]) b.setAttribute('aria-label', y.ex + ', ' + y.nom + ', déjà sue'); c.appendChild(b); }); p.appendChild(c);
    });
    dit(!n ? 'Voici toutes les ruses, d’un seul coup d’œil. Elles ont la même idée au milieu. Laquelle veux-tu ?' : n < L.length ? n + ' ruse' + (n > 1 ? 's' : '') + ' sur ' + L.length + ' ! Regarde la carte : que reste-t-il à découvrir ?' : 'Toute la carte brille ! Touche le milieu : à toi de choisir la ruse.');
  }
  function ouvrir(id) { x = R.une(id); if (!x) return carte(); $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.nom); history.replaceState(null, '', '#' + id); S.bruit('pose'); voir(); }
  // le calcul raté ailleurs, si cette ruse lui va ; une seule fois
  function amene() { var v = venu && x && R.sert(x.id, venu[0], venu[1], venu[2]); if (v) venu = null; return v; }

  /* ---------- 1. voir pourquoi ça marche ---------- */
  function tableau() { var v = document.createElementNS(NS, 'svg'), d = document.createElementNS(NS, 'g'), g = document.createElementNS(NS, 'g'); v.setAttribute('viewBox', '0 0 360 300'); v.setAttribute('aria-hidden', 'true'); v.appendChild(d); v.appendChild(g);
    v.montrer = function (im) { d.innerHTML = im.deco; while (g.childNodes.length > im.pts.length) g.lastChild.remove(); while (g.childNodes.length < im.pts.length) { var c = document.createElementNS(NS, 'circle'); c.setAttribute('stroke', '#1a1030'); c.setAttribute('stroke-width', '2'); g.appendChild(c); } im.pts.forEach(function (q, i) { var c = g.childNodes[i]; c.setAttribute('r', im.R); c.setAttribute('fill', q[2]); c.style.transform = 'translate(' + q[0].toFixed(1) + 'px,' + q[1].toFixed(1) + 'px)'; c.style.opacity = q[3] === undefined ? 1 : q[3]; }); }; return v; }
  function voir() {
    var lie = amene(); etat.lie = lie && !lie.image ? lie.calcul : null; z = lie && lie.image ? lie.calcul : x.tirer(Math.min(N, 8)); var l = x.voir(z), p = page('scene', 'voir'), t = tableau(), c = el('div', 'cadre'), b = el('div', 'choix'), i = -1; c.appendChild(t); p.appendChild(c); p.appendChild(b); points(0, 4);
    function va(f) { return typeof f === 'function' ? f() : f; }
    function suite() {
      i++; var e = l[i], faute = 0; b.textContent = ''; b.className = 'choix'; t.montrer(va(e.im)); dit(va(e.dit));
      if (!e.q) { b.appendChild(bouton('gros', 'J’ai compris', function () { S.bruit('pose'); comparer(); })); return; }
      melange(e.q).forEach(function (q) { var o = bouton('', q[0], function () { if (q[1]) { if (typeof q[2] === 'function') q[2](); S.bruit('pose'); if (!faute) resultat(true); suite(); } else { o.disabled = true; o.classList.add('non'); if (!faute++) resultat(false); dit(q[2]); } }); o.dataset.bon = q[1]; b.appendChild(o); });
    }
    suite();
  }

  /* ---------- 2. trois chemins : le court, le long, le faux ---------- */
  function autre(v) { var y, i = 0; do { y = x.tirer(N); } while (v.indexOf(y.ecrit) >= 0 && i++ < 60); v.push(y.ecrit); return y; }
  function calcul(t) { return el('div', 'calcul' + (t.length > 9 ? ' long' : ''), t); }
  function comparer() {
    var vus = [z.ecrit], p = page('chemins', 'chemins'), g = el('div', 'liste'), faute = 0; if (etat.lie) { z = etat.lie; etat.lie = null; vus.push(z.ecrit); } else z = autre(vus); etat.vus = vus; points(1, 4); p.appendChild(calcul(z.ecrit)); p.appendChild(g);
    melange([['court', z.court], ['long', z.long], ['faux', z.faux]]).forEach(function (q) {
      var o = bouton('chemin', null, function () {
        if (q[0] === 'court') { S.bruit('pose'); if (!faute) resultat(true); g.querySelectorAll('button').forEach(function (b) { b.disabled = true; }); o.classList.add('oui'); var s = el('div', 'ditchemin', q[1][1]); o.appendChild(s); dit('Oui, le plus court ! ' + q[1][1]); p.appendChild(bouton('gros', 'À moi de calculer', function () { faire(0); })); return; }
        o.disabled = true; o.classList.add(q[0] === 'long' ? 'lent' : 'non'); o.appendChild(el('div', 'ditchemin', q[1][1])); if (q[0] === 'faux' && !faute++) resultat(false); dit(q[1][1] + (q[0] === 'long' ? ' Vois-tu plus court ?' : ''));
      }); o.appendChild(el('b', '', q[1][0])); o.dataset.chemin = q[0]; g.appendChild(o);
    });
    dit('Trois chemins pour ' + z.ecrit + '. Lequel est juste, et le plus court ?');
  }

  /* ---------- 3. faire : d'abord pas à pas, puis avec le chemin écrit, puis tout seul ---------- */
  function pave(p, juste, faux) {      // les chiffres ; juste(n) quand la réponse attendue est là
    var v = '', but = null, zone = null, k = el('div', 'pave'); function ecrire() { if (zone) zone.textContent = v || '?'; }
    function touche(t) { if (but === null) return; if (t === '⌫') v = v.slice(0, -1); else if (t === 'OK') { if (!v) return; if (+v === but) { zone.classList.add('juste'); but = null; S.bruit('pose'); return juste(); } zone.classList.remove('non'); void zone.offsetWidth; zone.classList.add('non'); var w = +v; v = ''; faux(w); setTimeout(ecrire, 500); return; } else if (v.length < 4) v += t; ecrire(); }
    ['1', '2', '3', '4', '5', '6', '7', '8', '9', '⌫', '0', 'OK'].forEach(function (t) { var b = bouton(t === 'OK' ? 'ok' : '', t, function () { touche(t); }); b.dataset.t = t; if (t === '⌫') b.setAttribute('aria-label', 'Effacer'); k.appendChild(b); }); p.appendChild(k);
    etat.touche = touche; return function (n, ou) { but = n; zone = ou; v = ''; ecrire(); etat.but = n; };
  }
  document.addEventListener('keydown', function (e) { if (!Z.querySelector('.pave') || e.ctrlKey || e.metaKey || e.altKey) return; var t = e.key === 'Enter' ? 'OK' : e.key === 'Backspace' ? '⌫' : /^\d$/.test(e.key) ? e.key : ''; if (t) { e.preventDefault(); etat.touche(t); } });
  function poser(y, aide, fini) {      // aide : 2 pas à pas, 1 le chemin est écrit, 0 rien
    var p = page('faire', 'faire'), h = el('div', 'haut'), C = el('div', 'calcul' + (y.ecrit.length > 9 ? ' long' : '')), c = el('span', '', y.ecrit + ' = '), q = el('i', '', '?'), P = el('div', 'pas'), k = 0, faute = 0, viser; C.appendChild(c); C.appendChild(q); h.appendChild(C); h.appendChild(P); p.appendChild(h);
    function bout() { if (window.Calcul) try { if (y.savoir) { var j = J.actif(), g = j && Calcul.noter(j.id, y.savoir, !faute, 0, y.ecrit); if (g && g.points) J.annoncer(j, g.points, 0); } else if (y.o) Calcul.dit(y.a, y.o, y.b, !faute); } catch (e) { /* sans joueur */ } resultat(!faute); C.classList.add('oui'); q.textContent = y.rep; q.classList.add('juste'); attend = setTimeout(fini, 900); }
    function pas() { P.textContent = ''; y.pas.forEach(function (s, i) { var d = el('div', i === k ? 'ici' : ''), v = el('i', i < k ? 'juste' : '', i < k ? s[1] : '?'); d.appendChild(el('span', '', s[0] + ' = ')); d.appendChild(v); P.appendChild(d); if (i === k) viser(s[1], v); }); }
    function juste() { if (aide === 2) { if (++k < y.pas.length) { pas(); return dit(k === y.pas.length - 1 ? 'Oui. Et pour finir : ' + y.pas[k][0] + ' ?' : 'Oui. Et ' + y.pas[k][0] + ' ?'); } k = 9; P.querySelectorAll('i').forEach(function (e) { e.classList.add('juste'); }); } dit(y.ecrit + ', ' + y.rep + ' !'); bout(); }
    function faux(w) { faute++; if (aide === 2) return dit(faute > 2 && k < y.pas.length ? y.pas[k][0] + ', cela fait ' + y.pas[k][1] + '. Écris-le.' : 'Presque. Reprends seulement ce petit calcul.'); aide = 2; k = 0; pas(); dit('Pas ' + w + '. Allons-y par petits pas : ' + y.pas[0][0] + ' ?'); }
    viser = pave(p, juste, faux);
    if (aide === 2) { pas(); dit('Pas à pas. D’abord : ' + y.pas[0][0] + ' ?'); } else { if (aide === 1) P.appendChild(el('div', 'rappel', y.court[0])); viser(y.rep, q); dit(aide ? 'Le chemin est écrit. Fais-le dans ta tête.' : 'Tout dans ta tête, maintenant !'); }
  }
  function faire(i) { if (i > 2) return fin(); points(2, 4); z = autre(etat.vus); poser(z, 2 - i, function () { faire(i + 1); }); }

  /* ---------- 4. prendre du recul ---------- */
  function fin() {
    var neuf = !faits[x.id]; faits[x.id] = 1; garder(); S.bruit('pose'); points(3, 4);
    var p = page('recul', 'recul'), g = el('div', 'choix'), c = x.recul, faute = 0, r = el('div', 'regle'); r.appendChild(el('b', '', x.nom)); r.appendChild(el('span', '', x.regle)); p.appendChild(r); p.appendChild(el('div', 'question', c.q));
    melange(c.r.map(function (t, i) { return [t, i]; })).forEach(function (q) { var o = bouton('', q[0], function () { if (q[1]) { o.disabled = true; o.classList.add('non'); faute++; return dit('Hmm, pas tout à fait. Une autre idée ?'); } S.bruit('pose'); suite(); }); o.dataset.bon = q[1] ? 0 : 1; g.appendChild(o); }); p.appendChild(g);
    dit((neuf ? 'Cette ruse est à toi ! ' : 'Toujours là ! ') + 'Une question, pour aller plus loin. ' + c.q, (neuf ? 'Cette ruse est à toi ! ' : 'Toujours là ! ') + 'Une question, pour aller plus loin.');
    function suite() {
      points(4, 4); g.remove(); p.appendChild(el('div', 'reponse', c.dit)); var k = sues().length, b = el('div', 'bas'), n = conseil(); if (N >= 8) p.appendChild(el('div', 'penser', R.penser[(k - 1) % R.penser.length]));
      if (c.src) { var a = el('a', 'src', 'La source'); a.href = c.src; a.target = '_blank'; a.rel = 'noopener'; b.appendChild(a); } b.appendChild(bouton('petitgros', 'La carte', carte)); b.appendChild(bouton('gros', n ? 'Une autre ruse' : 'Choisis ta ruse', function () { if (n) ouvrir(n.id); else melanger(); })); p.appendChild(b); dit(c.dit, 'Oui ! ' + (faute ? 'Maintenant, tu le sais.' : 'Bien vu.'));
    }
  }

  /* ---------- le milieu de la carte : tout est mélangé, et l'enfant choisit sa ruse ---------- */
  function melanger() {
    var l = melange(sues()), i = 0, vus = []; x = null; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = 'Choisis ta ruse'; while (l.length < 5) l = l.concat(melange(sues())); l = l.slice(0, 5);
    function tour() {
      if (i >= 5) return bilan(); var y = l[i], q = y.tirer(N), p = page('chemins', 'melange'), g = el('div', 'liste'), va = function (v) { return v === y || q.o && !q.trio && !!R.sert(v.id, q.a, q.o, q.b); }; vus.push(q.ecrit); etat.ruse = y.id; points(i, 5); p.appendChild(calcul(q.ecrit)); p.appendChild(g);
      // une ruse qui ne va pas ici, toujours ; et une autre, au hasard dans la même famille : si elle va aussi, l'enfant a vraiment le choix
      var freres = melange(L.filter(function (v) { return v !== y && v.fam === y.fam; })), non = freres.concat(melange(L)).filter(function (v) { return !va(v); })[0], autres = [non].concat(freres.filter(function (v) { return v !== non; }).slice(0, 1));
      melange([y].concat(autres)).forEach(function (v) { var ok = va(v), o = bouton('chemin', null, function () { if (!ok) { o.disabled = true; o.classList.add('lent'); return dit('Avec ces nombres-là, elle n’aide pas beaucoup. Regarde-les bien.'); } S.bruit('pose'); g.remove(); pourquoi(v, v === y ? q : R.sert(v.id, q.a, q.o, q.b).calcul, p); }); o.appendChild(el('b', '', v.type)); o.dataset.chemin = ok ? 'court' : 'long'; o.dataset.ruse = v.id; g.appendChild(o); });
      dit('Regarde d’abord les nombres. Quelle ruse vas-tu prendre ?');
    }
    // dire pourquoi : une seule de ces raisons est vraie pour ce calcul
    function raison(v, q) { return typeof v.car === 'function' ? v.car(q) : v.car; }
    function vraie(v, q) { return v.id === 'amis' ? !!q.trio : v.id === 'estimer' ? /^À peu/.test(q.ecrit) : v.id === 'pourcent' ? !!q.savoir : v.id === 'jumeaux' ? q.o && !q.trio && Math.abs(q.a - q.b) === 1 : v.id === 'dix' || v.id === 'donner' ? [q.a, q.b].concat(q.trio || []).some(function (n) { return n % 10 > 6; }) : v.id === 'rendre' || v.id === 'glisser' ? q.o === '−' && q.b % 10 > 6 : v.id === 'monter' ? !!q.o && Math.abs(q.a - q.b) < 12 : (q.d || [q.a, q.b]).some(function (n) { return raison(v).indexOf('un ' + n + ' ') >= 0; }) || v.id === 'neuf' && (q.a === 19 || q.b === 19) || v.id === 'couper' && [q.a, q.b].some(function (n) { return n === 6 || n === 7 || n === 12 || n === 13; }); }
    function pourquoi(v, q, p) {
      var g = el('div', 'liste'), bon = raison(v, q), vues = [bon], faux = melange(L.filter(function (w) { return w.fam === v.fam; })).concat(melange(L)).filter(function (w) { var t = raison(w); if (w === v || vraie(w, q) || vues.indexOf(t) >= 0 || vues.length > 2) return false; vues.push(t); return true; }).map(function (w) { return raison(w); });
      document.body.dataset.ecran = etape = 'pourquoi'; p.appendChild(g);
      melange([bon].concat(faux)).forEach(function (t) { var o = bouton('chemin', null, function () { if (t !== bon) { o.disabled = true; o.classList.add('lent'); return dit('Vérifie avec ' + q.ecrit + ' : est-ce vrai ici ?'); } S.bruit('pose'); i++; poser(q, 0, tour); points(i - 1, 5); }); o.appendChild(el('b', '', t)); o.dataset.raison = t === bon ? 1 : 0; g.appendChild(o); });
      dit('Bonne idée : « ' + v.nom + ' ». Pourquoi va-t-elle bien ici ?');
    }
    function bilan() { var p = page('recul', 'bilan'), b = el('div', 'bas'); points(5, 5); p.appendChild(el('div', 'regle', 'Regarder, choisir, calculer : c’est cela, calculer malin.')); p.appendChild(el('div', 'reponse', 'Ce soir, pose 9 × 8 à quelqu’un de la maison. Demande-lui comment il fait : peut-être connaît-il une ruse que tu ne connais pas !')); b.appendChild(bouton('petitgros', 'La carte', carte)); b.appendChild(bouton('gros', 'Encore cinq', melanger)); p.appendChild(b); dit('Bravo ! Tu as choisi ton chemin tout seul, cinq fois.'); }
    tour();
  }
  // les petites ruses se servent des mêmes outils
  var Petits = window.Petits({ page: page, el: el, bouton: bouton, dit: dit, points: points, melange: melange, resultat: resultat, bruit: function (n) { S.bruit(n); }, insec: insec, N: N, petits: petits, garder: garder, svg: NS,
    entete: function (chez) { x = null; S.taire(); $('#titre').textContent = 'Calculer malin'; $('#maison').hidden = chez; $('#retour').hidden = !chez; }, plusTard: function (f, ms) { attend = setTimeout(f, ms); }, carte: carte,
    calcul: function () { var v = venu && venu[1] === '+' ? venu : null; venu = v ? null : venu; return v; } });
  $('#maison').onclick = function () { if (/^p/.test(etape)) return etape === 'pourquoi' ? carte() : Petits.accueil(); carte(); };
  function aller(id) { if (/^p-/.test(id) && Petits.jouer(id)) return; if (id === 'petits') return Petits.accueil(); if (id === 'carte') return carte(); if (R.une(id)) return ouvrir(id); if (N < 7 && !sues().length) Petits.accueil(); else carte(); }      // qui sait déjà une grande ruse retrouve sa carte, même si son niveau redescend un peu
  window.addEventListener('hashchange', function () { var id = location.hash.slice(1); if (id && (!x || x.id !== id)) aller(id); });
  window.Malin = { etat: function () { return { id: x && x.id, etape: etape, but: etat.but, faits: faits, petits: petits, N: N, petit: Petits.etat() }; }, ouvrir: ouvrir };
  aller(location.hash.slice(1));
})();
