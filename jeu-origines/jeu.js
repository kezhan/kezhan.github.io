/* La malle aux petites histoires : les familles et leurs étagères, l'histoire (on devine, on trouve avec ses mains), le carton qui raconte, et « Et encore derrière ? ».
 * Les histoires sont dans histoires.js, les gestes dans gestes.js, les objets dans objets.js, les vraies images dans vraies.js, la voix dans voix.js.
 * Chaque histoire a quatre portes (le mot, l'histoire, le moment, l'effet) : les textes dans portes.js, les images dans portes-images.js, les gestes dans portes-gestes.js. Le geste de l'histoire ouvre la première ; les autres se devinent, puis s'ouvrent. Toutes ouvertes, on recule d'un pas.
 * Gardé sur l'appareil : origines-v1 { faits: { histoire: 1 } } (joueurs.js en fait des points) ; origines-v1-journal { muet, creuse: { histoire: nombre de fonds ouverts }, portes: { histoire: [portes ouvertes, et 'recul'] } }.
 * En anglais : le cours de la page est english.js (l'origine des mots anglais, sans les quatre portes) ; le cours français reste offert par un bouton, tout entier en français (carnet.cours = 'fr'). Les faits des deux cours sont gardés ensemble.
 * Tout est ouvert. L'objet qui brille et la longueur des textes suivent le niveau (Joueurs.difficulte), jamais affiché. Se tromper en devinant ne compte pas. */
(function () {
  'use strict';
  var H = window.Petites, G = window.Gestes, X = window.Objets, V = window.Vraies, Q = window.Portes, I = window.PortesImages, GP = window.PortesGestes, D = window.Dessins, S = window.Son, J = window.Joueurs, CLE = 'origines-v1', JOURNAL = 'origines-v1-journal', graine = /[?&]graine=(\d+)/.exec(location.search);
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'monde');      // the common style: letters, sizes and paper follow the age
  var alea = graine ? D.alea(+graine[1]) : Math.random, $ = function (s) { return document.querySelector(s); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits, lj = lire(JOURNAL), carnet = { muet: lj.muet === true, creuse: {}, portes: {} };
  var ANGLAIS = ' fortnight breakfast window apron pyjamas clue beef companion lord daisy dandelion squirrel caterpillar walrus dinosaur spider goodbye eleven ampersand ';
  var EN = window.OriginesEnglish, PAGE_EN = !!EN, ANG = PAGE_EN && (coursDe(location.hash) || (lj.cours === 'fr' ? 'fr' : 'en')) === 'en', TOUS = H.L.concat(EN ? EN.H.L : []); if (lj.cours === 'fr') carnet.cours = 'fr';
  // an address that names a word opens the course of that word, whatever course was chosen last (and that choice is kept). A word of both courses: « #muscle.en » is the English one, « #muscle.histoire » a French door
  function coursDe(h) { var k = h.slice(1).split('.'), f = !!window.Petites.un(k[0]), e = !!EN && !!EN.H.un(k[0]); return !EN || !f && !e ? '' : k[1] ? k[1] === 'en' ? 'en' : 'fr' : f && e ? '' : e ? 'en' : 'fr'; }
  function T(fr, en) { return ANG ? en : fr; }
  TOUS.forEach(function (h) { if (lu && lu[h.id] === 1) memo.faits[h.id] = 1; var c = lj.creuse && +lj.creuse[h.id]; if (c > 0) carnet.creuse[h.id] = Math.min(h.encore.length, Math.floor(c)); });
  // an id of the English course is also kept when the page is in French: the French course must not forget it
  if (!PAGE_EN) [lu, lj.creuse].forEach(function (l, i) { if (l && typeof l === 'object') Object.keys(l).forEach(function (k) { if (/^[a-z]{3,12}$/.test(k) && !H.un(k) && ANGLAIS.indexOf(' ' + k + ' ') >= 0 && (i ? +l[k] > 0 && +l[k] < 9 : l[k] === 1)) (i ? carnet.creuse : memo.faits)[k] = Math.floor(l[k]); }); });
  S.muet = carnet.muet;
  Object.keys(Q.P).forEach(function (id) { var l = lj.portes && lj.portes[id]; if (Array.isArray(l)) l = Q.ORDRE.concat('recul').filter(function (k) { return l.indexOf(k) >= 0 && k !== Q.P[id].main; }); if (l && l.length && Array.isArray(l)) carnet.portes[id] = l; });
  if (ANG) { H = EN.H; G = EN.G; X = EN.X; Q = { P: {}, ORDRE: Q.ORDRE, NOMS: Q.NOMS, TONS: Q.TONS }; }
  if (PAGE_EN) { ['#parole', '#accueil', '#histoire', '#feuille', '#titre'].forEach(function (k) { $(k).lang = ANG ? 'en' : 'fr'; }); document.title = 'The trunk of little stories'; if (ANG) $('#feuille').setAttribute('aria-label', 'The little story'); } S.langue = ANG ? 'en' : 'fr'; S.entier = PAGE_EN && !ANG;      // the French course is said in French, even on the English page
  function ouvertes(id) { return Q.ORDRE.filter(function (k) { return k === Q.P[id].main ? memo.faits[id] : (carnet.portes[id] || []).indexOf(k) >= 0; }); }
  function insec(t) { return ANG ? String(t) : String(t).replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3}|ans\b)/g, '$1\u00a0'); }
  function el(b, cl, t) { var x = document.createElement(b); if (PAGE_EN) x.lang = ANG ? 'en' : 'fr'; if (cl) x.className = cl; if (t !== undefined) x.textContent = insec(t); return x; }
  function bouton(t, cl, f, id) { var b = el('button', 'gros ' + (cl || ''), t); b.type = 'button'; b.onclick = f; if (id) b.id = id; return b; }
  function nb() { return H.L.filter(function (h) { return memo.faits[h.id]; }).length; }
  function mini(t) { return /^(?:I|The Sun|King|God|From Mr)\b/.test(t) && ANG ? t : t.charAt(0).toLowerCase() + t.slice(1); }
  function niveau() { try { return J && J.difficulte ? J.difficulte() : null; } catch (e) { return null; } }
  function court() { var n = niveau(); return n === null || n === undefined || n <= 6; }
  function rayon(h) { return H.RAYONS.filter(function (f) { return f[2].indexOf(h.id) >= 0; })[0]; } function ton(h) { return rayon(h)[1]; }

  /* ---------- Margot parle ---------- */
  var dernier = '', humeur = '';
  function parler(t) { dernier = t; S.dire(t); }
  function dit(t, h, avant) { $('#bulle').textContent = insec(t); if ((h || 'content') !== humeur) { humeur = h || 'content'; $('#ami').innerHTML = H.pie(humeur); } parler((avant ? avant + ' ' : '') + t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', PAGE_EN ? S.muet ? 'Turn the sound on' : 'Turn the sound off' : S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = carnet.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, carnet); boutonSon(); };

  var dessins = 0; function propre(s) { var n = '_' + (++dessins); return s.replace(/ id="(\w+)"/g, ' id="$1' + n + '"').replace(/url\(#(\w+)\)/g, 'url(#$1' + n + ')'); }
  function objet(id) { return '<svg viewBox="-50 -50 100 100" aria-hidden="true">' + propre(X.un(id)) + '</svg>'; }
  function adresse(h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* sans adresse */ } }
  function ferme() { var F = $('#feuille'); F.hidden = true; F.innerHTML = ''; }
  function ecran(nom, titre, ton) { S.taire(); ferme(); document.body.className = 'cahier e-' + nom; document.body.dataset.ecran = nom; $('#accueil').hidden = nom !== 'accueil'; $('#histoire').hidden = nom !== 'histoire'; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre').textContent = insec(titre); document.body.style.setProperty('--ton', ton || '#7a4a2a'); }

  /* ---------- les étagères ---------- */
  var x = null, m = null, pari = -1, place = 0, porte = null, apres = null;      // porte : la porte où l'on est, ou 'salle', ou 'recul' ; apres : ce qui suit le geste d'une porte
  function conseil() { var n = niveau(); if (n === null || n === undefined) n = 5; var l = H.L.filter(function (h) { return !memo.faits[h.id]; }); return l.filter(function (h) { return h.niv <= n && h.niv >= n - 3; })[0] || l.filter(function (h) { return h.niv <= n; })[0] || l[0] || null; }
  function accueil(de) {
    ecran('accueil', T('La malle aux petites histoires', 'The trunk of little stories')); x = m = porte = apres = null; adresse(''); var n = nb(), ici = conseil(), A = $('#accueil'); A.innerHTML = '';
    var B = el('div', 'bas'), c = el('p'); c.id = 'compte'; c.setAttribute('role', 'img'); c.setAttribute('aria-label', n + T(' histoires trouvées sur ', ' stories found out of ') + H.L.length); c.innerHTML = '<span style="width:' + 100 * n / H.L.length + '%"></span><b>' + n + ' / ' + H.L.length + '</b>'; B.appendChild(c); A.appendChild(B);
    if (PAGE_EN) { var U = bouton('', 'cours', function () { if (ANG) carnet.cours = 'fr'; else delete carnet.cours; garder(JOURNAL, carnet); adresse(''); location.reload(); }, 'cours'); U.lang = ANG ? 'fr' : 'en'; U.textContent = ANG ? 'Les mots français' : 'English words'; B.appendChild(U); }
    // d'un coup d'œil : les familles, avec en couleur ce que l'on a déjà trouvé
    var N = el('nav', 'familles'); N.setAttribute('aria-label', T('Les familles', 'The families')); A.appendChild(N);
    var M = el('div', 'meuble'); A.appendChild(M);
    H.RAYONS.forEach(function (f) {
      var s = el('section', 'etagere' + (f[2].length === 4 ? ' quatre' : '')), g = el('div', 'rayon'), l = f[2].map(H.un), k = l.filter(function (h) { return memo.faits[h.id]; }).length, q = el('button', 'famille' + (k === l.length ? ' pleine' : '')), o = el('span', 'minis'); s.style.setProperty('--f', f[1]); q.style.setProperty('--f', f[1]); s.appendChild(el('h2', '', f[0]));
      q.type = 'button'; q.setAttribute('aria-label', f[0] + ', ' + k + T(' sur ', ' out of ') + l.length); q.appendChild(el('b', '', f[0])); o.innerHTML = l.map(function (h) { return '<i class="' + (memo.faits[h.id] ? 'vu' : '') + '">' + objet(h.id) + '</i>'; }).join(''); q.appendChild(o); q.onclick = function () { S.bruit('papier'); s.scrollIntoView({ block: 'start' }); var b = s.querySelector('.objet'); b.focus({ preventScroll: true }); parler(f[0] + '.'); }; N.appendChild(q);
      l.forEach(function (h) { var b = el('button', 'objet' + (memo.faits[h.id] ? ' fait' : '') + (h === ici ? ' ici' : '')), fond = (carnet.creuse[h.id] || 0) >= h.encore.length; b.type = 'button'; b.dataset.va = h.id; b.innerHTML = '<span>' + objet(h.id) + '</span>' + (memo.faits[h.id] ? '<i class="etoile' + (fond ? ' or' : '') + '"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2l3 6.600 7 .8-5.200 4.900L18.300 21 12 17.500 5.700 21l1.500-6.700L2 9.400l7-.8z"/></svg></i>' : '') + (Q.P[h.id] ? '<i class="fenetre' + ((carnet.portes[h.id] || []).indexOf('recul') >= 0 ? ' or' : '') + '">' + Q.ORDRE.map(function (k) { return '<i' + (ouvertes(h.id).indexOf(k) >= 0 ? ' style="background:' + Q.TONS[k] + '"' : '') + '></i>'; }).join('') + '</i>' : ''); b.appendChild(el('b', '', h.nom)); if (memo.faits[h.id]) b.setAttribute('aria-label', h.nom + T(', trouvée', ', found') + (fond ? T(' et creusée jusqu’au fond', ' and dug to the bottom') : '')); b.onclick = function () { place = window.scrollY; ouvrir(h.id); }; g.appendChild(b); }); s.appendChild(g); M.appendChild(s); });
    if (ici) { var R = bouton(T('Raconte-moi !', 'Tell me a story!'), 'un', function () { ouvrir(ici.id); }, 'raconte'), z = el('span', 'mini'); z.innerHTML = objet(ici.id); R.insertBefore(z, R.firstChild); N.appendChild(R); }
    window.scrollTo(0, de ? place : 0);
    dit(ANG ? !ici ? 'You have found all the stories! The gold stars are the ones you dug right to the bottom.' : n ? 'Here you are again! Choose a family, or touch “Tell me a story!”.' : 'Hello, I’m Margot! I collect the little stories that hide in words. Choose a family!' : !ici ? 'Tu as trouvé toutes les histoires ! Les étoiles d’or, ce sont celles que tu as creusées jusqu’au fond.' : n ? 'Te revoilà ! Choisis une famille, ou touche « Raconte-moi ! ».' : 'Bonjour, je suis Margot ! Je ramasse les petites histoires cachées dans les mots. Choisis une famille !');
  }
  $('#maison').onclick = function () { accueil(true); };

  /* ---------- une histoire : l'étonnement, trois idées, puis le geste ---------- */
  function ouvrir(id) {
    var h = H.un(id); if (!h) return accueil(); ecran('histoire', h.nom, ton(h)); x = h; m = porte = apres = null; pari = -1; adresse(id); window.scrollTo(0, 0); var A = D.alea(h.id.length * 7 + h.niv), t = ton(h);
    $('#image').innerHTML = '<svg viewBox="0 0 360 300" aria-hidden="true">' + propre(D.dr('eto', ['#fffaf0', D.mele(t, '#fff4dc', 0.55)], 0.5, 0.45, 0.7) + D.r(0, 0, 360, 300, 0, D.u('eto')) + D.suite(16, function (i) { var a = i * 137.5 * Math.PI / 180, q = 120 + A() * 60; return '<text class="flotte" style="animation-delay:' + D.n(-A() * 4) + 's" x="' + D.n(180 + Math.cos(a) * q) + '" y="' + D.n(160 + Math.sin(a) * q * 0.75) + '" font-size="' + Math.round(20 + A() * 24) + '" text-anchor="middle" fill="' + t + '" opacity="' + D.n(0.18 + A() * 0.3) + '">?</text>'; }) + '<g transform="translate(180 146) scale(2)">' + D.e(0, 48, 40, 6, 'rgba(43,35,64,.18)') + X.un(h.id) + '</g>' + (Q.P[h.id] ? petitePorte() : '')) + '</svg>'; $('#zones').innerHTML = ''; if (Q.P[h.id]) versSalle(h);
    var o = $('#outils'); o.innerHTML = ''; o.className = 'paris'; h.paris.forEach(function (p, i) { var b = bouton(p, 'choix', function () { pari = i; S.bruit('papier'); jouer(h.paris[i] + T(' ? Vérifions !', '? Let’s see!')); }); b.dataset.pari = i; o.appendChild(b); });
    dit(h.etonne, 'cherche'); parler(h.etonne + ' ' + (ANG ? h.paris[0] + '? ' + h.paris[1] + '? Or: ' + h.paris[2] + '?' : h.paris[0] + ' ? ' + h.paris[1] + ' ? Ou : ' + h.paris[2] + ' ?'));
  }
  function jouer(avant) { m = porte ? GP.cree(x.id, porte, alea) : G.cree(x.id, alea); peinture(); dit(m.dit, 'cherche', avant); if (m.lire) parler((avant ? avant + ' ' : '') + m.dit + ' ' + m.lire); }

  /* ---------- les quatre portes : la salle, une porte (deviner, un geste, un petit carton), puis reculer d'un pas ---------- */
  function petitePorte() { return '<g transform="translate(320 256)">' + D.r(-32, -36, 64, 72, 12, '#fffaf0', '#2b2340', 2.4) + Q.ORDRE.map(function (k, i) { return D.r(i % 2 ? 2 : -24, i > 1 ? 2 : -28, 22, 26, 7, Q.TONS[k]) + D.c(i % 2 ? 19 : -7, i > 1 ? 16 : -14, 2, '#ffd34d'); }).join('') + '</g>'; }
  function versSalle(h) { poser([{ id: 'salle', nom: 'Les quatre portes', x: 320, y: 256, l: 72, h: 80 }], function () { S.bruit('papier'); salle(h.id); }); }
  function image(s) { $('#image').innerHTML = '<svg viewBox="0 0 360 300" aria-hidden="true">' + propre(s) + '</svg>'; }
  function salle(id) {
    var h = H.un(id); if (!h || !Q.P[id]) return ouvrir(id); ecran('histoire', h.nom, ton(h)); x = h; m = apres = null; porte = 'salle'; pari = -1; adresse(id + '.portes'); window.scrollTo(0, 0);
    var l = ouvertes(id), f = Q.ORDRE.filter(function (k) { return l.indexOf(k) < 0; }), o = $('#outils'), vu = (carnet.portes[id] || []).indexOf('recul') >= 0; image(I.hall(id, l, Q.NOMS, Q.TONS, !f.length)); o.innerHTML = ''; o.className = '';
    poser(Q.ORDRE.map(function (k) { return { id: k, nom: Q.NOMS[k] + (l.indexOf(k) >= 0 ? ', ouverte' : ''), x: I.PLACES[k][0], y: 124, l: 78, h: 204 }; }), function (k) { S.bruit('papier'); entrer(id, k); });
    if (f.length) o.appendChild(bouton(Q.NOMS[f[0]] + ' ?', 'un', function () { entrer(id, f[0]); }, 'suivante')); else o.appendChild(bouton(vu ? 'Reculer encore' : 'Prendre du recul', 'un', function () { reculer(id); }, 'recul'));
    dit(!f.length ? 'Les quatre portes sont ouvertes ! Tu peux toutes les revoir, ou reculer d’un pas.' : f.length === 4 ? 'Quatre portes pour une seule chose. Laquelle ouvres-tu ? ' + Q.NOMS[f[0]] + ' ?' : f.length === 1 ? 'Plus qu’une porte fermée !' : 'Encore ' + (f.length === 2 ? 'deux' : 'trois') + ' portes fermées. Laquelle ouvres-tu ?', 'cherche');
  }
  function entrer(id, k) {
    var h = H.un(id), q = Q.P[id] && Q.P[id][k]; if (!h || !q && Q.P[id].main !== k) return salle(id); if (k === Q.P[id].main) { if (!memo.faits[id]) return ouvrir(id); salle(id); return carton(h); }
    ecran('histoire', h.nom, Q.TONS[k]); x = h; m = null; porte = k; pari = -1; adresse(id + '.' + k); window.scrollTo(0, 0); apres = function () { finPorte(h, k); };
    if (!q.r) return jouer(''); var o = $('#outils');
    image(I.question(id, k, Q.NOMS[k], Q.TONS[k]) + petitePorte()); versSalle(h); o.innerHTML = ''; o.className = 'paris'; q.r.forEach(function (p, i) { var b = bouton(p, 'choix', function () { pari = i; S.bruit('papier'); jouer(p + ' ? Vérifions !'); }); b.dataset.pari = i; o.appendChild(b); });
    dit(q.q, 'cherche'); parler(q.q + ' ' + q.r[0] + ' ? ' + q.r[1] + ' ? Ou : ' + q.r[2] + ' ?');
  }
  function noter(id, k) { var l = carnet.portes[id] = carnet.portes[id] || []; if (l.indexOf(k) < 0) { l.push(k); garder(JOURNAL, carnet); } }
  function finPorte(h, k) { noter(h.id, k); var o = $('#outils'), b = bouton('Ouvrir la porte', 'un', function () { cartonPorte(h, k); }, 'vers-porte'); o.innerHTML = ''; o.className = ''; o.appendChild(b); b.focus({ preventScroll: true }); }
  function parle() { var P = el('button', 'rond parle'); P.type = 'button'; P.setAttribute('aria-label', 'Réécouter'); P.innerHTML = $('#redire').innerHTML; P.onclick = function () { S.dire(dernier); }; return P; }
  function feuille(ton, titre, dessin) { var F = $('#feuille'), C = el('div', 'carton court'), tete = el('div', 'tete'), o = el('span', 'grand'); F.innerHTML = ''; C.style.setProperty('--ton', ton); F.appendChild(C); F.hidden = false; C.appendChild(parle()); o.innerHTML = dessin; tete.appendChild(o); tete.appendChild(el('h2', '', titre)); C.appendChild(tete); return C; }
  function cartonPorte(h, k) {
    var q = Q.P[h.id][k], C = feuille(Q.TONS[k], Q.NOMS[k], '<svg viewBox="-50 -50 100 100" aria-hidden="true"><g transform="scale(1.7)">' + propre(I.SIGNES[k]()) + '</g></svg>'), t = [], bas = el('div', 'rang'), s = court() ? q.c : q.l, b, reste;
    if (k === 'moment') { C.appendChild(el('p', 'date', maj(q.dit))); } else { var g = (pari === q.j ? 'Tu avais deviné : ' : 'La réponse : ') + q.r[q.j].charAt(0).toLowerCase() + q.r[q.j].slice(1) + (pari === q.j ? ' !' : '.'); C.appendChild(el('p', 'pari', g)); t.push(g); }
    C.appendChild(el('p', 'texte', s)); t.push(s); if (k === 'mot' && h.sur === 'discute') { C.appendChild(el('p', 'doute', h.doute)); t.push(h.doute); }
    if (k === 'moment') { var e = 'Sur la ligne du temps, les espaces ne sont pas à l’échelle : il y a bien plus loin des pyramides à Rome que des trains aux fusées.'; if (!court()) { C.appendChild(el('p', 'doute', e)); } }
    reste = Q.ORDRE.length - ouvertes(h.id).length; b = reste ? bouton('Les autres portes', 'un', function () { salle(h.id); }, 'portes') : bouton('Prendre du recul', 'un', function () { reculer(h.id); }, 'recul'); bas.appendChild(b); if (!reste) bas.appendChild(bouton('Les portes', '', function () { salle(h.id); }, 'portes')); C.appendChild(bas); b.focus({ preventScroll: true }); C.scrollTop = 0; parler(t.join(' '));
  }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function reculer(id) { var h = H.un(id); ecran('histoire', h.nom, ton(h)); x = h; porte = 'recul'; pari = -1; adresse(id + '.portes'); window.scrollTo(0, 0); apres = function () { noter(id, 'recul'); var o = $('#outils'), b = bouton('Et alors ?', 'un', function () { cartonRecul(h); }, 'alors'); o.innerHTML = ''; o.appendChild(b); b.focus({ preventScroll: true }); }; jouer(''); }
  function cartonRecul(h) {
    var q = Q.P[h.id], C = feuille(ton(h), 'Vu de plus loin', objet(h.id)), s = q.recul[court() ? 0 : 1], t = [s], v = H.un(q.voisin), l = H.liens(h.id).filter(function (k) { return k.id === q.voisin; })[0], bas = el('div', 'rang'), b;
    C.appendChild(el('p', 'texte grand-texte', s)); if (!court() && Object.keys(carnet.portes).filter(function (i) { return carnet.portes[i].indexOf('recul') >= 0; }).length % 2) { C.appendChild(el('p', 'pense', q.pense)); t.push(q.pense); }      // la façon de penser : une histoire sur deux, et seulement aux plus grands
    var a = el('a', 'voisin'), d = el('span', 'dit'), o = el('span', 'petit'); a.href = '#' + v.id; o.innerHTML = objet(v.id); a.appendChild(o); d.appendChild(el('b', '', 'Cela ressemble à : ' + v.nom)); d.appendChild(document.createTextNode(insec(l.dit))); a.appendChild(d); C.appendChild(a); t.push('Cela ressemble à une autre histoire. ' + l.dit);
    b = bouton('Les étagères', 'un', function () { accueil(true); }, 'fermer'); bas.appendChild(b); bas.appendChild(bouton('Les portes', '', function () { salle(h.id); }, 'portes')); C.appendChild(bas); b.focus({ preventScroll: true }); C.scrollTop = 0; parler(t.join(' '));
  }

  function scene() { $('#image').innerHTML = '<svg viewBox="0 0 360 300" aria-hidden="true">' + propre(m.svg()) + '</svg>'; }
  function poser(l, f) { var z = $('#zones'); z.innerHTML = ''; z.className = m && m.frotte ? 'frotte' : ''; l.forEach(function (q) { var b = el('button'); b.type = 'button'; b.dataset.z = q.id; b.setAttribute('aria-label', q.nom); b.style.cssText = 'left:' + (q.x - q.l / 2) / 3.6 + '%;top:' + (q.y - q.h / 2) / 3 + '%;width:' + q.l / 3.6 + '%;height:' + q.h / 3 + '%'; b.onclick = function () { f(q.id); }; z.appendChild(b); }); }
  function peinture() {
    scene(); var o = $('#outils'), c = m.curseur(); o.innerHTML = ''; o.className = '';
    poser(m.zones(), toucher);
    m.boutons().forEach(function (q) { var b = bouton(q.nom, q.un ? 'un' : 'choix', function () { toucher(q.id); }); b.dataset.z = q.id; if (q.choisi !== undefined) b.setAttribute('aria-pressed', !!q.choisi); o.appendChild(b); });
    if (c) glissiere(c, o);
  }
  function glissiere(c, o) {
    var L = el('label', 'glisse' + (c.inverse ? ' inverse' : '')), i = document.createElement('input'), pas = Math.max(1, Math.round((c.max - c.min) / 12)); if (c.max - c.min <= 12) pas = 1; L.appendChild(el('b', '', c.nom)); if (PAGE_EN) i.lang = ANG ? 'en' : 'fr'; i.type = 'range'; i.id = 'curseur'; i.min = c.min; i.max = c.max; i.step = 1; i.value = c.v; i.setAttribute('aria-label', c.nom); L.appendChild(i);
    function va(v, lache) { v = Math.max(c.min, Math.min(c.max, v)); i.value = v; var r = m.regle(v, lache), d = m.curseur(); if (d && d.nom === c.nom) { i.setAttribute('aria-valuetext', d.dit); i.style.setProperty('--v', 100 * (d.v - c.min) / (c.max - c.min) + '%'); } if (r) suite(r, d && d.nom === c.nom); else scene(); }
    i.oninput = function () { va(+i.value, false); }; i.onchange = function () { va(+i.value, true); }; i.style.setProperty('--v', 100 * (c.v - c.min) / (c.max - c.min) + '%');
    function cran(s, k, nom) { var b = bouton(s, 'cran', function () { va(+i.value + k * pas, true); var y = document.getElementById(b.id); if (y) y.focus({ preventScroll: true }); }, k < 0 ? 'moins' : 'plus'); b.setAttribute('aria-label', nom); return b; }
    var a = cran('−', -1, T('Un peu moins', 'A little less')), b = cran('+', 1, T('Un peu plus', 'A little more')), rang = el('div', 'reglage' + (c.inverse ? ' inverse' : '')); rang.appendChild(a); rang.appendChild(L); rang.appendChild(b); o.appendChild(rang);
    // le doigt peut aussi glisser dans l'image
    regle = { c: c, va: va, i: i };
  }
  var regle = null, doigt = null;
  $('#scene').addEventListener('pointerdown', function (ev) { if (!m || m.fini || !m.curseur() || !regle || !regle.i.isConnected) return; doigt = { x: ev.clientX, y: ev.clientY, v: +regle.i.value, l: $('#scene .tableau').clientWidth, a: false }; });
  window.addEventListener('pointermove', function (ev) { if (!doigt || !regle || !regle.i.isConnected) return; var c = regle.c, d = c.sens === 'v' ? doigt.y - ev.clientY : (ev.clientX - doigt.x) * (c.inverse ? -1 : 1); if (Math.abs(d) > 6) doigt.a = true; if (doigt.a) regle.va(Math.round(doigt.v + d / doigt.l * (c.max - c.min) * 1.3), false); });
  function lever() { if (doigt && doigt.a && regle && regle.i.isConnected) regle.va(+regle.i.value, true); doigt = null; } window.addEventListener('pointerup', lever); window.addEventListener('pointercancel', lever);

  // sur la buée, le doigt frotte : chaque morceau traversé s'efface
  var frotte = null;
  $('#scene').addEventListener('pointerdown', function (ev) { frotte = m && m.frotte && !m.fini ? { x: ev.clientX, y: ev.clientY } : null; });
  window.addEventListener('pointermove', function (ev) { if (!frotte || !m || !m.frotte || m.fini || Math.hypot(ev.clientX - frotte.x, ev.clientY - frotte.y) < 8) return; var y = document.elementFromPoint(ev.clientX, ev.clientY), b = y && y.closest('#zones button'); if (b) toucher(b.dataset.z); });
  ['pointerup', 'pointercancel'].forEach(function (e) { window.addEventListener(e, function () { frotte = null; }); });
  function toucher(id) { if (!m || m.fini) return; var r = m.touche(id); if (r) suite(r, false); }
  function suite(r, reste) {
    var dans = document.activeElement && document.activeElement.closest && document.activeElement.closest('#zones, #outils'), id = dans && document.activeElement.dataset.z; if (r.note) S.note(r.note, r.force); else S.bruit(r.bruit);
    if (reste) { scene(); poser(m.zones(), toucher); } else { peinture(); if (dans && !m.fini) { var f = (id && document.querySelector('[data-z="' + id + '"]')) || $('#zones button, #outils button, #curseur'); if (f) f.focus({ preventScroll: true }); } }
    if (m.fini && apres) { apres(r); dit(r.bulle, 'bravo'); } else if (m.fini) finir(r); else if (!m.frotte || $('#bulle').textContent !== insec(r.bulle)) dit(r.bulle, r.bruit === 'non' ? 'cherche' : 'content');
  }
  function finir(r) { var o = $('#outils'), h = x, b = bouton(T('L’histoire', 'The story'), 'un', function () { carton(h); }, 'vers-histoire'); if (!memo.faits[h.id]) { memo.faits[h.id] = 1; garder(CLE, memo); } o.innerHTML = ''; o.className = ''; o.appendChild(b); o.appendChild(bouton(T('Rejouer', 'Play again'), '', function () { ouvrir(h.id); }, 'rejouer')); b.focus({ preventScroll: true }); dit(h.trouve, 'bravo', r.bulle); }

  /* ---------- le carton : l'histoire, la vraie image, et ce qu'il y a derrière ---------- */
  function credit(v) { var s = el('small', 'credit', v.quoi + (/[!?.]$/.test(v.quoi) ? ' ' : '. ') + v.par + ', '), a = el('a', '', v.lic); a.href = v.page; a.target = '_blank'; a.rel = 'noopener'; s.appendChild(a); return s; }
  function carton(h) {
    var F = $('#feuille'), C = el('div', 'carton'), t = [], c = court(), v = ANG && V[h.id] ? V[h.id].en : V[h.id], texte = c ? h.c : h.l, i = 0, bas = el('div', 'rang'), fond = el('div', 'fonds'); F.innerHTML = ''; C.style.setProperty('--ton', ton(h)); F.appendChild(C); F.hidden = false;
    var P = el('button', 'rond parle'); P.type = 'button'; P.setAttribute('aria-label', T('Réécouter l’histoire', 'Listen to the story again')); P.innerHTML = $('#redire').innerHTML; P.onclick = function () { S.dire(dernier); }; C.appendChild(P);
    var tete = el('div', 'tete'), o = el('span', 'grand'); o.innerHTML = objet(h.id); tete.appendChild(o); tete.appendChild(el('h2', '', h.nom)); C.appendChild(tete); t.push(h.nom + '.');
    if (pari >= 0) { var g = pari === h.juste ? T('Tu avais deviné : ', 'You guessed it: ') + mini(h.paris[h.juste]) + T(' !', '!') : T('La réponse : ', 'The answer: ') + mini(h.paris[h.juste]) + '.'; C.appendChild(el('p', 'pari', g)); t.push(g); }
    C.appendChild(el('p', 'texte', texte)); t.push(texte); if (h.doute) { C.appendChild(el('p', 'doute', h.doute)); t.push(h.doute); }
    if (v) { var f = el('figure', 'vraie'), im = document.createElement('img'); if (PAGE_EN) im.lang = ANG ? 'en' : 'fr'; im.src = 'vraies/' + h.id + '.webp'; im.alt = v.quoi; im.width = v.t[0]; im.height = v.t[1]; im.decoding = 'async'; f.appendChild(im); f.appendChild(credit(v)); C.appendChild(f); }
    C.appendChild(fond); C.appendChild(bas); pied(); C.scrollTop = 0; parler(t.join(' '));
    function pied() { bas.innerHTML = ''; var b; if (i < h.encore.length) { b = bouton(i ? T('Et encore derrière ?', 'And behind that?') : T('Et derrière ?', 'What’s behind it?'), 'un', creuser, 'encore'); bas.appendChild(b); } else { b = bouton(T('Une autre histoire', 'Another story'), 'un', function () { var n = conseil() || H.L[(H.L.indexOf(h) + 1) % H.L.length]; ouvrir(n.id); }, 'autre'); bas.appendChild(b); } if (Q.P[h.id]) bas.appendChild(bouton('Les quatre portes', '', function () { salle(h.id); }, 'portes')); bas.appendChild(bouton(T('Les étagères', 'The shelves'), '', function () { accueil(true); }, 'fermer')); b.focus({ preventScroll: true }); }
    function voir(q) { try { C.scrollTo({ top: q.offsetTop - 8, behavior: 'auto' }); } catch (e) { C.scrollTop = q.offsetTop - 8; } }
    function creuser() {
      var e = h.encore[i], q = el('section', 'fond'); q.appendChild(el('h3', '', e[0])); fond.appendChild(q);
      if (e[3]) { q.classList.add('enquete'); var r = el('div', 'rang'); bas.innerHTML = ''; [[T('Vrai', 'True'), 0], [T('Légende', 'Legend'), 1]].forEach(function (k) { r.appendChild(bouton(k[0], 'choix', function () { r.remove(); S.bruit(k[1] ? 'juste' : 'goutte'); repondre(q, e, k[1] ? T('Démasquée !', 'Well spotted!') : T('Beaucoup de gens le croient…', 'Lots of people think so…')); }, k[1] ? 'legende' : 'vrai')); }); q.appendChild(r); q.classList.add('pose'); voir(q); r.firstChild.focus({ preventScroll: true }); parler(e[0] + T(' Vrai, ou légende ?', ' True, or legend?')); }
      else { S.bruit('papier'); repondre(q, e, ''); }
    }
    function repondre(q, e, mot) { var s = e[c ? 1 : 2]; if (mot) q.appendChild(el('p', 'tampon', mot)); q.appendChild(el('p', 'texte', s)); i++; if (i > (carnet.creuse[h.id] || 0)) { carnet.creuse[h.id] = i; garder(JOURNAL, carnet); } var fin = i === h.encore.length ? T('Tu as creusé jusqu’au fond !', 'You dug right to the bottom!') : ''; var es = fin && H.ESSAIS[h.id]; if (fin) { fond.appendChild(el('p', 'fini', fin)); aller(es); } pied(); voir(q); parler([mot || e[0], s, fin, es ? T('À essayer en vrai. ', 'Try it for real. ') + es : ''].join(' ').trim()); }
    // tout au fond : l'essai en vrai, puis les histoires et les jeux voisins, et pourquoi
    function aller(es) {
      if (es) { var b = el('section', 'fond essai'); b.appendChild(el('h3', '', T('À essayer en vrai', 'Try it for real'))); b.appendChild(el('p', 'texte', es)); fond.appendChild(b); }
      var d = el('section', 'voisins'); d.appendChild(el('h3', '', T('Et à côté ?', 'And next door?'))); H.liens(h.id).forEach(function (k) {
        var a = el('a', 'voisin' + (k.jeu ? ' jeu' : '')), t = el('span', 'dit'), o = el('span', 'petit'); a.href = k.jeu ? '../' + k.id + '/' : '#' + k.id; o.innerHTML = k.jeu ? '<svg viewBox="0 0 100 100" aria-hidden="true"><circle cx="50" cy="50" r="44" fill="#ffd34d" stroke="#3a2210" stroke-width="5"/><path d="M40 28L74 50L40 72Z" fill="#3a2210"/></svg>' : objet(k.id); a.appendChild(o); t.appendChild(el('b', '', k.nom)); t.appendChild(document.createTextNode(insec(k.dit))); a.appendChild(t); d.appendChild(a); });
      if (!window.Petites.un(h.id)) { fond.appendChild(d); return; }      // only in English: no star for it in the sky
      var u = el('a', 'voisin ciel'), v = el('span', 'dit'), w = el('span', 'petit'); u.href = '../univers/#h:' + h.id; w.innerHTML = '<svg viewBox="0 0 100 100" aria-hidden="true"><circle cx="50" cy="50" r="46" fill="#1c2255"/><path d="M50 50L22 30M50 50L80 34M50 50L46 82" stroke="#8f9ae0" stroke-width="5"/><circle cx="50" cy="50" r="13" fill="#ffd45c"/><circle cx="22" cy="30" r="8" fill="#fff"/><circle cx="80" cy="34" r="8" fill="#fff"/><circle cx="46" cy="82" r="8" fill="#fff"/></svg>'; u.appendChild(w); v.appendChild(el('b', '', T('À quoi ça ressemble ?', 'What is it like?'))); v.appendChild(document.createTextNode(T('Son étoile, et tout ce qui la touche.', 'Its star, and everything that touches it.'))); u.appendChild(v); d.appendChild(u); fond.appendChild(d);
    }
  }
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && !$('#feuille').hidden) accueil(true); });

  function route() { var h = location.hash.slice(1).replace(/\.en$/, ''), k = h.split('.'); if (k[1] && Q.P[k[0]]) { if (Q.NOMS[k[1]]) entrer(k[0], k[1]); else salle(k[0]); } else if (H.un(h)) ouvrir(h); else accueil(); }
  window.addEventListener('hashchange', function () { var c = PAGE_EN && coursDe(location.hash), h = location.hash.slice(1).replace(/\.en$/, ''); if (c && c !== (ANG ? 'en' : 'fr')) return location.reload(); if (h && (!x || x.id !== h || porte)) route(); });
  window.OriginesJeu = { ouvrir: ouvrir, salle: salle, entrer: entrer, accueil: accueil, conseil: conseil, etat: function () { return { id: x && x.id, joue: !!m, fini: !!(m && m.fini), suite: m && !m.fini ? m.suite() : null, faits: Object.keys(memo.faits), creuse: carnet.creuse, porte: porte, portes: carnet.portes, ouvertes: x && Q.P[x.id] ? ouvertes(x.id) : [], fiche: !$('#feuille').hidden, dernier: dernier, court: court() }; } };
  route();
})();
