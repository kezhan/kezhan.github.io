/* À toi de raconter ! On choisit un chapeau, on prépare son numéro (écouter, comprendre, ranger, tenir le silence, faire monter la voix, de mémoire), puis on va le raconter POUR DE VRAI et on revient le dire.
 * Les numéros sont dans numeros.js, les dessins dans theatre.js et images.js, la voix dans voix.js, la demande au parent dans joueurs/missions.js (« raconter/numéro/à qui »).
 * Gardé sur l'appareil : raconter-v1 { faits: { numéro: 1 } } (joueurs.js en fait des points) ; raconter-v1-journal { muet, dits: { numéro: { à qui: combien } }, miens: [{ i, q phrase, a mot de l'atelier, c chute, d dessin }], suite }.
 * Raconter compte à la maison : le jeu n'enregistre et n'envoie rien, il ne demande aucun prénom. Le doudou écoute sans donner de points. Personne n'a ri ? Ça arrive, et on essaie autrement. */
(function () {
  'use strict';
  var T = window.Theatre, S = window.Son, N = window.Numeros, J = window.Joueurs, M = window.Missions, CLE = 'raconter-v1', JOURNAL = 'raconter-v1-journal', VITE = /[?&]presse/.test(location.search), MIENS_MAX = 12;
  var graine = /[?&]graine=(\d+)/.exec(location.search), alea = Math.random; if (graine) (function (a) { alea = function () { a = (a * 16807) % 2147483647; return a / 2147483647; }; })(+graine[1] + 1);      // pour les essais : mêmes tirages à chaque fois
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and inks follow the age
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); }, insec = T.insec, echap = function (t) { return String(t).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  function objet(o) { return o && typeof o === 'object' && !Array.isArray(o) ? o : {}; }
  function melange(l) { var o = l.slice(), i, j, w; for (i = o.length - 1; i > 0; i--) { j = Math.floor(alea() * (i + 1)); w = o[i]; o[i] = o[j]; o[j] = w; } return o; }

  /* ---------- la mémoire, relue avec prudence ---------- */
  var QUI = N.QUI.map(function (q) { return q[0]; }), memo = { faits: {} }, livre = { muet: false, dits: {}, miens: [], suite: 1 };
  (function () {
    var f = objet(lire(CLE).faits), l = lire(JOURNAL), d = objet(l.dits); N.L.forEach(function (n) { if (f[n.id] === 1) memo.faits[n.id] = 1; }); if (f.atelier === 1) memo.faits.atelier = 1; if (window.Phrases) Phrases.L.forEach(function (p) { if (f['phrase-' + p.id] === 1) memo.faits['phrase-' + p.id] = 1; });
    livre.muet = l.muet === true; (Array.isArray(l.miens) ? l.miens : []).slice(0, MIENS_MAX).forEach(function (m) { if (!m || typeof m !== 'object' || !/^moi-\d{1,6}$/.test(m.i) || livre.miens.some(function (x) { return x.i === m.i; })) return; var x = { i: m.i, q: typeof m.q === 'string' ? m.q.slice(0, 160) : '', a: N.ATELIER[m.a] ? +m.a : -1, c: +m.c || 0, d: Array.isArray(m.d) ? m.d.filter(function (t) { return typeof t === 'string' && /^[\d ]{3,900}$/.test(t); }).slice(0, 40) : [] }; if (x.a >= 0 && !N.ATELIER[x.a][5][x.c]) x.c = 0; if (x.q || x.a >= 0 || x.d.length) livre.miens.push(x); livre.suite = Math.max(livre.suite, +m.i.slice(4) + 1); });
    livre.suite = Math.max(livre.suite, Math.min(999999, +l.suite || 1)); Object.keys(d).forEach(function (i) { if (!num(i)) return; var o = {}; QUI.forEach(function (q) { var v = Math.floor(+objet(d[i])[q]); if (v > 0) o[q] = Math.min(99, v); }); if (Object.keys(o).length) livre.dits[i] = o; });
  })();
  function noter() { garder(JOURNAL, livre); } S.muet = livre.muet;
  // un numéro du jeu, ou un des siens
  function mien(id) { return livre.miens.filter(function (m) { return m.i === id; })[0] || null; }
  // les petites histoires derrière les mots viennent de jeu-origines : on les lit là-bas, sans copie ; sans ce fichier, le jeu s'en passe
  function mot(id) { var P = window.Petites, h = P && P.un && /^mot-/.test(id) ? P.un(id.slice(4)) : null; return h && h.nom && h.etonne && h.c ? { id: id, g: 'mot', t: h.nom, im: ['bavard', 'reflechir', 'livre'], m: [h.etonne, h.c], mot: true, va: '../jeu-origines/#' + id.slice(4) } : null; }
  // les grands récits de jeu-recits, en trois phrases à retenir : lus là-bas aussi
  function grandRecit(id) { var Q = window.Recits, h = Q && Q.un && /^recit-/.test(id) ? Q.un(id.slice(6)) : null; return h && h.nom && h.raconte ? { id: id, g: 'recit', t: h.nom, im: ['livre', 'reflechir', 'bavard'], m: h.raconte, mot: true, va: '../jeu-recits/#' + id.slice(6) } : null; }
  // les phrases célèbres apprises par cœur (parcoeur.js) se récitent comme le reste
  function phrase(id) { var P = window.Phrases, p = P && /^phrase-/.test(id) ? P.un(id.slice(7)) : null; return p ? { id: id, g: 'phrase', t: p.t, im: p.im, m: [P.texte(p), P.fiche(p).qui + '.'], mot: true, cite: true } : null; }
  function num(id) { var n = N.un(id) || mot(id) || grandRecit(id) || phrase(id), m = n ? null : mien(id); if (n) return n; if (!m) return null; var a = m.a >= 0 ? N.ATELIER[m.a] : null; return { id: m.i, g: 'mienne', t: a ? 'Ma blague : ' + a[0] : 'Mon histoire à moi', im: a ? [a[1], a[3]] : [], moi: m, m: a ? [a[2] + ' rencontre ' + a[4] + '.', 'Elle lui dit :', a[5][m.c]].map(function (q, i) { return i === 1 && !/^Une/.test(a[2]) ? 'Il lui dit :' : q; }) : m.q ? [m.q] : [] }; }
  function niveau() { try { var n = J && J.difficulte ? J.difficulte() : null; return n === null || n === undefined ? 4 : n; } catch (e) { return 4; } }
  function grand() { return niveau() >= 7; }
  function textes(n) { return grand() && n.L ? n.L : n.m; }

  /* ---------- Blabla parle ---------- */
  document.body.insertAdjacentHTML('afterbegin', T.defs());
  var dernier = '', langue = '', humeur = '', tour = 0;
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = T.toucan(h); } }
  // o : lg, vite, haut, fin (voir voix.js) ; plus : dit, sans être écrit dans la bulle
  function dit(t, h, plus, o) { dernier = t + (plus ? ' ' + plus : ''); langue = o && o.lg || ''; var B = $('#bulle'); if (langue) B.lang = langue.slice(0, 2); else B.removeAttribute('lang'); B.textContent = insec(t); visage(h || 'content'); S.dire(dernier, o); }
  $('#redire').onclick = function () { S.dire(dernier, langue ? { lg: langue } : null); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = livre.muet = !S.muet; if (S.muet) S.taire(); noter(); boutonSon(); };
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + (cl || ''); b.textContent = insec(t); b.dataset.dit = t; b.onclick = f; return b; }
  function rang() { var r = document.createElement('div'); r.className = 'rang'; [].slice.call(arguments).forEach(function (b) { if (b) r.appendChild(b); }); return r; }
  // une proposition : une image et ce qu'on dit
  function ligne(im, t, f, lg) { var b = document.createElement('button'); b.type = 'button'; b.className = 'ligne'; b.innerHTML = (im ? T.image(im) : '') + '<span' + (lg ? ' lang="' + lg.slice(0, 2) + '"' : '') + '>' + insec(echap(t)) + '</span>'; b.dataset.dit = t; b.onclick = f; return b; }
  function scene(svg, nom) { var z = $('#scene'), a = document.activeElement, f = a && z.contains(a) && a.dataset.p !== undefined; z.innerHTML = '<svg viewBox="0 0 360 230" role="group" aria-label="' + insec(echap(nom || 'Le petit théâtre')) + '">' + svg + '</svg>'; ajuste(); if (f) { f = z.querySelector('[data-p][tabindex="0"]'); if (f) f.focus({ preventScroll: true }); } }
  // un écran haut montre un théâtre plus haut : le fronton et les lampes montent, le balcon apparaît
  function ajuste() { var z = $('#scene'), v = z.firstElementChild, l = z.clientWidth; if (!v || v.id === 'toile' || !l) return; var plus = Math.max(0, Math.min(330, z.clientHeight / l * 360 - 230)), haut = Math.round(plus * 0.82); v.setAttribute('viewBox', '0 ' + -haut + ' 360 ' + Math.round(230 + plus)); qsa('.monte', v).forEach(function (g) { g.setAttribute('transform', 'translate(0 ' + -haut + ')'); }); qsa('.centre', v).forEach(function (g) { g.setAttribute('transform', 'translate(0 ' + Math.round(plus / 2 - haut) + ')'); }); qsa('.balcon', v).forEach(function (g) { g.style.display = haut > 95 ? '' : 'none'; }); }
  if (window.ResizeObserver) new ResizeObserver(ajuste).observe($('#scene')); else window.addEventListener('resize', ajuste);
  function outils() { var z = $('#outils'); z.innerHTML = ''; z.className = ''; [].slice.call(arguments).forEach(function (b) { if (b) z.appendChild(b); }); return z; }

  /* ---------- changer d'écran ---------- */
  var x = null, etapes = [], k = 0, fait = false, etat = {};      // x : le numéro en cours ; etat : l'étape en cours
  function quitter() { tour++; S.taire(); x = null; etapes = []; etat = {}; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function ecran(nom, titre, stand) { document.body.className = stand ? 'cahier e-stand' : 'cahier e-accueil'; document.body.dataset.ecran = nom; $('#stand').hidden = !stand; $('#accueil').hidden = stand; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre').textContent = insec(titre); $('#points').innerHTML = ''; $('#points').removeAttribute('aria-label'); scrollTo(0, 0); }
  function adresse(h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* rien */ } }
  $('#maison').onclick = function () { accueil(); };

  /* ---------- l'accueil : six chapeaux ---------- */
  function combien(g) { return N.L.filter(function (n) { return n.g === g && memo.faits[n.id]; }).length; }
  // le chapeau qui brille : celui où l'enfant a le moins puisé, parmi ce qui est à sa portée
  function conseil() { var v = niveau(), l = N.GENRES.map(function (g) { return g[0]; }).filter(function (g) { return N.L.some(function (n) { return n.g === g && n.niv <= v + 1 && !memo.faits[n.id]; }); }); return l.sort(function (a, b) { return combien(a) - combien(b); })[0] || 'blague'; }
  function prets() { return N.L.filter(function (n) { return memo.faits[n.id]; }).concat(livre.miens.map(function (m) { return num(m.i); })).concat(Object.keys(livre.dits).filter(function (i) { return /^(mot|recit)-/.test(i) || /^phrase-/.test(i) && !memo.faits[i]; }).map(num)).concat(Object.keys(memo.faits).filter(function (i) { return /^phrase-/.test(i); }).map(num)).filter(Boolean); }
  function vraiPublic(id) { var d = livre.dits[id] || {}; return Object.keys(d).filter(function (q) { return q !== 'doudou'; }); }
  function accueil() {
    quitter(); ecran('accueil', 'À toi de raconter !', false); adresse(location.hash === '#creuser' ? 'creuser' : '');   /* « #creuser » : la question à creuser (joueurs/creuser.js) la lit après nous, puis l'efface */ var ici = conseil(), P = prets(), a = P.filter(function (n) { return !vraiPublic(n.id).length; });
    $('#accueil').innerHTML = T.enseigne() + (a.length ? '<button type="button" class="attente" data-raconte="' + a[a.length - 1].id + '">' + vignette(a[a.length - 1]) + '<span><b>' + insec(echap(a[a.length - 1].t)) + '</b>' + insec('C’est raconté ? Touche ici !') + '</span></button>' : '')
      + '<div class="chapeaux">' + N.GENRES.map(function (g) { return '<button type="button" class="carte' + (g[0] === ici ? ' ici' : '') + '" data-genre="' + g[0] + '" style="--ton:' + T.TONS[g[0]] + '">' + T.chapeau(g[0]) + '<b>' + insec(g[1]) + '</b></button>'; }).join('') + '</div><div class="deux">' + (PC ? '<button type="button" class="large phrases" data-va="phrases">' + T.image('coeur') + '<span><b>Phrases célèbres</b>' + insec(PC.attend().length ? 'Une phrase revient te voir !' : 'À savoir par cœur') + '</span></button>' : '') + '<button type="button" class="large" data-va="carnet">' + T.image('carnet') + '<span><b>Mon carnet</b>' + insec(P.length ? P.length + (P.length > 1 ? ' numéros que je sais' : ' numéro que je sais') : 'Il attend ton premier numéro') + '</span></button><button type="button" class="large" data-va="atelier">' + T.image('crayon') + '<span><b>J’invente ma blague</b>' + insec('Un mot, deux sens, et hop !') + '</span></button>' + (window.Petites && Petites.L && Petites.L.length ? '<button type="button" class="large" data-va="mots">' + T.image('livre') + '<span><b>L’histoire d’un mot</b>' + insec('Une petite surprise à raconter') + '</span></button>' : '') + '</div>' + '<p data-creuser></p>'; if (window.Creuser) window.Creuser.entree();
    qsa('[data-genre]').forEach(function (b) { b.onclick = function () { S.bruit('chapeau'); tirer(b.dataset.genre); }; }); qsa('[data-va]').forEach(function (b) { b.onclick = function () { S.bruit('pose'); ({ carnet: carnet, atelier: atelier, mots: tirerMot, phrases: PC && PC.collection })[b.dataset.va](); }; }); qsa('[data-raconte]').forEach(function (b) { b.onclick = function () { raconter(b.dataset.raconte); }; });
    dit(a.length ? 'Te revoilà ! As-tu raconté « ' + a[a.length - 1].t + ' » ? Dis-le-moi, ou prends un autre chapeau.' : P.length ? 'Te revoilà ! Le chapeau qui brille est pour toi. Prends celui que tu veux.' : 'Coucou, c’est Blabla ! Ici, on prépare une blague, une histoire ou un tour, puis on va le raconter pour de vrai. Touche un chapeau !', 'content');
  }
  function dessin(m) { return '<svg viewBox="0 0 100 100" class="im" aria-hidden="true">' + traits(m.d) + '</svg>'; }
  function traits(d) { return d.map(function (t) { var q = t.trim().split(/ +/), s = ''; for (var i = 0; i + 1 < q.length; i += 2) s += (i ? 'L' : 'M') + q[i] + ' ' + q[i + 1]; return '<path d="' + s + (q.length < 4 ? 'l.1 0' : '') + '" fill="none" stroke="#3f3a78" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/>'; }).join(''); }
  function vignette(n) { return n.moi && n.moi.d.length ? dessin(n.moi) : T.image(n.im.length ? n.im[n.g === 'devinette' ? 0 : n.im.length - 1] : 'crayon'); }

  /* ---------- le tirage ---------- */
  var vus = [];      // ce qui vient d'être proposé ne revient pas tout de suite
  function choisir(g) {
    var v = niveau(), l = N.L.filter(function (n) { return n.g === g; }), neuf = l.filter(function (n) { return !memo.faits[n.id]; }), bon = function (l) { return l.filter(function (n) { return n.niv <= v + 1 && n.niv >= v - 4; }); }, q = bon(neuf); if (q.length < 3) q = neuf.filter(function (n) { return n.niv <= v + 1; }); if (!q.length) q = bon(l); if (!q.length) q = l;
    var r = q.filter(function (n) { return vus.indexOf(n.id) < 0; }); if (!r.length) { vus = vus.filter(function (i) { return !N.un(i) || N.un(i).g !== g; }).concat(etat.tire ? [etat.tire] : []); r = q.filter(function (n) { return vus.indexOf(n.id) < 0; }); if (!r.length) r = q; }
    r = r[Math.floor(alea() * r.length)]; vus.push(r.id); return r;
  }
  // les jeux du jour, d'après le livre des points : de quoi se rappeler ce qu'on a appris
  function duJour() { try { var j = J && J.actif && J.actif(), a = new Date(); if (!j) return ''; a.setHours(0, 0, 0, 0); var o = []; J.compte(j.id).lignes.forEach(function (l) { if (l.q === 'jeu' && l.t >= a.getTime() && l.j !== 'jeu-raconter' && l.m && l.m.length < 34 && o.indexOf(l.m) < 0) o.push(l.m); }); return o.slice(-2).join(' et '); } catch (e) { return ''; } }
  function tirer(g) {
    var tire = etat.tire; quitter(); etat.tire = tire; var n = choisir(g), G = N.GENRES.filter(function (q) { return q[0] === g; })[0], jour = g === 'appris' ? duJour() : ''; etat = { tire: n.id }; ecran('tirage', G[1], true); scene(T.tirage(g, n.im[g === 'devinette' || n.m.length === 2 ? 0 : g === 'vrai' ? 0 : n.im.length - 1]), n.t);
    outils(rang(bouton('Je prends !', 'un', function () { ouvrir(n.id); }), bouton('Une autre carte', '', function () { S.bruit('chapeau'); tirer(g); })));
    dit(n.t + ' !', 'bravo', (jour ? 'Aujourd’hui, tu as joué à ' + jour + '. ' : '') + 'Tu prends, ou une autre carte ?'); if (jour) $('#bulle').textContent = insec(n.t + ' ! Aujourd’hui, tu as joué à ' + jour + '.');
  }

  function tirerMot() {
    var v = niveau(), l = Petites.L.filter(function (h) { return !(h.niv > v + 1) && mot('mot-' + h.id); }), r, n; if (!l.length) l = Petites.L; r = l.filter(function (h) { return !livre.dits['mot-' + h.id] && vus.indexOf('mot-' + h.id) < 0; }); if (!r.length) { vus = []; r = l; } n = mot('mot-' + r[Math.floor(alea() * r.length)].id); if (!n) return accueil();
    quitter(); vus.push(n.id); etat = { tire: n.id, e: 'mot' }; ecran('mot', 'L’histoire d’un mot', true); scene(T.numero('livre', 'parle'), n.t); var a = document.createElement('a'), p = document.createElement('p'); a.className = 'gros'; a.href = n.va; a.textContent = insec('Voir son histoire'); p.className = 'recit'; p.textContent = insec(n.m[1]); outils(p, rang(bouton('C’est raconté !', 'un', function () { raconter(n.id); }), bouton('Une autre', '', function () { S.bruit('chapeau'); tirerMot(); }), a)); dit(n.m[0], 'parle', n.m[1]);
  }

  // un grand récit, vécu dans « Entre dans l'histoire » : trois phrases, l'une après l'autre, puis on va le raconter
  function redire(id) {
    var n = grandRecit(id); if (!n) return accueil(); quitter(); etat = { tire: n.id, e: 'recit' }; ecran('mot', n.t, true); adresse(id); scene(T.numero('livre', 'parle'), n.t); var p = document.createElement('p'), a = document.createElement('a'), i = 0; p.className = 'recit'; a.className = 'gros'; a.href = n.va; a.textContent = insec('Revivre la scène');
    var b = bouton('Et après ?', 'un', function () { S.bruit('pose'); i++; montre(); }); b.id = 'apres'; function montre() { p.textContent = insec(n.m[i]); if (i === n.m.length - 1) { b.textContent = insec('C’est raconté !'); b.dataset.dit = 'C’est raconté !'; b.onclick = function () { raconter(id); }; dit('Et voilà la fin. À toi : raconte-la avec tes mots !', 'parle', n.m[i]); } else dit(i ? 'Et ensuite…' : 'Trois phrases à retenir. Voici la première !', 'parle', n.m[i]); }
    outils(p, rang(b, a)); montre();
  }

  /* ---------- préparer un numéro ---------- */
  // de : l'étape où l'on commence (pour les essais)
  function ouvrir(id, de) {
    var n = N.un(id); if (!n) return accueil(); quitter(); x = n; k = de || 0; fait = false; var g = grand();
    etapes = ['ecoute', 'comprendre', n.m.length > 2 ? 'ordre' : 'chute'].concat(n.g === 'virelangue' ? ['vitesse'] : g ? ['silence', 'voix'] : ['silence'], ['memoire']);
    ecran('numero', n.t, true); document.body.style.setProperty('--ton', T.TONS[n.g]); adresse(id); entrer('');
  }
  function points() { var z = $('#points'); z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, etapes.length) + ' sur ' + etapes.length); z.innerHTML = etapes.map(function (_, i) { return '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function entrer(oui) { tour++; etat = { e: etapes[k] }; points(); E[etapes[k]](oui ? oui + ' ' : ''); }
  function suivre(oui, ms) { etat.verrou = true; k++; points(); visage('bravo'); var o = oui; apres(ms === undefined ? 700 : ms, function () { if (k < etapes.length) entrer(o); else fin(); }); }
  function au(l) { return 'Au choix : ' + l.join(' ; ou : ') + (/[.?!…]$/.test(l[l.length - 1]) ? '' : '.'); }
  var CONSIGNE = { blague: 'Pourquoi c’est drôle ?', devinette: 'Quel est le secret de cette devinette ?', vrai: 'Alors, qu’est-ce qui est vrai ?', virelangue: 'Pourquoi c’est difficile à dire ?', tour: 'Comment ça marche ?', appris: 'Comment en faire une bonne histoire ?' };
  function rire(n) { return n.g === 'vrai' || n.g === 'tour' || n.g === 'appris' ? 'etonne' : 'rit'; }
  function bruitRire(n) { S.bruit(rire(n) === 'rit' ? 'rit' : 'oh'); }

  var E = {
    /* 1. la voix montre une fois : un morceau, une image ; un silence avant la chute ; puis la salle */
    ecoute: function () {
      var n = x, l = textes(n), z = l.length; outils(rang(bouton('À moi !', 'un', function () { if (etat.verrou) return; S.bruit('pose'); suivre('', 0); }), bouton('Encore une fois', '', function () { S.taire(); entrer(''); })));
      scene(T.numero(n.im[0], 'content'), n.t); dit('Écoute, je te montre. ' + (n.g === 'appris' ? 'Remplis les trous dans ta tête !' : n.g === 'tour' ? 'Et prends ce qu’il faut !' : 'Après, ce sera à toi !'), 'content', '', { fin: function () { un(0); } });
      function un(i) {
        if (i === z) return apres(500, function () { etat.fini = true; scene(T.salle(rire(n)), 'Le public'); bruitRire(n); if (n.fr) dit(n.fr, 'content'); else visage('bravo'); });
        if (i === z - 1 && n.g !== 'virelangue') { visage('chut'); return apres(1100, function () { dire(i); }); } dire(i);
      }
      function dire(i) { var v = z === 2 && i === 1 ? 2 : i; scene(T.numero(n.im[v], i === z - 1 ? 'bravo' : 'parle', n.im.slice(0, v)), n.t); dit(l[i], i === z - 1 ? 'bravo' : 'parle', '', { lg: n.lg, fin: function () { un(i + 1); } }); }
    },
    /* 2. pourquoi ça marche */
    comprendre: function (oui) {
      var n = x, juste = n.c.filter(function (q) { return q[2]; }).length, reste = juste, q = juste > 1 ? 'Un mot veut dire deux choses ! Touche les deux.' : CONSIGNE[n.g], l = melange(n.c), z; etat.essais = 0;
      scene(T.numero(n.im[2], 'pense', n.im.slice(0, 2)), n.t);
      z = outils.apply(null, l.map(function (c) { var b = ligne(c[0], c[1], function () {
        if (etat.verrou || b.classList.contains('bon')) return; etat.essais++; if (etat.essais === 1 && J && J.resultat) try { J.resultat(!!c[2]); } catch (e) { /* sans joueur */ }
        if (!c[2]) { b.classList.add('faux'); b.disabled = true; S.bruit('non'); return dit(juste > 1 ? 'Pas celle-là. Cherche ce que le mot veut dire.' : 'Hmm, pas ça. Réécoute dans ta tête, et essaie encore.', 'pense'); }
        b.classList.add('bon'); S.bruit('juste'); if (--reste) return dit('Oui ! Et l’autre sens ?', 'content');
        etat.verrou = true; etat.su = true; qsa('#outils .ligne').forEach(function (y) { if (!y.classList.contains('bon')) y.hidden = true; }); $('#outils').appendChild(rang(bouton('Continuer', 'un', function () { S.bruit('pose'); suivre('', 0); }))); dit(n.x, 'bravo', 'Touche Continuer.');
      }); b.dataset.juste = c[2]; return b; })); z.className = 'lignes'; dit(oui + q, 'pense', au(l.map(function (c) { return c[1]; })));
    },
    /* 3. remettre les morceaux dans l'ordre */
    ordre: function (oui) {
      var n = x, l = textes(n), o = melange([0, 1, 2]), i = 0; if (o.join() === '0,1,2') o = [1, 2, 0]; scene(T.trois(n.im, 0, 0), n.t);
      outils.apply(null, o.map(function (v) { var b = ligne(n.im[v], l[v], function () {
        if (etat.verrou || b.disabled) return; if (v !== i) { S.bruit('non'); b.classList.add('bouge'); apres(500, function () { b.classList.remove('bouge'); }); return dit(v === 2 ? 'Oh, tu dis déjà la fin ! Que faut-il dire avant ?' : i ? 'Pas encore. Qu’est-ce qui vient juste après ?' : 'Par quoi commence l’histoire ?', 'pense'); }
        b.disabled = true; b.classList.add('bon'); i++; etat.i = i; scene(T.trois(n.im, i, 0), n.t); S.perle(i); if (i < 3) return dit(l[v], 'parle', '', { lg: n.lg }); dit(l[v], 'bravo', '', { lg: n.lg, fin: function () { if (etat.e === 'ordre' && !etat.verrou) suivre('Tout est dans l’ordre !', 100); } });
      }, n.lg); b.dataset.v = v; return b; })).className = 'lignes'; var pas = n.lg ? null : o.map(function (v) { return l[v]; }); dit(oui + 'Tout s’est mélangé ! Par quoi ça commence ?', 'pense', pas ? pas.join(' … ') : '');
    },
    /* 3 bis. la bonne chute parmi trois */
    chute: function (oui) {
      var n = x, l = textes(n), a = n.faux ? n.faux.map(function (f) { return { im: ['', '', f[0]], m: ['', f[1]], lg: n.lg }; }) : melange(N.L.filter(function (q) { return q.id !== n.id && q.m.length === 2 && !q.lg && q.g === n.g && q.niv <= niveau() + 2; })), c = [n].concat(a.slice(0, 2)), o = melange(c); etat.essais = 0; scene(T.numero(n.im[0], 'parle'), n.t);
      outils.apply(null, o.map(function (q) { var b = ligne(q.im[2], q.m[1], function () { if (etat.verrou || b.disabled) return; etat.essais++; if (q !== n) { S.bruit('non'); b.disabled = true; b.classList.add('faux'); return dit(n.faux ? 'Drôle d’idée ! Mais ce n’est pas cette fin-là.' : 'Drôle d’idée ! Mais c’est la fin d’une autre.', 'pense'); } b.classList.add('bon'); S.bruit('juste'); scene(T.numero(n.im[2], 'bravo', n.im.slice(0, 2)), n.t); etat.verrou = true; dit(q.m[1], 'bravo', '', { lg: n.lg, fin: function () { suivre('C’est bien elle !', 100); } }); }, q.lg); b.dataset.juste = q === n ? 1 : 0; return b; })).className = 'lignes';
      if (n.lg) { var d = document.createElement('p'); d.className = 'recit'; d.lang = n.lg.slice(0, 2); d.textContent = insec(l[0]); $('#outils').insertBefore(d, $('#outils').firstChild); dit('Trouve la bonne fin !', 'pense'); } else dit(oui + l[0] + ' Trouve la bonne fin !', 'pense', au(o.map(function (q) { return q.m[1]; })));
    },
    /* 4. le silence avant la chute : le public retient son souffle, le ballon se gonfle, il devient doré */
    silence: function (oui) {
      var n = x, l = textes(n), rate = etat.rate || 0, ici, t = 0, vu = 0; etat.rate = rate; etat.phase = 'pret'; scene(T.salle('attend'), 'Le public attend'); outils(rang(bouton('Je commence', 'un', debut)));
      dit(oui + 'Le secret : un petit silence avant la fin. Quand le ballon devient doré, touche « La chute ! »', 'chut'); ici = tour;
      function debut() { if (etat.phase !== 'pret') return; etat.phase = 'dit'; scene(T.salle('ecoute'), 'Le public écoute'); outils(rang(bouton('La chute !', 'un chute', lache))); dit(l[l.length - 2], 'parle', '', { lg: n.lg, fin: souffle }); }
      function souffle() { if (ici !== tour) return; etat.phase = 'souffle'; visage('chut'); $('#bulle').textContent = 'Chut…'; t = 0; vu = 0; requestAnimationFrame(image); }
      // le ballon se remplit en trois secondes ; doré entre la moitié et la fin. Après deux essais, il attend plus longtemps
      function image(d) { if (ici !== tour || etat.phase !== 'souffle') return; t += vu ? Math.min(60, d - vu) : 0; vu = d; var q = t / (VITE ? 700 : 2900), or = q >= 0.5; if (or && !etat.or) S.bruit('dore'); etat.or = or; if (q > (etat.rate > 1 ? 3 : 1.45)) return perdu('Ouf, trop long ! Ils ont repris leur souffle. Un peu plus tôt !', 'baille'); scene(T.salle('retient', T.souffle(Math.min(1, q), or)), 'Le public retient son souffle'); requestAnimationFrame(image); }
      function perdu(m, h) { etat.phase = 'pret'; etat.or = false; etat.rate++; S.bruit('souffle'); scene(T.salle(h), 'Le public'); outils(rang(bouton('Je recommence', 'un', debut))); dit(m, 'pense'); }
      function lache() {
        if (etat.phase === 'dit') { S.taire(); return perdu('Trop tôt ! Laisse-les se demander ce qui va arriver.', 'attend'); } if (etat.phase !== 'souffle') return; if (!etat.or) return perdu('Presque ! Attends que le ballon soit doré.', 'attend');
        etat.phase = 'gagne'; etat.verrou = true; outils(rang()); scene(T.salle(rire(n)), 'Le public'); bruitRire(n); dit(l[l.length - 1], 'bravo', '', { lg: n.lg, fin: function () { suivre('Tu as tenu le silence !', 700); } });
      }
      etat.touche = function () { if (etat.phase === 'souffle') lache(); };
    },
    /* 5. la voix qui monte, perle après perle, puis la chute. Dans une autre langue, c'est la phrase traduite que l'on coupe (tr), marquée de sa langue pour que personne ne la retraduise */
    voix: function (oui) {
      var n = x, l = textes(n), tr = !n.lg && window.Langues && Langues.active ? Langues.langue : '', q = n.m[n.m.length - 2], m = groupes(courte(tr ? Langues.t(q) : q)), i = 0, dessine = function () { scene(T.perles(m, i, n.im[2], tr || n.lg), 'Des perles qui montent'); }; dessine(); outils();
      dit(oui + 'Maintenant, ta voix monte ! Dis chaque morceau un peu plus haut, et touche sa perle.', 'parle');
      etat.touche = function (p) { if (etat.verrou || p !== i) return; i++; etat.i = i; S.perle(i); dessine(); if (p < m.length) return dit(m[p], 'parle', '', { lg: n.lg || tr, haut: 0.9 + 0.5 * p / m.length }); etat.verrou = true; dit(l[l.length - 1], 'bravo', '', { lg: n.lg, haut: 0.9, fin: function () { suivre('Ta voix a grimpé, puis hop !', 300); } }); };
    },
    /* 5 bis. le virelangue, trois fois : tout doux, normal, très vite */
    vitesse: function (oui) {
      var n = x, l = textes(n).join(' '), i = 0, V = [0.62, 1, 1.4], M = ['Tout doucement d’abord. Dis-le avec moi !', 'Maintenant, normalement !', 'Et maintenant, très vite ! Ta langue s’emmêle ? C’est fait pour ça !']; pose(oui);
      function pose(o) { etat.i = i; scene(T.course(i), 'Tout doux, normal, très vite'); outils(rang(bouton('Je l’ai dit !', 'un', function () { if (etat.verrou) return; S.bruit(i === 2 ? 'rit' : 'juste'); if (++i < 3) return pose(''); suivre('Quelle langue agile !', 500); }), bouton('Écouter', '', function () { S.dire(l, { lg: n.lg, vite: V[i] }); }))); var ici = i; dit(o + M[i], i === 2 ? 'bravo' : 'parle', '', { fin: function () { if (etat.i === ici && !etat.verrou) { langue = n.lg || ''; dernier = l; S.dire(l, { lg: n.lg, vite: V[ici] }); } } }); }
    },
    /* 6. de mémoire, avec trois images */
    memoire: function (oui) {
      var n = x, l = textes(n), z = l.length, ims = z === 2 ? [n.im[0], n.im[2]] : n.im, i = 0, dessine = function () { scene(T.trois(ims, z, i, i < z), n.t); }; dessine();
      outils(rang(bouton('Souffle-moi', '', function () { if (!etat.verrou) dit(l[Math.min(i, z - 1)], 'chut', '', { lg: n.lg }); }))); dit(oui + 'À toi, de mémoire et à voix haute ! Touche chaque image quand tu l’as dite.', 'content');
      etat.touche = function (p) { if (etat.verrou) return; if (p !== i) return dit(p < i ? 'Celle-là, c’est dit ! Regarde l’image qui brille.' : 'Avant celle-là, il y a l’image qui brille.', 'pense'); i++; etat.i = i; S.perle(i); dessine(); if (i < z) return dit(i === z - 1 ? 'Oui ! Un petit silence… et la fin !' : 'Oui ! Et ensuite ?', 'content'); etat.verrou = true; apres(500, function () { scene(T.salle('bravo'), 'Le public applaudit'); bruitRire(n); suivre('', 1700); }); };
    }
  };
  // une phrase coupée en trois à cinq petits groupes, qui tiennent sur une perle
  // d'une longue phrase, on ne garde que la fin, celle qui mène à la chute
  function courte(t) { var l = t.match(/[^.?!…,:]+[.?!…,: »]*/g) || [t], c = ''; while (l.length && (c.length < 24 || (l[l.length - 1] + c).length <= 68)) c = l.pop() + c; return c.trim(); }
  function groupes(t) { var m = t.replace(/ ([?!:;»…])/g, '\u00a0$1').replace(/« /g, '«\u00a0').split(' '), l = [], but = Math.max(3, Math.min(5, Math.round(t.length / 13))), par = t.length / but, c = ''; m.forEach(function (w, i) { c += (c ? ' ' : '') + w; var reste = m.slice(i + 1).join(' ').length; if (c.length >= par * 0.8 && reste > 4 && l.length < but - 1) { l.push(c); c = ''; } }); if (c) l.push(c); return l; }

  /* ---------- la fiche : c'est prêt ---------- */
  function feuille(html, nom) { var F = $('#feuille'); F.hidden = false; F.setAttribute('aria-label', insec(nom)); F.innerHTML = '<div class="carton">' + html + '<div class="rang" id="fbs"></div></div>'; F.scrollTop = 0; return $('#fbs'); }
  function pied(z, l) { l.forEach(function (b) { if (b) z.appendChild(b); }); var p = z.querySelector('.gros'); if (p) p.focus({ preventScroll: true }); }
  function parler(t) { dernier = t; langue = ''; S.dire(t); }
  function fin() {
    var n = x, neuve = !memo.faits[n.id]; memo.faits[n.id] = 1; if (neuve) garder(CLE, memo); fait = true; etat = { e: 'fin' }; S.bruit('bravo');
    var z = feuille('<div class="haut">' + T.toucan('bravo') + '<h2>' + insec('C’est prêt !') + '</h2></div><div class="trois">' + n.im.map(function (i) { return T.image(i); }).join('') + '</div><p class="idee">' + insec('« ' + n.t + ' » est dans ton carnet. Maintenant, va raconter ça pour de vrai ! À qui ?') + '</p>', 'Numéro préparé');
    pied(z, [bouton('J’y vais !', 'un', function () { raconter(n.id); }), bouton('Autre chose', '', function () { tirer(n.g); }), bouton('Encore', '', function () { ouvrir(n.id); })]); if (n.j) z.insertAdjacentHTML('afterend', '<div class="liens"><a href="' + n.j[0] + '">' + insec(n.j[1]) + '</a></div>');
    parler('C’est prêt ! « ' + n.t + ' » est dans ton carnet. Maintenant, va raconter ça pour de vrai ! À qui ?');
  }

  /* ---------- pour de vrai : à qui, et qu'ont-ils fait ? ---------- */
  function raconter(id) {
    var n = num(id); if (!n) return accueil(); quitter(); ecran('raconter', 'Pour de vrai !', true); document.body.style.setProperty('--ton', '#d6364f'); adresse(''); etat = { e: 'qui', id: id }; scene(affiche(n), n.t); var d = livre.dits[id] || {};
    outils.apply(null, N.QUI.map(function (q) { var b = ligne(q[2], q[1], function () { S.bruit('pose'); reaction(n, q); }); b.dataset.qui = q[0]; if (d[q[0]]) b.insertAdjacentHTML('beforeend', '<i class="deja" role="img" aria-label="déjà fait"></i>'); return b; })).className = 'grille';
    dit(n.cite ? 'Va réciter ta phrase, puis explique-la avec un exemple de ta vie à toi. C’est fait ? Dis-moi à qui.' : 'Va raconter, je t’attends ici ! C’est fait ? Dis-moi à qui.', 'content', au(N.QUI.map(function (q) { return q[1]; })));
  }
  function affiche(n) { return n.im.length ? T.trois(n.im, 3, 0) : T.scene('<g class="surgit"><rect x="112" y="52" width="136" height="136" rx="14" fill="#fffaf0" stroke="#2b2540" stroke-width="3"/>' + (n.moi.d.length ? '<svg x="122" y="62" width="116" height="116" viewBox="0 0 100 100">' + traits(n.moi.d) + '</svg>' : T.pose('crayon', 132, 72, 96)) + '</g>'); }
  var MINES = [['rit', 'Ça a beaucoup plu !', 'Ils ont ri, ou fait « oh ! »'], ['sourit', 'Un sourire', 'Ils ont souri'], ['attend', 'Rien du tout', 'Rien, cette fois']];
  function reaction(n, q) {
    etat = { e: 'reaction', id: n.id, qui: q[0] }; scene(T.salle('ecoute'), 'Le public'); var z = outils.apply(null, MINES.map(function (m, i) { var b = document.createElement('button'); b.type = 'button'; b.className = 'mine'; b.innerHTML = T.visage(m[0]) + '<b>' + insec(m[2]) + '</b>'; b.dataset.dit = m[2]; b.dataset.mine = i + 1; b.onclick = function () { conclure(n, q, i + 1); }; return b; })); z.className = 'mines'; dit('Et alors, qu’ont-ils fait ?', 'pense', au(MINES.map(function (m) { return m[2]; })));
  }
  // rien, ça arrive aussi : un conseil à essayer, pas un reproche
  var CONSEILS = ['Ça arrive à tout le monde, même aux clowns ! La prochaine fois, attends un peu plus avant la fin.', 'Tu as osé, et c’est le plus dur ! Essaie avec une voix de personnage.', 'Peut-être étaient-ils occupés ? Demande d’abord : « Je peux te raconter quelque chose ? »', 'Tout le monde ne rit pas des mêmes choses. Essaie avec quelqu’un d’autre !', 'Regarde-les dans les yeux juste avant la fin. Ça change tout !'];
  function conclure(n, q, r) {
    var id = n.id, d = livre.dits[id] = livre.dits[id] || {}, avant = 0, jr = null, etatM = '', p = 0, t, m = ''; Object.keys(d).forEach(function (k) { avant += d[k]; }); d[q[0]] = Math.min(99, (d[q[0]] || 0) + 1); noter(); etat = { e: 'conclu', id: id, qui: q[0], mine: r };
    t = q[0] === 'doudou' ? 'Ton doudou a tout écouté ! Te voilà prêt pour un vrai public.' : r === 1 ? 'Bravo ! Tu as fait passer un bon moment à quelqu’un.' : r === 2 ? 'Un sourire, c’est déjà un cadeau !' : CONSEILS[Math.floor(alea() * CONSEILS.length)];
    if (q[0] === 'doudou') t = 'Ton doudou a tout écouté ! Et maintenant, un vrai public ?';
    try { jr = J && J.actif && J.actif(); } catch (e) { /* sans joueur */ }
    if (q[0] !== 'doudou') {
      if (!jr) etatM = 'seul'; else if (M && M.essayer) { var ref = 'raconter/' + id + '/' + q[0], nom = 'Raconter : ' + n.t; if (M.essayer(jr.id, ref, nom, '« ' + n.t + ' », raconté ' + q[3] + '.', r)) { etatM = 'demande'; p = (M.une(jr.id, ref) || {}).p || 0; } else if ((M.une(jr.id, ref) || {}).attend) etatM = 'deja'; else etatM = 'plein'; }
      m = { seul: 'Choisis ton joueur : la prochaine fois, tu pourras demander des points.', demande: p + ' points t’attendent : montre ceci à un parent, il dira oui.', deja: 'Tu as déjà demandé des points pour ça : un parent va répondre.', plein: 'C’est assez de points demandés pour aujourd’hui, bravo ! C’est noté dans ton carnet.' }[etatM] || ''; } etat.m = etatM; etat.p = p;
    S.bruit(r === 3 ? 'juste' : 'bravo'); scene(T.salle(r === 1 ? 'bravo' : r === 2 ? 'sourit' : 'attend'), 'Le public');
    var z = feuille('<div class="haut">' + T.toucan(r === 3 ? 'content' : 'bravo') + '<h2>' + insec(q[0] === 'doudou' ? 'Bien répété !' : 'Tu as osé !') + '</h2></div><p class="idee">' + insec(t) + '</p>' + (m ? '<p class="points' + (p ? ' or' : '') + '">' + insec(m) + '</p>' : ''), 'Raconté pour de vrai');
    pied(z, [q[0] === 'doudou' ? bouton('À un vrai public', 'un', function () { raconter(id); }) : bouton('Le théâtre', 'un', accueil), q[0] === 'doudou' ? bouton('Le théâtre', '', accueil) : bouton('À quelqu’un d’autre', '', function () { raconter(id); }), bouton('Mon carnet', '', carnet), n.moi || n.mot ? null : r === 3 ? bouton('Je m’entraîne', '', function () { ouvrir(id); }) : null]);
    if (etatM === 'demande' || etatM === 'deja') z.insertAdjacentHTML('afterend', '<div class="liens"><a href="../joueurs/parents.html">Pour le parent : répondre</a></div>'); else if (etatM === 'seul') z.insertAdjacentHTML('afterend', '<div class="liens"><a href="../joueurs/">Choisir mon joueur</a></div>');
    parler((q[0] === 'doudou' ? 'Bien répété ! ' : 'Tu as osé ! ') + t + (m ? ' ' + m : ''));
  }

  /* ---------- le carnet ---------- */
  function carnet() {
    quitter(); ecran('carnet', 'Mon carnet', false); adresse('carnet'); var P = prets().reverse(), dits = P.filter(function (n) { return vraiPublic(n.id).length; }).length;
    $('#accueil').innerHTML = '<div class="page"><h2>' + insec(P.length ? 'Ce que je sais raconter' : 'Mon carnet est tout neuf') + '</h2><div class="fiches">' + P.map(function (n) { var d = livre.dits[n.id] || {}, q = N.QUI.filter(function (q) { return d[q[0]]; }); return '<button type="button" class="fiche" data-num="' + n.id + '">' + vignette(n) + '<span><b>' + insec(echap(n.t)) + '</b>' + (q.length ? '<span class="aqui" role="img" aria-label="Raconté ' + q.map(function (y) { return y[3]; }).join(', ') + '">' + q.map(function (y) { return T.image(y[2]); }).join('') + '</span>' : '<small>' + insec('Pas encore raconté') + '</small>') + '</span></button>'; }).join('') + '<button type="button" class="fiche plus" id="nouvelle">' + T.image('crayon') + '<span><b>' + insec('J’en invente une') + '</b></span></button></div></div>';
    qsa('[data-num]').forEach(function (b) { b.onclick = function () { fiche(b.dataset.num, b); }; }); $('#nouvelle').onclick = atelier; dit(!P.length ? 'Ici, on gardera tout ce que tu sais raconter. Va vite choisir un chapeau, ou invente !' : 'Voici ton carnet ! ' + (P.length > 1 ? 'Tu sais raconter ' + P.length + ' choses.' : 'Une première chose à raconter !') + (dits ? ' Les petites images montrent à qui.' : ' Touche une page.'), P.length ? 'bravo' : 'content');
  }
  function fiche(id, b) {
    var n = num(id), d = livre.dits[id] || {}, q = N.QUI.filter(function (q) { return d[q[0]]; }), l = n.moi ? n.m : textes(n), t = l.join(' '), F = function () { S.taire(); $('#feuille').hidden = true; $('#feuille').innerHTML = ''; if (b && b.isConnected) b.focus({ preventScroll: true }); };
    var z = feuille('<div class="haut gauche">' + vignette(n) + '<h2>' + insec(echap(n.t)) + '</h2></div>' + (n.im.length > 2 && !n.mot ? '<div class="trois">' + n.im.map(function (i) { return T.image(i); }).join('') + '</div>' : '') + (n.moi && n.moi.d.length ? '<div class="grand">' + dessin(n.moi) + '</div>' : '') + (t ? '<p class="idee cache"' + (n.moi ? '' : ' hidden') + (n.lg ? ' lang="' + n.lg.slice(0, 2) + '"' : '') + '>' + insec(echap(t)) + '</p>' : '') + (q.length ? '<p class="points">' + insec('Raconté ' + q.map(function (y) { return y[3]; }).join(', ') + '.') + '</p>' : ''), n.t);
    pied(z, [bouton('C’est raconté !', 'un', function () { raconter(id); }), n.moi ? null : bouton('Souffle-moi', '', function () { $('.cache').hidden = false; dernier = t; langue = n.lg || ''; S.dire(t, n.lg ? { lg: n.lg } : null); }), n.moi || n.mot ? null : bouton('M’entraîner', '', function () { ouvrir(id); }), n.cite && PC ? bouton('La rejouer', '', function () { PC.ouvrir(id.slice(7)); }) : null, n.moi ? (function () { var s = bouton('Effacer', '', function () { if (!s.dataset.sur) { s.dataset.sur = 1; s.textContent = insec('Effacer pour de bon ?'); return parler('Effacer pour de bon ?'); } livre.miens = livre.miens.filter(function (m) { return m.i !== id; }); delete livre.dits[id]; noter(); carnet(); }); s.id = 'effacer'; return s; })() : null, (function () { var f = bouton('Fermer', '', F); f.id = 'fermer'; return f; })()]);
    parler(n.t + '. ' + (n.moi && t ? t + ' ' : '') + (q.length ? 'Raconté ' + q.map(function (y) { return y[3]; }).join(', ') + '.' : 'À qui vas-tu raconter ça ?'));
  }
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && $('#fermer')) $('#fermer').click(); });

  /* ---------- l'atelier : un mot, deux sens ---------- */
  function atelier() {
    quitter(); ecran('atelier', 'J’invente ma blague', false); adresse('atelier');
    $('#accueil').innerHTML = '<div class="page"><h2>' + insec('Un mot, deux sens') + '</h2><div class="mots">' + N.ATELIER.map(function (a, i) { return '<button type="button" class="mot" data-mot="' + i + '">' + T.image(a[1]) + '<b>' + a[0] + '</b>' + T.image(a[3]) + '</button>'; }).join('') + '</div><button type="button" class="large" id="blanche">' + T.image('crayon') + '<span><b>Une page blanche</b>' + insec('J’écris ou je dessine mon histoire à moi') + '</span></button></div>';
    qsa('[data-mot]').forEach(function (b) { b.onclick = function () { S.bruit('chapeau'); rencontre(+b.dataset.mot); }; }); $('#blanche').onclick = function () { S.bruit('pose'); page(); };
    dit(livre.miens.length >= MIENS_MAX ? 'Ton carnet est plein d’inventions ! Efface une page pour en écrire une autre.' : 'Un même mot, deux choses ! Fais-les se rencontrer : touche un mot.', 'content', livre.miens.length >= MIENS_MAX ? '' : 'Au choix : ' + N.ATELIER.map(function (a) { return a[0]; }).join(', ') + '. Ou une page blanche.');
  }
  function rencontre(i) {
    var a = N.ATELIER[i], il = /^Une/.test(a[2]) ? 'Elle' : 'Il', o = melange([0, 1, 2]); if (livre.miens.length >= MIENS_MAX) return carnet(); quitter(); ecran('rencontre', a[0].charAt(0).toUpperCase() + a[0].slice(1), true); document.body.style.setProperty('--ton', '#d6364f'); etat = { e: 'rencontre', mot: i }; scene(T.trois([a[1], a[3]], 2, 0), a[0]);
    outils.apply(null, o.map(function (c) { var b = ligne(a[1], a[5][c], function () { if (etat.verrou) return; etat.verrou = true; b.classList.add('bon'); scene(T.salle('rit'), 'Le public rit'); S.bruit('rit'); var n = poser({ q: '', a: i, c: c, d: [] }); dit(a[5][c], 'bravo', '', { fin: function () { apres(700, function () { inventee(n); }); } }); }); return b; }).concat([rang(bouton('Ma réplique à moi', '', function () { page(a[2] + ' rencontre ' + a[4] + '. ' + il + ' lui dit : '); }))])).className = 'lignes';
    dit(a[2] + ' rencontre ' + a[4] + '. ' + il + ' lui dit…', 'parle', 'Choisis sa réplique. ' + au(o.map(function (c) { return a[5][c]; })));
  }
  function poser(m) { m.i = 'moi-' + livre.suite++; livre.miens.push(m); noter(); if (!memo.faits.atelier) { memo.faits.atelier = 1; garder(CLE, memo); } return m.i; }
  function inventee(id) { var n = num(id), z = feuille('<div class="haut">' + T.toucan('bravo') + '<h2>' + insec('Elle est à toi !') + '</h2></div>' + (n.moi.d.length ? '<div class="grand">' + dessin(n.moi) + '</div>' : n.im.length ? '<div class="trois">' + n.im.map(function (i) { return T.image(i); }).join('') + '</div>' : '') + (n.m.length ? '<p class="idee">' + insec(echap(n.m.join(' '))) + '</p>' : ''), 'Mon invention'); pied(z, [bouton('Je vais raconter', 'un', function () { raconter(id); }), bouton('Une autre', '', atelier), bouton('Mon carnet', '', carnet)]); parler('Elle est à toi ! ' + (n.m.length ? n.m.join(' ') + ' ' : '') + 'Elle est rangée dans ton carnet.'); etat = { e: 'inventee', id: id }; }
  // une page blanche : une phrase, un dessin, ou les deux
  function page(debut) {
    if (livre.miens.length >= MIENS_MAX) return carnet(); quitter(); ecran('page', 'Ma page', true); etat = { e: 'page' }; var d = [], cours = null, P = $('#scene');
    P.innerHTML = '<svg viewBox="0 0 100 100" id="toile" role="img" aria-label="Ta feuille à dessin"><rect width="100" height="100" fill="#fffdf6"/><g></g></svg>'; var V = $('#toile'), G = V.querySelector('g'), nb = 0;
    function ici(ev) { var r = V.getBoundingClientRect(), k = Math.min(r.width, r.height), a = (ev.clientX - r.left - (r.width - k) / 2) / k * 100, b = (ev.clientY - r.top - (r.height - k) / 2) / k * 100; return [Math.max(0, Math.min(100, Math.round(a))), Math.max(0, Math.min(100, Math.round(b)))]; }
    V.onpointerdown = function (ev) { if (d.length >= 40) return; ev.preventDefault(); try { V.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } var q = ici(ev); cours = q.join(' '); nb = 1; if (cours.length < 3) cours += ' ' + cours; G.innerHTML = traits(d.concat([cours])); };
    V.onpointermove = function (ev) { if (cours === null || nb > 140) return; var q = ici(ev), a = cours.split(' '), n = a.length; if (Math.abs(+a[n - 2] - q[0]) + Math.abs(+a[n - 1] - q[1]) < 2) return; cours += ' ' + q.join(' '); nb++; G.innerHTML = traits(d.concat([cours])); };
    V.onpointerup = V.onpointercancel = function () { if (cours === null) return; d.push(cours); cours = null; etat.traits = d.length; };
    var l = document.createElement('label'); l.className = 'phrase'; l.innerHTML = '<span>' + insec('Mon histoire, si je veux l’écrire') + '</span><textarea id="phrase" maxlength="160" rows="3" autocomplete="off"></textarea>'; var A = l.querySelector('textarea'); A.value = insec(debut ? window.Langues ? Langues.t(debut) : debut : '');
    outils(l, rang(bouton('Je la garde', 'un', function () { var q = A.value.replace(/\s+/g, ' ').trim(); if (!d.length && !q) return dit('Dessine un trait, ou écris un mot !', 'pense'); inventee(poser({ q: q, a: -1, c: 0, d: d })); }), bouton('Reprendre', '', function () { d.pop(); etat.traits = d.length; G.innerHTML = traits(d); }))).className = 'libre';
    dit('Ta page à toi ! Dessine avec ton doigt, ou écris ton histoire.', 'content');
  }

  /* ---------- les phrases célèbres : parcoeur.js, avec les outils d'ici ---------- */
  var PC = window.ParCoeur && window.Phrases && window.Citations ? ParCoeur({ quitter: quitter, ecran: ecran, adresse: adresse, dit: dit, scene: scene, outils: outils, rang: rang, bouton: bouton, ligne: ligne, melange: melange, apres: apres, au: au, niveau: niveau, feuille: feuille, pied: pied, parler: parler, raconter: raconter, faits: function () { return memo.faits; },
    points: function (i, n) { var z = $('#points'), s = '', q; for (q = 0; q < n; q++) s += '<i class="' + (q < i ? 'fait' : q === i ? 'ici' : '') + '"></i>'; z.setAttribute('aria-label', 'Étape ' + (i + 1) + ' sur ' + n); z.innerHTML = s; },
    gagner: function (id) { if (!memo.faits[id]) { memo.faits[id] = 1; garder(CLE, memo); } } }) : null;

  /* ---------- les gestes dans le dessin ---------- */
  var zone = $('#scene'); function geste(g) { if (etat.touche) etat.touche(g ? +g.dataset.p : -1); }
  zone.addEventListener('click', function (ev) { var g = ev.target.closest('[data-p]'); if (g || etat.e === 'silence') geste(g); });
  zone.addEventListener('keydown', function (ev) { var g = ev.target.closest('[data-p]'); if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); geste(g); } });
  function route() { var h = location.hash.slice(1); if (h === 'carnet') carnet(); else if (h === 'atelier') atelier(); else if (N.un(h)) ouvrir(h); else if (grandRecit(h)) redire(h); else if (PC && h === 'phrases') PC.collection(); else if (PC && h === 'vraiment') PC.vraiment(0); else if (PC && phrase(h)) PC.ouvrir(h.slice(7)); else accueil(); }
  window.addEventListener('hashchange', function () { var h = location.hash.slice(1); if (h && (!x || x.id !== h)) route(); });
  window.Raconter = { ouvrir: ouvrir, phrases: PC, accueil: accueil, tirer: tirer, raconter: raconter, conseil: conseil, groupes: groupes, etat: function () { return { ecran: document.body.dataset.ecran, id: x && x.id, tire: etat.tire || '', k: k, n: etapes.length, e: etat.e || '', i: etat.i || 0, phase: etat.phase || '', or: !!etat.or, su: !!etat.su, fini: !!etat.fini, verrou: !!etat.verrou, m: etat.m || '', p: etat.p || 0, traits: etat.traits || 0, faits: memo.faits, dits: livre.dits, miens: livre.miens, fin: !$('#feuille').hidden }; } };
  route();
})();
