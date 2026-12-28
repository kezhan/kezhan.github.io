// Des phrases vraies de vraies personnes, pour réfléchir (outils-jeux/tickets/H1.md). Chacune a sa source ; sans source sûre, on ne la met pas. Les phrases étrangères sont traduites ici.
//   Citations.html(racine) : la suivante pour ce joueur, avec son portrait et une question sans bonne réponse. Pas de points.
//   Citations.proposer(j, jeu) : la même, en petite carte, au sommaire ou sur l'île, après trois missions réussies (joueurs.js) ; jamais pendant un jeu. L'enfant peut la garder.
//     Ou bien, à sa place, la petite histoire du jeu que l'on quitte, avec un lien vers la malle : « jeux » dans ../jeu-origines/histoires.js, où l'on explique comment en ajouter une. Une seule carte à la fois, et jamais deux histoires de suite. L'histoire connue, ses autres portes (../jeu-origines/portes.js) posent leur question aux retours suivants.
//   Citations.montrer(lieu, id) : celles qu'il a gardées (sa page, et l'espace des parents). Gardé dans « joueurs-citations-ID » : { n: la prochaine, g: [celles qu'il garde], h: [les petites histoires déjà montrées], a: 1 si la dernière carte était une histoire }.
window.Citations = (function () {
  'use strict';
  // [visage de ../univers/visages/, qui, où et quand, la phrase, la question, source, nom court, à partir de quel âge]
  var L = [
    ['', 'Laozi', 'dans un très vieux livre chinois, le Tao Te King (un li fait environ un demi-kilomètre)', 'Un voyage de mille lis a commencé par un pas.', 'Quel premier pas peux-tu faire aujourd’hui ?', 'https://fr.wikisource.org/wiki/Tao_Te_King_(Stanislas_Julien)/Chapitre_64', 'laozi', 5],
    ['einstein', 'Albert Einstein', 'dans une lettre, en 1952', 'Je n’ai pas de don particulier. Je suis seulement passionnément curieux.', 'Et toi, qu’est-ce qui te rend curieux ?', 'https://conversational-leadership.net/quotation/passionately-curious/', 'einstein', 5],
    ['newton', 'Isaac Newton', 'dans une lettre à Robert Hooke', 'Si j’ai vu plus loin, c’est en montant sur les épaules de géants.', 'Qui t’a aidé à apprendre quelque chose ?', 'https://en.wikipedia.org/wiki/Standing_on_the_shoulders_of_giants', 'newton', 7],
    ['curie', 'Marie Curie', 'dans les souvenirs de sa vie, en 1923', 'Le chemin du progrès n’est ni rapide ni facile.', 'Qu’as-tu réussi après beaucoup d’essais ?', 'https://history.aip.org/exhibits/curie/brief/06_quotes/quotes_03.html', 'curie', 7],
    ['', 'Confucius', 'dans les Entretiens, écrits en Chine par ses élèves', 'Savoir que l’on sait quand on sait, et savoir que l’on ne sait pas quand on ne sait pas : voilà le savoir.', 'Est-ce facile de dire « je ne sais pas » ?', 'https://www.gutenberg.org/cache/epub/3330/pg3330.html', 'confucius', 9],
    ['', 'Juana Inés de la Cruz', 'savante et poétesse du Mexique, dans une lettre de 1691', 'Je n’étudie pas pour écrire, ni pour enseigner, mais seulement pour voir si, en étudiant, j’ignore un peu moins.', 'Pourquoi apprends-tu, toi ?', 'https://lacolmena.uaemex.mx/article/download/5648/4250/', 'juana', 9],
    ['', 'Louis Pasteur', 'dans un discours, en 1854', 'Le hasard ne favorise que les esprits préparés.', 'As-tu déjà eu de la chance parce que tu t’étais préparé ?', 'https://en.wikiquote.org/wiki/Louis_Pasteur', 'pasteur', 9],
    ['', 'Térence', 'dans une pièce de théâtre, à Rome, il y a plus de 2 000 ans', 'Je suis un homme : rien de ce qui est humain ne m’est étranger.', 'Peux-tu comprendre quelqu’un de très différent de toi ?', 'https://en.wikipedia.org/wiki/Heauton_Timorumenos', 'terence', 9],
    ['ada', 'Ada Lovelace', 'sur une machine à calculer, en 1843', 'La machine tisse des motifs d’algèbre, comme le métier à tisser tisse des fleurs et des feuilles.', 'Les mathématiques peuvent-elles être belles ?', 'https://mathshistory.st-andrews.ac.uk/Biographies/Lovelace/quotations/', 'ada', 7],
    ['galilee', 'Galilée', 'sur le grand livre de l’univers, en 1623', 'Il est écrit en langage mathématique.', 'Où vois-tu des nombres ou des formes dans la nature ?', 'https://www.worldhistory.org/trans/Fr/1-19494/galilee/', 'galilee', 7],
    ['', 'Michel de Montaigne', 'sur le bon professeur, dans les Essais', 'Plutôt la tête bien faite que bien pleine.', 'Vaut-il mieux savoir beaucoup de choses, ou bien réfléchir ?', 'https://hal.univ-reunion.fr/hal-04237278v1/document', 'montaigne', 7],
    ['archimede', 'Archimède', 'd’après Pappus d’Alexandrie, bien plus tard', 'Donne-moi un endroit où me tenir, et je ferai bouger la Terre.', 'Quel outil te rend plus fort ?', 'https://mathshistory.st-andrews.ac.uk/DSB/Archimedes.pdf', 'archimede', 5],
    ['', 'La Fontaine', 'dans la fable « Le Lièvre et la Tortue », en 1668', 'Rien ne sert de courir ; il faut partir à point.', 'T’es-tu déjà dépêché pour rien ?', 'https://fr.vikidia.org/wiki/Le_Li%C3%A8vre_et_la_Tortue', 'fontaine', 3],
    ['maathai', 'Wangari Maathai', 'au Kenya, en racontant l’histoire d’un colibri qui verse des gouttes d’eau sur un feu de forêt', 'Je serai un colibri. Je ferai de mon mieux.', 'Quelle petite chose peux-tu faire, toi ?', 'https://www.greenbeltmovement.org/be-a-hummingbird/', 'maathai', 3],
    ['', 'Emily Dickinson', 'dans un poème écrit aux États-Unis, il y a plus de 150 ans', 'L’espoir est cette chose qui a des plumes.', 'Si l’espoir était un animal, lequel choisirais-tu ?', 'https://www.poetryfoundation.org/poems/42889/hope-is-the-thing-with-feathers-314', 'dickinson', 5],
    ['', 'Nelson Mandela', 'dans le livre de sa vie, écrit en Afrique du Sud, en 1994', 'J’ai appris que le courage n’est pas l’absence de peur, mais la capacité de la vaincre.', 'As-tu déjà fait quelque chose en ayant peur ?', 'https://www.mentalfloss.com/article/502551/15-nelson-mandelas-most-inspiring-quotes', 'mandela', 5],
    ['', 'Amadou Hampâté Bâ', 'écrivain du Mali, à propos des histoires qui se transmettent en parlant, en 1966', 'En Afrique, chaque fois qu’un vieillard traditionaliste meurt, c’est une bibliothèque inexploitée qui brûle.', 'Que pourrais-tu demander à la personne la plus âgée que tu connais ?', 'https://www.seneplus.com/index%2Ephp/article/la-course-contre-le-temps-dhampate-ba', 'hampateba', 7],
    ['', 'Rabindranath Tagore', 'dans un poème écrit en Inde, sur le pays dont il rêve', 'Là où l’esprit est sans crainte, là où le savoir est libre.', 'À quoi ressemble le pays dont tu rêves ?', 'https://www.poetryfoundation.org/poems/45668/gitanjali-35', 'tagore', 7],
    ['', 'La Fontaine', 'dans la fable où un petit rat délivre un lion, en 1668', 'On a souvent besoin d’un plus petit que soi.', 'Quand as-tu aidé quelqu’un de plus grand que toi ?', 'https://fr.vikidia.org/wiki/Le_Lion_et_le_Rat', 'rat', 3],
    ['', 'Lucy Maud Montgomery', 'au Canada, dans l’histoire d’Anne, une petite fille aux cheveux roux, en 1908', 'N’est-ce pas agréable de se dire que demain est un jour tout neuf, sans aucune erreur dedans ?', 'Qu’aimerais-tu recommencer demain ?', 'https://www.gutenberg.org/ebooks/45', 'montgomery', 3],
    ['', 'Louisa May Alcott', 'aux États-Unis, dans l’histoire de quatre sœurs, « Les Quatre Filles du docteur March »', 'Je n’ai pas peur des tempêtes, car j’apprends à mener mon bateau.', 'Qu’est-ce qui te faisait peur, et ne te fait plus peur ?', 'https://www.gutenberg.org/ebooks/514', 'alcott', 3],
    ['', 'Khalil Gibran', 'poète né au Liban, dans « Le Prophète », en 1923', 'C’est quand tu donnes de toi-même que tu donnes vraiment.', 'Que peut-on offrir sans rien acheter ?', 'https://www.gutenberg.org/ebooks/58585', 'gibran', 5],
    ['', 'Lewis Carroll', 'dans « Alice au pays des merveilles », en 1865', 'Inutile de revenir à hier : j’étais alors quelqu’un d’autre.', 'Es-tu la même personne qu’hier ? Et qu’il y a un an ?', 'https://www.gutenberg.org/ebooks/11', 'carroll', 5],
    ['', 'Helen Keller', 'elle ne voyait pas et n’entendait pas ; elle raconte le jour où elle a compris les mots, dans un livre de 1903', 'Chaque chose avait un nom, et chaque nom faisait naître une nouvelle pensée.', 'Peut-on penser à une chose qui n’a pas de nom ?', 'https://www.gutenberg.org/ebooks/2397', 'keller', 5],
    ['', 'La Fontaine', 'à la fin de la fable « Le Lion et le Rat », en 1668', 'Patience et longueur de temps font plus que force ni que rage.', 'As-tu déjà réussi en y allant doucement ?', 'https://fr.vikidia.org/wiki/Le_Lion_et_le_Rat', 'patience', 5],
    ['', 'Khalil Gibran', 'sur l’amitié, dans « Le Prophète », en 1923', 'Dans la rosée des petites choses, le cœur trouve son matin.', 'Quelle petite chose t’a fait plaisir aujourd’hui ?', 'https://www.gutenberg.org/ebooks/58585', 'rosee', 7],
    ['', 'Al-Kindi', 'philosophe de langue arabe, à Bagdad, il y a plus de 1 100 ans', 'Nous ne devons pas avoir honte d’admirer la vérité, ni de l’apprendre, d’où qu’elle vienne.', 'As-tu appris une chose vraie de quelqu’un que tu n’attendais pas ?', 'https://plato.stanford.edu/entries/al-kindi/', 'alkindi', 9],
    ['', 'Mary Wollstonecraft', 'en Angleterre, pour que les filles apprennent autant que les garçons, en 1792', 'Je ne souhaite pas qu’elles aient du pouvoir sur les hommes, mais sur elles-mêmes.', 'Que veut dire « avoir du pouvoir sur soi-même » ?', 'https://www.gutenberg.org/ebooks/3420', 'wollstonecraft', 9]
  ];
  var ICI = (document.currentScript ? document.currentScript.src : '').replace(/citations\.js.*$/, '') || '../joueurs/', SON = '<svg viewBox="0 0 24 24" width="26" height="26" aria-hidden="true"><path d="M3.500 9.500h3.600L12 5.400v13.200l-4.900-4.100H3.500z" fill="currentColor"/><path d="M15.500 9a4.200 4.200 0 0 1 0 6M18 6.500a7.800 7.800 0 0 1 0 11" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linecap="round"/></svg>';
  function qui() { return window.Joueurs && (Joueurs.courant ? Joueurs.courant() : Joueurs.actif()); }
  function lire(id) { var o = {}; try { o = JSON.parse(localStorage.getItem('joueurs-citations-' + id)) || {}; } catch (e) { /* illisible */ } return { n: Math.max(0, Math.floor(+o.n)) || 0, g: (Array.isArray(o.g) ? o.g : []).filter(function (k, i, t) { return t.indexOf(k) === i && L.some(function (c) { return c[6] === k; }); }), h: (Array.isArray(o.h) ? o.h : []).filter(function (k, i, t) { return typeof k === 'string' && t.indexOf(k) === i; }), a: o.a === 1 ? 1 : 0, y: (Array.isArray(o.y) ? o.y : []).filter(function (k) { return typeof k === 'string'; }), d: o.d === 'h' ? 'h' : '', r: rappels(o.r) }; }
  // « Tu t'en souviens ? » : une histoire ou une année dont on a lu la réponse revient après 2, 7, 21 puis 60 jours (pedagogies.html, « Revenir plus tard »). r = { 'h:id' ou 'y:id': [marche, jour] }
  var ATTENTE = [2, 7, 21, 60];
  function jour() { var d = new Date(); return Math.floor(Date.UTC(d.getFullYear(), d.getMonth(), d.getDate()) / 864e5); }
  function rappels(r) { var s = {}; if (r && typeof r === 'object') Object.keys(r).forEach(function (k) { var v = r[k]; if (/^[hy]:/.test(k) && Array.isArray(v) && ATTENTE[v[0]] && v[1] > 0) s[k] = [v[0], +v[1]]; }); return s; }
  function noter(j, H, su) {      // su : null (première lecture), vrai ou faux
    var o = lire(j.id), k = (H.href ? 'y:' : 'h:') + H.id, m = su ? (o.r[k] ? o.r[k][0] : 0) + 1 : 0; if (m < ATTENTE.length) o.r[k] = [m, jour() + ATTENTE[m]]; else delete o.r[k]; ecrire(j.id, o);
  }
  function rappel(j) {
    var o = lire(j.id), n = jour(), k, x; if (o.a) return null; k = Object.keys(o.r).filter(function (q) { return o.r[q][1] <= n; }).sort(function (a, b) { return o.r[a][1] - o.r[b][1]; }); for (var i = 0; i < k.length; i++) { x = k[i][0] === 'y' ? window.Annees && Annees.un(k[i].slice(2)) : window.Petites && Petites.un(k[i].slice(2)) || window.Portes && Portes.carte(k[i].slice(2)); if (x) return k[i][0] === 'y' ? Annees.carte(x) : x; } return null;
  }
  // la petite histoire du jeu que l'on quitte (jeu-origines/histoires.js) : de son niveau, pas encore lue ici ni trouvée dans le jeu, et jamais deux fois de suite à la place d'une phrase
  function petite(j, jeu) {
    var P = window.Petites, o = lire(j.id), faits = {}; if (!P || !jeu || o.a) return null; try { faits = (JSON.parse(localStorage.getItem('origines-v1')) || {}).faits || {}; } catch (e) { /* illisible */ }
    return P.pour(jeu).filter(function (h) { return h.niv <= Math.max(3, +j.age) && o.h.indexOf(h.id) < 0 && faits[h.id] !== 1; })[0] || porte(j, o, P.pour(jeu), faits);
  }
  // puis, l'histoire connue, une question d'une de ses autres portes (jeu-origines/portes.js) : un cran plus loin à chaque retour, et toujours une seule carte
  function porte(j, o, l, faits) {
    var Q = window.Portes, vues = {}, i, k; if (!Q) return null; try { vues = (JSON.parse(localStorage.getItem('origines-v1-journal')) || {}).portes || {}; } catch (e) { /* illisible */ }
    for (i = 0; i < l.length; i++) if (l[i].niv <= Math.max(3, +j.age) && (o.h.indexOf(l[i].id) >= 0 || faits[l[i].id] === 1)) { k = Q.cles(l[i].id).filter(function (q) { return o.h.indexOf(q) < 0 && (!Array.isArray(vues[l[i].id]) || vues[l[i].id].indexOf(q.split('.')[1]) < 0); })[0]; if (k) return Q.carte(k); } return null;
  }
  // une question d'année (jeu-frise/liste-annees.js) : à tour de rôle avec les petites histoires, et jamais avant une première phrase
  function annee(j) {
    var A = window.Annees, o = lire(j.id), x; if (!A || !window.Petites || o.a || !o.n) return null; x = A.liste.filter(function (y) { return y.niv <= Math.max(5, +j.age) && o.y.indexOf(y.id) < 0; })[0]; return x ? A.carte(x) : null;
  }
  function ecrire(id, o) { try { localStorage.setItem('joueurs-citations-' + id, JSON.stringify(o)); return true; } catch (e) { return false; } }
  function suivante() {
    var j = qui(), l = L.filter(function (c) { return !j || c[7] <= Math.max(3, +j.age); }), o; if (!j) return l[Math.floor(Math.random() * l.length)];
    o = lire(j.id); var c = l[o.n % l.length]; o.n = (o.n + 1) % l.length; ecrire(j.id, o); return c;
  }
  function el(t, x, c) { var e = document.createElement(t); if (x) e.textContent = x; if (c) e.className = c; return e; }
  function propre(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function html(racine) {
    var c = suivante();
    return '<figure class="citation">' + (c[0] ? '<img src="' + (racine || '../') + 'univers/visages/' + c[0] + '.webp" alt="" width="72" height="72">' : '') + '<div><blockquote>« ' + c[3] + ' »</blockquote><figcaption><b>' + c[1] + '</b>, ' + c[2] + ' · <a href="' + c[5] + '" target="_blank" rel="noopener">source</a></figcaption><p>' + c[4] + '</p></div></figure>';
  }
  function taire() { try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
  function dire(c) { parler(c[1] + ', ' + c[2] + '. ' + c[3] + ' … ' + c[4]); }
  function parler(t) { try { taire(); var u = new SpeechSynthesisUtterance(t), v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.lang = 'fr-FR'; u.rate = 0.92; if (v[0]) u.voice = v[0]; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ } }
  // une seule carte à la fois : une phrase pour réfléchir, ou la petite histoire du jeu que l'on quitte
  function proposer(j, jeu) {
    if (!j || document.getElementById('citation-carte')) return; var o = lire(j.id), Y = annee(j), H = petite(j, jeu), R = rappel(j); if (Y && (!H || o.d === 'h')) H = Y; if (R) H = R; else if (H) { o[H.href ? 'y' : 'h'].push(H.id); o.d = H.href ? '' : 'h'; } o.a = H ? 1 : 0; ecrire(j.id, o); var c = H ? [] : suivante(), h = el('div'), avant = document.activeElement, r, garde = !H && lire(j.id).g.indexOf(c[6]) >= 0; h.id = 'citation-carte'; h.style.cssText = 'position:fixed;left:0;right:0;bottom:0;z-index:2147482000;pointer-events:none'; r = h.attachShadow ? h.attachShadow({ mode: 'open' }) : h;
    r.innerHTML = '<style>*{box-sizing:border-box;margin:0;font-family:"Baloo 2",Nunito,system-ui,sans-serif}.c{pointer-events:auto;width:min(640px,calc(100vw - 20px));max-height:calc(100dvh - 20px);overflow:auto;margin:0 auto max(10px,env(safe-area-inset-bottom));padding:16px 20px;border:3px solid #1d2340;border-radius:28px;background:#fff8ec;color:#1d2340;box-shadow:0 12px 34px rgba(29,35,64,.35);display:grid;grid-template-columns:auto 1fr;gap:4px 16px;animation:m .4s ease-out}img{width:84px;height:84px;border-radius:50%;border:3px solid #1d2340}'
      + '.t{min-width:0;grid-column:2}.seul .t{grid-column:1/-1}blockquote{font-size:24px;font-weight:800;line-height:1.18}.d{font-size:16px;font-weight:600;line-height:1.25;margin-top:4px}.q{grid-column:1/-1;margin-top:8px;padding:10px 14px;border-radius:18px;background:#ffe7ab;font-size:20px;font-weight:800;line-height:1.2}.b{grid-column:1/-1;display:flex;flex-wrap:wrap;gap:10px;margin-top:10px}[hidden]{display:none!important}.pie{width:84px}.pie svg{display:block;width:100%}a{text-decoration:none;flex:1;background:#ffe08a!important}button,a{min-height:50px;padding:0 18px;border:3px solid #1d2340;border-radius:20px;background:#fff;color:inherit;font-size:19px;font-weight:800;cursor:pointer;white-space:nowrap;display:inline-flex;align-items:center;justify-content:center}@media(max-width:420px){button,a{padding:0 12px;font-size:18px}}.g{flex:1;background:#ffe08a}.g[aria-pressed=true]{background:#bfe5c8}.e{padding:0;width:54px}button:focus-visible,a:focus-visible{outline:4px solid #2f8fd0;outline-offset:2px}@keyframes m{from{transform:translateY(60px);opacity:0}}@media(max-height:430px){.c{padding:10px 14px}img{width:56px;height:56px}blockquote{font-size:19px}.q{font-size:17px;padding:6px 12px;margin-top:4px}.b{margin-top:6px}}@media(prefers-reduced-motion:reduce){.c{animation:none}}</style>'
      + '<div class="c" role="dialog" aria-label="Une phrase pour réfléchir"><div class="t"><blockquote></blockquote><p class="d"></p></div><p class="q"></p><div class="b"><button type="button" class="e" aria-label="Écouter">' + SON + '</button><button type="button" class="g"></button><button type="button" class="f">Fermer</button></div></div>';
    var q = function (s) { return r.querySelector(s); }, bg = q('.g'); if (c[0]) { var im = el('img'); im.alt = ''; im.src = ICI + '../univers/visages/' + c[0] + '.webp'; q('.c').insertBefore(im, q('.t')); } else q('.c').className += ' seul';
    if (H) return raconter();
    q('blockquote').textContent = propre('« ' + c[3] + ' »'); q('.d').textContent = propre(c[1] + ', ' + c[2]); q('.q').textContent = propre(c[4]);
    function etat() { bg.textContent = garde ? 'Gardée !' : 'Je la garde'; bg.setAttribute('aria-pressed', String(garde)); } etat();
    bg.onclick = function () { var o = lire(j.id); garde = !garde; o.g = o.g.filter(function (k) { return k !== c[6]; }); if (garde) o.g.unshift(c[6]); ecrire(j.id, o); etat(); };
    q('.e').hidden = !window.speechSynthesis; q('.e').onclick = function () { dire(c); }; q('.f').onclick = fermer;
    // l'étonnement d'abord ; la réponse vient si on la demande, ou se cherche dans le jeu
    function raconter() {
      var C = q('.c'), m = el('div', '', 'pie'), a = el('a', propre('Je cherche !')), t = (R ? 'Tu t’en souviens ? ' : '') + H.etonne; C.setAttribute('aria-label', R ? 'Tu t’en souviens ?' : H.href ? 'Une année à deviner' : 'Une petite histoire'); C.className = 'c'; m.innerHTML = Petites.pie('cherche'); C.insertBefore(m, q('.t')); q('blockquote').textContent = propre(H.etonne); q('.d').textContent = R ? propre('Tu t’en souviens ? Dis-le tout haut, puis regarde.') : ''; q('.d').hidden = !R; q('.q').hidden = true;
      a.href = ICI + (H.href || H.vers || '../jeu-origines/#' + H.id); bg.parentNode.insertBefore(a, bg); bg.textContent = R ? 'Je regarde' : 'Dis-moi !'; a.hidden = !!R; bg.onclick = function () { t = H.c + (H.doute ? ' ' + H.doute : ''); q('.q').textContent = propre(t); q('.q').hidden = false; q('.d').hidden = true; bg.remove(); parler(t); if (!R) { noter(j, H, null); a.textContent = propre('Et derrière ?'); a.focus(); return; }
        a.remove(); [['Je le savais', true], ['Pas encore', false]].forEach(function (z, i) { var b = el('button', z[0], 'g'); b.type = 'button'; b.onclick = function () { noter(j, H, z[1]); fermer(); }; q('.b').insertBefore(b, q('.f')); if (!i) b.focus(); }); q('.f').remove(); };
      q('.e').hidden = !window.speechSynthesis; q('.e').onclick = function () { parler(t); }; q('.f').onclick = fermer; document.body.appendChild(h); if (+j.age <= 6) parler(t); return H;
    }
    function fermer() { taire(); document.removeEventListener('keydown', touche); h.remove(); if (avant && avant.focus) avant.focus(); } function touche(e) { if (e.key === 'Escape') fermer(); } document.addEventListener('keydown', touche); window.addEventListener('pagehide', taire);
    document.body.appendChild(h); if (+j.age <= 6) dire(c); return c;
  }
  function montrer(lieu, id) {      // rend le nombre de phrases gardées
    var g = lire(id).g; lieu.textContent = ''; g.forEach(function (k) {
      var c = L.filter(function (x) { return x[6] === k; })[0], d = el('div', '', 'phrase'), t = el('div'), b = el('button'), a = el('a', 'source'), p = el('p', c[1] + ', ' + c[2] + ' · ', 'note'); b.type = 'button'; b.innerHTML = SON; b.setAttribute('aria-label', 'Écouter la phrase de ' + c[1]); b.onclick = function () { dire(c); };
      a.href = c[5]; a.target = '_blank'; a.rel = 'noopener'; p.appendChild(a); t.appendChild(el('b', propre('« ' + c[3] + ' »'))); t.appendChild(p); t.appendChild(el('p', propre(c[4]))); d.appendChild(b); d.appendChild(t); lieu.appendChild(d); }); return g.length;
  }
  return { liste: L, suivante: suivante, html: html, proposer: proposer, montrer: montrer, gardees: function (id) { return lire(id).g; } };
})();
