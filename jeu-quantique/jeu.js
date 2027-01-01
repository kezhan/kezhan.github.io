/* The quantum café: a menu of nine tables. At each one: listen, bet croissants, pull the levers, see, understand. Nothing is locked, a lost bet is part of the game.
 * Kept: « quantique-v1 » (the experiments one has seen) and « quantique-journal » (croissants). Words: plats.js ; drawings: scenes.js ; numbers: physique.js. */
(function () {
  'use strict';
  var $ = function (i) { return document.getElementById(i); }, PLATS = window.PLATS, SCENES = window.SCENES, CHAT = window.MOTS_DU_CHAT, Son = window.Son, SALLE = window.SALLE || { cle: 'quantique', un: 'croissant', des: 'croissants' }, FAITS = SALLE.cle + '-v1', JOURNAL = SALLE.cle + '-journal';      // another room (jeu-argent/salle.js) brings its own keys, money, host and signs
  function lire(k) { try { return JSON.parse(localStorage.getItem(k)) || {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var vus = lire(FAITS), J = lire(JOURNAL), calme = window.matchMedia('(prefers-reduced-motion: reduce)').matches, jouer = null, dernier = ''; if (typeof J.n !== 'number') J.n = 10;
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', SALLE.matiere || 'sciences');      // the common style: letters, sizes and paper follow the age
  function hasard(l) { return l[Math.floor(Math.random() * l.length)]; }
  function el(t, c, x) { var e = document.createElement(t); if (c) e.className = c; if (x !== undefined) e.textContent = x; if (t === 'button') e.type = 'button'; return e; }

  /* the cat: one eye asleep, one eye open */
  var CHATTE = '<svg viewBox="0 0 200 190" aria-hidden="true"><path d="M158 150c30-6 34-44 18-56-8-6-16 2-10 10 8 12 0 26-16 30z" fill="#2a2f55"/><path d="M46 190c-2-46 18-74 54-74s56 28 54 74z" fill="#343a66"/><path d="M76 190c0-30 8-52 24-52s24 22 24 52z" fill="#fdf3dc"/><path d="M42 26c12 2 26 12 34 22 14-5 34-5 48 0 8-10 22-20 34-22 4 0 6 2 6 6 1 16-2 32-6 42 4 8 6 16 6 24 0 28-28 42-64 42S36 126 36 98c0-8 2-16 6-24-4-10-7-26-6-42 0-4 2-6 6-6z" fill="#343a66"/><path d="M48 38c7 3 14 9 19 15-7 4-13 9-17 15-2-9-3-20-2-30zM152 38c-7 3-14 9-19 15 7 4 13 9 17 15 2-9 3-20 2-30z" fill="#ff8fb1"/><path d="M100 98c14 0 34 6 34 20 0 12-16 18-34 18s-34-6-34-18c0-14 20-20 34-20z" fill="#fdf3dc"/><path class="dort" d="M58 88c6 7 18 7 24 0" fill="none" stroke="#0f1530" stroke-width="5" stroke-linecap="round"/><g class="veille"><ellipse cx="130" cy="86" rx="13" ry="12" fill="#ffd75e"/><ellipse class="pupille" cx="130" cy="86" rx="4" ry="10" fill="#0f1530"/><circle cx="133" cy="81" r="2.600" fill="#fff"/></g><path d="M93 103h14l-7 8z" fill="#e0637f"/><path d="M100 111c0 8-14 9-16 3M100 111c0 8 14 9 16 3" fill="none" stroke="#0f1530" stroke-width="3.500" stroke-linecap="round"/><path d="M62 112l-30-5M62 119l-29 5M138 112l30-5M138 119l29 5" stroke="#aab4e0" stroke-width="2.500" stroke-linecap="round"/><path d="M100 146l-22-11v23zM100 146l22-11v23z" fill="#e4455f"/><circle cx="100" cy="146" r="6" fill="#ffc94d"/></svg>';
  document.querySelectorAll('.chat').forEach(function (c) { c.innerHTML = SALLE.bete || CHATTE; });

  /* the nine little signs of the menu */
  var ICONES = {
    grains: '<path d="M10 8v18M10 38v18M10 30v4" stroke="#8fa2dc" stroke-width="5"/><path d="M28 10v44M38 6v52M48 10v44" stroke="#6fd3ff" stroke-width="5" stroke-dasharray="1 8"/>', oeil: '<path d="M6 32c8-13 17-18 26-18s18 5 26 18c-8 13-17 18-26 18S14 45 6 32z" fill="#fdf3dc"/><circle cx="32" cy="32" r="11" fill="#ff8fb1"/><circle cx="32" cy="32" r="5" fill="#0f1530"/>', lunettes: '<circle cx="18" cy="34" r="12" fill="#34427f" stroke="#6fd3ff" stroke-width="4"/><circle cx="46" cy="34" r="12" fill="#34427f" stroke="#ffc94d" stroke-width="4"/><path d="M30 32c1-2 3-2 4 0M14 28v12M22 28v12M38 34h16M40 40h12M40 28h12" stroke="#fdf3dc" stroke-width="2.500"/>',
    mur: '<rect x="25" y="6" width="14" height="52" rx="3" fill="#c2704a"/><path d="M25 19h14M25 32h14M25 45h14" stroke="#7d3f25" stroke-width="2.500"/><path d="M4 32h16M44 32h9" stroke="#6fd3ff" stroke-width="4" stroke-dasharray="3 6"/><circle cx="56" cy="32" r="5" fill="#ffc94d"/>', souffle: '<path d="M14 34c-4-16 6-25 18-25s22 9 18 25z" fill="#f3c479"/><path d="M14 34h36l-4 22H18z" fill="#fdf3dc"/><path d="M22 38l2 14M32 38v14M42 38l-2 14" stroke="#c9b98f" stroke-width="2.500"/>', serveurs: '<circle cx="17" cy="20" r="9" fill="#a9714b"/><circle cx="47" cy="20" r="9" fill="#e8b48c"/><path d="M5 54c0-14 5-21 12-21s12 7 12 21z" fill="#2f7fb5"/><path d="M35 54c0-14 5-21 12-21s12 7 12 21z" fill="#7a4fb0"/><path d="M17 44q15-10 30 0" stroke="#ff8fb1" stroke-width="3" stroke-dasharray="3 5"/>',
    secret: '<rect x="8" y="15" width="48" height="34" rx="5" fill="#fdf3dc"/><path d="M8 19l24 17 24-17" stroke="#c9b98f" stroke-width="3.500"/><circle cx="32" cy="38" r="9" fill="#e4455f"/><path d="M29 38l3 3 4-6" stroke="#fff" stroke-width="2.500"/>', fente: '<path d="M30 6v20M30 38v20" stroke="#8fa2dc" stroke-width="6"/><path d="M4 32h24" stroke="#ffc94d" stroke-width="5"/><path d="M34 32L58 10v44z" fill="#ffc94d" opacity=".75"/>', loupe: '<circle cx="27" cy="26" r="17" fill="#34427f" stroke="#fdf3dc" stroke-width="5"/><path d="M40 39l15 16" stroke="#fdf3dc" stroke-width="7"/><path d="M21 21c1-6 12-6 12 1 0 5-6 4-6 9M27 36h.01" stroke="#ffc94d" stroke-width="4"/>'
  };
  Object.keys(SALLE.icones || {}).forEach(function (k) { ICONES[k] = SALLE.icones[k]; });
  function pieces(n) { return n + ' ' + (n > 1 ? SALLE.des : SALLE.un); }
  function icone(n) { return '<svg viewBox="0 0 64 64" fill="none" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">' + ICONES[n] + '</svg>'; }

  function compte(d) { J.n = Math.max(0, J.n + (d || 0)); garder(JOURNAL, J); var c = $('croissants'); c.lastElementChild.textContent = J.n; c.setAttribute('aria-label', J.n + ' ' + SALLE.des); if (d) { c.classList.remove('bouge'); void c.offsetWidth; c.classList.add('bouge'); } }
  function parle(t, puis) { dernier = puis ? t + ' ' + puis : t; $('dit').textContent = t; Son.dire(dernier); }      // puis : ce qui est écrit plus bas, dit avec

  function accueil() {
    jouer = null; $('table').hidden = true; $('accueil').hidden = false; $('carteBouton').hidden = true; $('retour').hidden = false; $('titre').textContent = ''; dernier = hasard(CHAT.accueil); $('mot').textContent = dernier; Son.dire(dernier); if (location.hash) history.replaceState(null, '', location.pathname + location.search); window.scrollTo(0, 0);
    var l = $('plats'); l.textContent = ''; PLATS.forEach(function (p) { var li = el('li'), b = el('button', 'plat' + (vus[p.id] ? ' vu' : '')); b.innerHTML = icone(p.icone) + '<span></span>' + (vus[p.id] ? '<svg class="coche" viewBox="0 0 24 24" aria-hidden="true"><circle cx="12" cy="12" r="11" fill="#ffc94d"/><path d="M6.500 12.500l4 4 7-8" fill="none" stroke="#1b2145" stroke-width="3"/></svg>' : ''); b.querySelector('span').textContent = p.nom; b.onclick = function () { Son.bruit('pose'); table(p); }; li.appendChild(b); l.appendChild(li); });
  }
  function boutons(l) { var d = el('div', 'cote-a-cote'); l.forEach(function (b) { var e = el('button', 'c-bouton gros' + (b[2] ? ' second pale' : ''), b[0]); e.onclick = b[1]; d.appendChild(e); }); return d; }
  function suivant(p) { var i = PLATS.indexOf(p), k, q; for (k = 1; k < PLATS.length; k++) { q = PLATS[(i + k) % PLATS.length]; if (!vus[q.id]) return q; } return PLATS[(i + 1) % PLATS.length]; }
  function table(p) {
    $('accueil').hidden = true; $('table').hidden = false; $('retour').hidden = true; $('carteBouton').hidden = false; $('titre').textContent = p.nom; history.replaceState(null, '', '#' + p.id); window.scrollTo(0, 0);
    var s = $('suite'); s.textContent = ''; $('cote').scrollTop = 0; $('scene').classList.toggle('plein', !!p.vraiFaux); var ph = $('scene').querySelector('.defile'); if (ph) ph.remove(); if (p.vraiFaux) { $('dit').textContent = p.dit; jouer = null; return arnaques(p); } parle(p.dit, p.question);
    jouer = { p: p, sc: SCENES[p.id], S: null, etape: 'pari' }; jouer.S = jouer.sc.etat(); jouer.S.reste = 0; taille();
    if (J.n < 1) { compte(3); parle(CHAT.sec + ' ' + p.dit, p.question); }
    var choix = null, mise = 1, L = [], M = [], ok; s.appendChild(el('p', 'question', p.question));
    [0, 1, 2].sort(function () { return Math.random() - 0.5; }).forEach(function (i) { var c = p.choix[i], b = el('button', 'choix', c); b.setAttribute('aria-pressed', 'false'); b.onclick = function () { choix = i; L.forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); ok.hidden = false; m.hidden = false; Son.bruit('pose'); }; L.push(b); s.appendChild(b); });
    var m = el('div', 'mises'); m.hidden = true; [[1, 'je devine'], [2, 'je crois'], [3, 'j’en suis sûr']].forEach(function (x) { var b = el('button', ''); b.append(el('b', '', String(x[0])), el('small', '', x[1])); b.disabled = x[0] > J.n; b.setAttribute('aria-pressed', x[0] === 1); b.onclick = function () { mise = x[0]; M.forEach(function (y) { y.setAttribute('aria-pressed', y === b); }); Son.bruit('pose'); }; M.push(b); m.appendChild(b); }); s.appendChild(m);
    ok = boutons([['Je parie, on regarde', function () { experience(choix, mise); }]]); ok.hidden = true; s.appendChild(ok);
  }
  function leviers(S) {
    var B = el('div'); B.id = 'leviers'; return { boite: B, bruit: Son.bruit,
      bouton: function (t, f, fort) { var b = el('button', 'c-bouton gros' + (fort ? '' : ' second pale'), t); b.onclick = f; B.appendChild(b); return b; },
      glisse: function (t, a, z, v, f, dit) { var l = el('label', 'glisse'), i = el('input'), o = el('output'); i.type = 'range'; i.min = a; i.max = z; i.value = v; o.textContent = dit(v); i.oninput = function () { o.textContent = dit(+i.value); f(+i.value); }; l.append(el('span', '', t), o, i); B.appendChild(l); return { get disabled() { return i.disabled; }, set disabled(x) { i.disabled = x; l.classList.toggle('eteint', x); } }; },
      interrupteur: function (t, v, f) { var b = el('button', 'inter'); b.append(el('i'), el('span', '', t)); b.setAttribute('aria-pressed', v); b.onclick = function () { v = !v; b.setAttribute('aria-pressed', v); f(v); }; B.appendChild(b); return b; } };
  }
  function experience(choix, mise) {
    var p = jouer.p, s = $('suite'), L; jouer.etape = 'essai'; jouer.choix = choix; jouer.mise = mise; jouer.S = jouer.sc.etat(); L = leviers(); s.textContent = ''; jouer.sc.leviers(jouer.S, L); jouer.boite = L.boite; parle(p.faire); s.appendChild(L.boite); var r = el('p', '', 'Ton pari : ' + p.choix[choix]); r.id = 'pari'; s.appendChild(r); $('cote').scrollTop = 0; if (window.innerWidth < 860) window.scrollTo({ top: 0, behavior: calme ? 'auto' : 'smooth' });
  }
  function verdict() {
    var p = jouer.p, s = $('suite'), juste = jouer.choix === p.juste, v = el('div', 'verdict' + (juste ? '' : ' non')); jouer.etape = 'vu'; compte(juste ? jouer.mise * 2 : -jouer.mise); Son.bruit(juste ? 'bravo' : 'ploc'); var q = $('pari'); if (q) q.remove();
    parle(p.vu); v.append(el('b', '', hasard(juste ? CHAT.gagne : CHAT.perd)), el('span', '', juste ? '+ ' + pieces(jouer.mise * 2) : '− ' + pieces(jouer.mise)));
    var k = el('div', 'savoir'); [['Pourquoi ?', p.pourquoi], ['C’est solide ?', p.solide], ['À quoi ça sert', p.sert], ['Chez toi', p.maison], ['Pour les curieux', p.formule]].forEach(function (x) { if (!x[1]) return; var d = el('div'); d.append(el('b', '', x[0]), el('p', '', x[1])); k.appendChild(d); });
    var n = suivant(p); s.insertBefore(v, s.firstChild); s.insertBefore(k, v.nextSibling); s.appendChild(boutons([[n.nom, function () { table(n); }], ['La carte', accueil, true]])); $('cote').scrollTop = 0; if (!vus[p.id]) { vus[p.id] = 1; garder(FAITS, vus); }
  }
  function arnaques(p) {
    var i = 0, bon = 0, s = $('suite'), D = el('div', 'defile'), ph = el('div', 'phrase'), pts = el('div', 'points'); p.vraiFaux.forEach(function () { pts.appendChild(el('i')); }); D.append(ph, pts); $('scene').appendChild(D);
    function pose() { var x = p.vraiFaux[i]; s.textContent = ''; ph.textContent = x[0]; dernier = i ? x[0] : p.dit + ' ' + x[0]; Son.dire(dernier); dernier = x[0]; var b = boutons([[SALLE.vrai || 'C’est vrai', function () { repond(true); }, true], [SALLE.faux || 'On me fait les poches', function () { repond(false); }, true]]); s.appendChild(b); }
    function repond(r) { var x = p.vraiFaux[i], ok = r === x[1]; if (ok) bon++; pts.children[i].className = ok ? 'juste' : 'faux'; Son.bruit(ok ? 'bravo' : 'ploc'); parle(x[2]); i++; s.textContent = ''; s.appendChild(boutons([[i < p.vraiFaux.length ? 'La suivante' : 'L’addition', i < p.vraiFaux.length ? pose : fin]])); }
    function fin() { ph.textContent = bon + ' sur ' + p.vraiFaux.length; compte(bon); parle(p.fin); if (bon >= 6 && !vus[p.id]) { vus[p.id] = 1; garder(FAITS, vus); } s.textContent = ''; s.appendChild(el('p', 'faire', '+ ' + pieces(bon))); s.appendChild(boutons([['La carte', accueil], ['Encore une fois', function () { table(p); }, true]])); }
    pose();
  }

  /* the drawing: one loop, asleep when the page is hidden or no table is open */
  var cv = $('toile'), c = cv.getContext('2d'), w = 1, h = 1, avant = 0, temps = 0;
  function taille() { var r = $('scene').getBoundingClientRect(), d = Math.min(2, window.devicePixelRatio || 1); w = Math.max(1, r.width - 5); h = Math.max(1, r.height - 5); if (cv.width !== Math.round(w * d) || cv.height !== Math.round(h * d)) { cv.width = Math.round(w * d); cv.height = Math.round(h * d); } c.setTransform(d, 0, 0, d, 0, 0); }
  function vivre(dt) { temps += calme ? dt * 0.2 : dt; if (jouer && jouer.etape !== 'pari') { jouer.sc.temps(jouer.S, dt); if (jouer.etape === 'essai' && jouer.sc.vu(jouer.S)) { jouer.att = (jouer.att || 0) + dt; if (jouer.att > 1.1) verdict(); } else jouer.att = 0; } }
  (function boucle(t) { requestAnimationFrame(boucle); if (document.hidden || !jouer) { avant = 0; return; } vivre(avant ? Math.min(0.1, (t - avant) / 1000) : 0.016); avant = t; if (!jouer) return; taille(); c.clearRect(0, 0, w, h); jouer.sc.dessine(c, w, h, jouer.S, temps); })(0);

  $('carteBouton').onclick = accueil; $('lire').onclick = function () { Son.dire(dernier); };
  $('son').onclick = function () { Son.muet = !Son.muet; this.setAttribute('aria-pressed', Son.muet); if (Son.muet) Son.taire(); J.muet = Son.muet; garder(JOURNAL, J); }; if (J.muet) { Son.muet = true; $('son').setAttribute('aria-pressed', 'true'); }
  compte(0); var d = PLATS.filter(function (p) { return '#' + p.id === location.hash; })[0]; if (d) table(d); else accueil();
  window.CAFE = { get etat() { return { table: jouer && jouer.p.id, etape: jouer && jouer.etape, S: jouer && jouer.S, n: J.n }; }, avance: function (s) { for (; s > 0; s -= 0.05) vivre(0.05); } };      // pour le robot
})();
