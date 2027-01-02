/* Les gestes du CM1 : on construit la réponse avec les mains. Même forme que dans gestes.js : jeu.js leur passe la question q et ses outils g.
 * Les nombres à virgule sont gardés en centièmes, des entiers : 3,5 est 350. Ainsi 3,5 et 3,50 sont la même réponse, et rien ne s'arrondit.
 *   virgule   bon (en centièmes), u, pieges [[centièmes, ce qu'on explique]] : écrire un nombre à virgule
 *   placer    n intervalles, grand (un grand trait tous les…), noms (écrits sous les traits), valeurs (dites après une erreur), bon : glisser un drapeau sur une droite graduée
 *   coulisse  chiffres, depart, bon, entiers et apres (nombre de colonnes avant et après la virgule) : faire glisser un nombre dans le tableau
 *   rubans    bon [n, d], unites, coupe : colorier une fraction, même plus grande que 1, dans des bandes-unités
 *   carre     bon (en centièmes), unites : colorier des dixièmes et des centièmes dans un carré de cent carreaux
 *   colonnes  op, nombres (écrits), aligner : aligner les virgules, puis poser l'addition ou la soustraction en échangeant
 *   potence   n, d, bon [quotient, reste] : poser une division, un chiffre après l'autre
 *   paver     l, h, aire, perimetre, sol : construire une figure en carreaux d'un centimètre
 *   ouvrir    bon (en degrés, jamais écrits), entre, modele, depart : ouvrir un angle et le poser sur le modèle
 *   mesurer   bon (en millimètres), decale : poser la règle et lire une longueur à virgule
 *   pliage    faces, bons (places), ou choix : compléter un patron, ou deviner s'il se ferme, puis le voir se plier
 *   schema    barres, etiquettes, bons, bon : ranger les nombres du problème dans des barres, puis calculer
 *   temps     debut, fin : avancer de l'heure de départ à l'heure d'arrivée, puis écrire la durée
 *   boucle    depart, but, corps, fois, libre : un robot qui répète
 *   pivoter   droite, sorte, point, depart : tourner une droite jusqu'à la perpendiculaire ou la parallèle
 *   reflet    comme miroir, mais l'axe est couché : axe est la ligne du milieu
 *   sac       veut, sol [rouges, bleues] : remplir un sac, tirer vingt fois, et voir */
(function (monde) {
  'use strict';
  var G = monde.Gestes, E = '#2b3358', N = '\u00a0';
  var RANG = { 5: 'centaines de milliers', 4: 'dizaines de milliers', 3: 'milliers', 2: 'centaines', 1: 'dizaines', 0: 'unités', '-1': 'dixièmes', '-2': 'centièmes', '-3': 'millièmes' };
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function pluriel(n, m) { return n + N + m + (n > 1 ? 's' : ''); }
  // une ligne « moins, nom, plus »
  function compteur(k, nom, moins, plus) { return '<div class="outils"><button type="button" data-k="' + k + '-" aria-label="' + moins + '">−</button><b>' + nom + '</b><button type="button" data-k="' + k + '+" aria-label="' + plus + '">+</button></div>'; }
  function virguleEcrite() { return monde.Langues && monde.Langues.active ? monde.Langues.t('0,5').charAt(1) : ','; }      // dans une autre langue, la virgule toute seule est un point : 2.5
  function touches(virgule) { return '<div class="touches ' + (virgule ? 'cinq' : 'six') + '">' + [1, 2, 3, 4, 5, 6, 7, 8, 9, 0].map(function (t) { return '<button type="button" data-t="' + t + '">' + t + '</button>'; }).join('') + (virgule ? '<button type="button" data-t="v" aria-label="virgule">' + virguleEcrite() + '</button>' : '') + '<button type="button" data-t="e" aria-label="Effacer">⌫</button><button type="button" id="ok" class="valide" aria-label="Vérifier">✓</button></div>'; }
  function trait(x, y, X, Y, c, w, plus) { return '<line x1="' + x + '" y1="' + y + '" x2="' + X + '" y2="' + Y + '" stroke="' + (c || E) + '" stroke-width="' + (w || 3) + '"' + (plus || '') + '/>'; }
  function mot(x, y, t, T, f, a) { return '<text x="' + x + '" y="' + y + '" font-size="' + (T || 18) + '" fill="' + (f || E) + '" text-anchor="' + (a || 'middle') + '" font-weight="800">' + t + '</text>'; }
  // tirer du doigt : va(x, y) en coordonnées du dessin
  function tirer(boite, g, va) {
    var tenu = false, ou = function (ev) { var s = boite.querySelector('svg'), r = s.getBoundingClientRect(), b = s.viewBox.baseVal, e = Math.min(r.width / b.width, r.height / b.height); va((ev.clientX - r.left - (r.width - b.width * e) / 2) / e, (ev.clientY - r.top - (r.height - b.height * e) / 2) / e); };
    boite.addEventListener('pointerdown', function (ev) { if (!g.actif()) return; tenu = true; try { boite.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ } ou(ev); });
    boite.addEventListener('pointermove', function (ev) { if (tenu && g.actif()) ou(ev); }); ['pointerup', 'pointercancel'].forEach(function (e) { boite.addEventListener(e, function () { tenu = false; }); });
  }

  /* ---------- écrire un nombre à virgule ---------- */
  // « 3,5 », « 3,50 », « 03,5 » : 350
  G.centiemes = function (t) { var m = /^(\d+)(?:,(\d{0,2}))?$/.exec(t); return m ? +m[1] * 100 + +((m[2] || '') + '00').slice(0, 2) : NaN; };
  // une somme en euros garde ses deux chiffres : 11,30 €
  G.ecrit = function (c, u) { var e = Math.floor(c / 100), d = c % 100; if (u === '€' && d && d % 10 === 0) return G.ecrit(c) + '0'; return String(e).replace(/\B(?=(\d{3})+$)/g, N) + (d ? ',' + (d % 10 ? (d < 10 ? '0' : '') + d : d / 10) : ''); };
  function paveVirgule(z, u, g, fait) {
    var v = '', ecran, ok, m = function () { ecran.textContent = v.replace(/,$/, virguleEcrite()); ok.disabled = !v || v === ','; }, valide = function () { if (g.actif() && !ok.disabled) fait(G.centiemes(v)); };
    var frappe = function (t) { if (!g.actif()) return; if (t === 'e') v = v.slice(0, -1); else if (t === 'v') { if (v.indexOf(',') < 0) v = (v || '0') + ','; } else { var p = v.split(','); if (p[1] === undefined ? p[0].length < 6 : p[1].length < 2) v = v === '0' ? t : v + t; } g.tic(); m(); };
    z.innerHTML = '<p class="ecran"><output id="ecrit"></output>' + (u ? '<small>' + u + '</small>' : '') + '</p>' + touches(true); ecran = z.querySelector('#ecrit'); ok = z.querySelector('#ok');
    z.querySelector('.touches').addEventListener('click', function (ev) { var b = ev.target.closest('button'); if (!b) return; if (b === ok) valide(); else frappe(b.dataset.t); });
    g.clavier.touche = function (ev) { if (/^\d$/.test(ev.key)) frappe(ev.key); else if (ev.key === ',' || ev.key === '.') frappe('v'); else if (ev.key === 'Backspace') frappe('e'); else if (ev.key === 'Enter' && document.activeElement && !document.activeElement.closest('button')) valide(); };
    m(); return { vider: function () { v = ''; m(); }, mettre: function (c) { v = G.ecrit(c, u); m(); } };
  }
  G.virgule = function (z, vue, q, g) { var c = paveVirgule(z, q.u, g, function (n) { g.juger(n === q.bon, function () { c.mettre(q.bon); }, function () { c.vider(); }); if (n !== q.bon) { var p = (q.pieges || []).filter(function (x) { return x[0] === n; })[0]; if (p) g.conseil(p[1]); else if (q.piste) g.conseil(q.piste); } }); };

  /* ---------- la droite graduée ---------- */
  G.placer = function (z, vue, q, g) {
    var i = q.depart || 0, L = 440, x0 = q.noms.some(function (x) { return x.length > 5; }) ? 42 : 26, pas = (L - 2 * x0) / q.n, boite, m = function () {
      var s = trait(12, 74, L - 14, 74, E, 4) + '<path d="M' + (L - 16) + ' 66l13 8-13 8z" fill="' + E + '"/>', j, x; for (j = 0; j <= q.n; j++) { x = x0 + j * pas; s += trait(x, j % q.grand ? 66 : 60, x, j % q.grand ? 82 : 90, E, j % q.grand ? 2 : 4) + (q.noms[j] || q.noms[j] === 0 ? /\//.test(q.noms[j]) ? '<g class="ici">' + mot(x, 106, q.noms[j].split('/')[0], 15) + trait(x - 9, 110, x + 9, 110, E, 2) + mot(x, 124, q.noms[j].split('/')[1], 15) + '</g>' : mot(x, 110, q.noms[j], 17) : ''); }
      x = x0 + i * pas; boite.innerHTML = g.X.svg(L, 130, s + '<g class="curseur">' + trait(x, 74, x, 14, '#e2543b', 4) + '<path d="M' + x + ' 8h' + (x > L - 50 ? -34 : 34) + 'v26h' + (x > L - 50 ? 34 : -34) + 'z" fill="#e2543b"/><circle cx="' + x + '" cy="74" r="6" fill="#e2543b"/></g>'); boite.setAttribute('aria-label', 'drapeau sur le trait ' + i);
    };
    z.innerHTML = '<div class="tout"></div><div class="reglages">' + (q.n > 12 ? '<div class="outils"><button type="button" data-k="-' + q.grand + '" aria-label="Reculer d’un grand trait">−</button><b>grand trait</b><button type="button" data-k="' + q.grand + '" aria-label="Avancer d’un grand trait">+</button></div>' : '') + '<div class="outils"><button type="button" data-k="-1" aria-label="Reculer d’un petit trait">−</button><b>petit trait</b><button type="button" data-k="1" aria-label="Avancer d’un petit trait">+</button></div></div>'; boite = z.firstChild; m();
    g.verifier(function () { var bien = i === q.bon, la = q.valeurs[i]; g.juger(bien, function () { i = q.bon; m(); }); if (!bien) g.conseil('Ton drapeau est sur ' + la + '. ' + (q.piste || 'Regarde combien vaut un petit trait.')); });
    g.toucher(z.lastChild, function (k) { i = borne(i + +k, 0, q.n); g.tic(); m(); }); tirer(boite, g, function (x) { var j = borne(Math.round((x - x0) / pas), 0, q.n); if (j !== i) { i = j; m(); } });
  };

  /* ---------- faire glisser les chiffres dans le tableau ---------- */
  // les chiffres posés à partir de la colonne s : ce qu'on lit. e colonnes avant la virgule
  G.lireTableau = function (ch, s, e) { var t = '', j, fin = Math.max(e - 1, s + ch.length - 1); for (j = Math.min(s, e - 1); j <= fin; j++) t += (j === e ? ',' : '') + (ch[j - s] || '0'); return t.replace(/^0+(?=\d)/, '').replace(/(,\d*?)0+$/, '$1').replace(/,$/, '').replace(/^(\d+)(\d{3})(?=,|$)/, '$1' + N + '$2'); };
  G.coulisse = function (z, vue, q, g) {
    var s = q.depart, e = q.entiers, T = e + q.apres, boite, m = function () {
      var i, t = '<table class="rangs"><tr>', u; for (i = 0; i < T; i++) t += '<th' + (i === e ? ' class="apres"' : '') + '>' + RANG[e - 1 - i] + '</th>'; t += '</tr><tr>'; for (i = 0; i < T; i++) { u = i - s; t += '<td' + (i === e ? ' class="apres"' : '') + '>' + (q.chiffres[u] ? '<b>' + q.chiffres[u] + '</b>' : i <= e - 1 && i > s || i >= e && i < s || i === e - 1 && s > i ? '<i>0</i>' : '') + '</td>'; }
      boite.innerHTML = t + '</tr></table><p class="lu">' + G.lireTableau(q.chiffres, s, e) + '</p>';
    };
    z.innerHTML = '<div class="tableau2"></div><div class="outils"><button type="button" data-k="-1" aria-label="Glisser les chiffres vers la gauche">←</button><b>Fais glisser</b><button type="button" data-k="1" aria-label="Glisser les chiffres vers la droite">→</button></div>'; boite = z.firstChild; m();
    g.verifier(function () { var bien = s === q.bon; g.juger(bien, function () { s = q.bon; m(); }); if (!bien) g.conseil('Tu lis ' + G.lireTableau(q.chiffres, s, e) + '. ' + q.piste); });
    g.toucher(z.lastChild, function (k) { s = borne(s + +k, 0, T - q.chiffres.length); g.tic(); m(); });
  };

  /* ---------- les fractions en bandes, le carré de cent ---------- */
  G.rubans = function (z, vue, q, g) {
    var d = q.coupe ? 1 : q.bon[1], pris = [], U = q.unites, m = function () {
      var s = '', i, u, w = 312 / d; for (u = 0; u < U; u++) for (i = 0; i < d; i++) { var k = u * d + i, on = pris.indexOf(k) >= 0; s += '<rect class="part' + (on ? ' mise' : '') + '" data-k="p' + k + '" x="' + (4 + i * w).toFixed(2) + '" y="' + (3 + u * 50) + '" width="' + w.toFixed(2) + '" height="42" fill="' + (on ? '#f2a52b' : '#fff') + '" stroke="' + E + '" stroke-width="' + (d > 12 ? 1.5 : 2.5) + '"/>'; }
      z.innerHTML = '<div class="tout">' + g.X.svg(320, U * 50, s) + '</div>' + (q.coupe ? compteur('d', d > 1 ? d + ' parts par bande' : 'pas encore coupée', 'Une part de moins par bande', 'Une part de plus par bande') : '') + compteur('n', pris.length + (pris.length > 1 ? ' parts coloriées' : ' part coloriée'), 'Effacer une part', 'Colorier une part');
    }, premieres = function (n) { pris = []; for (var i = 0; i < n; i++) pris.push(i); };
    g.verifier(function () {
      var n = pris.length, bien = n * q.bon[1] === q.bon[0] * d; g.juger(bien, function () { d = q.bon[1]; premieres(q.bon[0]); m(); });
      if (!bien) g.conseil(d !== q.bon[1] ? 'Chaque bande est une unité. Le nombre du bas dit en combien de parts on la coupe : ' + q.bon[1] + '.' : n < q.bon[0] ? 'Tu as colorié ' + n + (n > 1 ? ' parts' : ' part') + '. Il en faut ' + q.bon[0] + ' : quand une bande est pleine, continue sur la suivante.' : 'Tu as colorié ' + n + ' parts, c’est trop : le nombre du haut dit ' + q.bon[0] + '.');
    });
    m(); g.toucher(z, function (k) {
      var i; if (k[0] === 'p') { i = pris.indexOf(+k.slice(1)); if (i < 0) pris.push(+k.slice(1)); else pris.splice(i, 1); }
      else if (k[0] === 'd') { d = borne(d + (k[1] === '+' ? 1 : -1), 1, 12); pris = []; }
      else if (k[1] === '+') { for (i = 0; i < d * U; i++) if (pris.indexOf(i) < 0) { pris.push(i); break; } } else pris.sort(function (a, b) { return a - b; }).pop();
      g.tic(); m();
    });
  };
  // n centièmes coloriés, dans des carrés de cent carreaux : les dixièmes sont des colonnes
  G.dessinCarre = function (X, n, U) { var s = '', u, i; for (u = 0; u < U; u++) { for (i = 0; i < 100; i++) { var on = u * 100 + i < n; s += '<rect' + (on ? ' class="mise"' : '') + ' x="' + (4 + u * 158 + Math.floor(i / 10) * 15) + '" y="' + (4 + i % 10 * 15) + '" width="15" height="15" fill="' + (on ? (n - u * 100 - i > n % 10 || n % 10 === 0 || i < Math.floor((n - u * 100) / 10) * 10 ? '#f2a52b' : '#7cc4ee') : '#fff') + '" stroke="#b9c6da" stroke-width="1"/>'; } for (i = 0; i <= 10; i++) s += trait(4 + u * 158 + i * 15, 4, 4 + u * 158 + i * 15, 154, E, i % 10 ? 1.3 : 3); s += trait(4 + u * 158, 4, 154 + u * 158, 4, E, 3) + trait(4 + u * 158, 154, 154 + u * 158, 154, E, 3); } return X.svg(U * 158, 158, s); };
  function direCentiemes(n) { var t = [], e = Math.floor(n / 100), d = Math.floor(n / 10) % 10, c = n % 10; if (e) t.push(pluriel(e, 'unité')); if (d) t.push(pluriel(d, 'dixième')); if (c) t.push(pluriel(c, 'centième')); return t.length ? t.length > 1 ? t.slice(0, -1).join(', ') + ' et ' + t[t.length - 1] : t[0] : 'rien encore'; }
  G.carre = function (z, vue, q, g) {
    var n = 0, m = function () { z.innerHTML = '<div class="tout">' + G.dessinCarre(g.X, n, q.unites) + '</div><p class="compte">' + direCentiemes(n) + '</p>' + compteur('d', 'un dixième', 'Effacer un dixième', 'Colorier un dixième') + compteur('c', 'un centième', 'Effacer un centième', 'Colorier un centième'); }; m();
    g.verifier(function () { var bien = n === q.bon; g.juger(bien, function () { n = q.bon; m(); }); if (!bien) g.conseil('Tu as colorié ' + direCentiemes(n) + '. ' + (q.piste || 'Une colonne est un dixième, un petit carreau est un centième.')); });
    g.toucher(z, function (k) { n = borne(n + (k[1] === '+' ? 1 : -1) * (k[0] === 'd' ? 10 : 1), 0, q.unites * 100); g.tic(); m(); });
  };

  /* ---------- poser une addition ou une soustraction ---------- */
  function coupe(t) { var p = String(t).split(','); return [p[0], p[1] || '']; }
  G.colonnes = function (z, vue, q, g) {
    var P = q.nombres.map(coupe), moins = q.op === '−', c = q.nombres.map(q.mil ? G.milliemes : G.centiemes), res = coupe((function (n) { return (q.mil ? G.ecritM : G.ecrit)(n).replace(/\u00a0/g, ''); })(moins ? c[0] - c[1] : c.reduce(function (a, b) { return a + b; }))), D = Math.max.apply(null, P.map(function (p) { return p[1].length; })), W = Math.max.apply(null, P.concat([res]).map(function (p) { return p[0].length; })), col = W + D;
    var chiffres = function (p, plein) { var t = [], i; for (i = 0; i < W; i++) t.push(p[0][i - W + p[0].length] || ''); for (i = 0; i < D; i++) t.push(p[1][i] || (plein ? '0' : '')); return t; };
    var haut = chiffres(P[0], true).map(function (x) { return x === '' ? 0 : +x; }), top = haut.slice(), rep = new Array(col + 1).join(' ').split(' ').slice(0, col).map(function () { return ''; }), ret = rep.slice(), ici = col - 1, but = chiffres(res, true), nom = function (i) { return RANG[W - 1 - i]; };
    var virg = function (h) { return h.length > W ? h.slice(0, W).join('') + '<td class="virg">' + (D ? virguleEcrite() : '') + '</td>' + h.slice(W).join('') : h.join(''); };
    // d'abord les virgules l'une sous l'autre
    var poser = function () {
      var bas = P.slice(1).map(function (p) { return chiffres(p, true); });
      z.innerHTML = '<div class="colonnes"></div>' + touches(false); var boite = z.firstChild, ok = z.querySelector('#ok');
      var m = function () {
        var h = '<table class="cases posee"><tr><td></td>' + virg(top.map(function (x, i) { return moins ? '<td>' + (i < col - 1 && top[i] > 0 && top[i + 1] < 10 ? '<button type="button" class="echange" data-k="c' + i + '" aria-label="Échanger : casser une unité dans la colonne des ' + nom(i) + '">↘</button>' : '') + '</td>' : '<td>' + (i < col - 1 ? '<button type="button" class="case retenue" data-k="r' + i + '" aria-label="retenue, colonne des ' + nom(i) + '">' + ret[i] + '</button>' : '') + '</td>'; })).replace(/<td class="virg">[,.]/, '<td class="virg">') + '</tr>';
        h += '<tr><td></td>' + virg(top.map(function (x, i) { var vide = chiffres(P[0], false)[i] === ''; return '<td class="' + (vide && i < W ? 'rien' : vide ? 'zero' : '') + (x !== haut[i] ? ' change' : '') + '">' + (vide && i < W ? '' : x) + '</td>'; })) + '</tr>';
        bas.forEach(function (b, l) { var v = chiffres(P[l + 1], false); h += '<tr><td>' + q.op + '</td>' + virg(b.map(function (x, i) { return '<td class="' + (v[i] === '' ? 'zero' : '') + '">' + x + '</td>'; })) + '</tr>'; });
        boite.innerHTML = h + '<tr class="total"><td></td>' + virg(rep.map(function (x, i) { return '<td><button type="button" class="case' + (i === ici ? ' ici' : '') + '" data-k="' + i + '" aria-label="chiffre des ' + nom(i) + (x ? ' : ' + x : ', vide') + '">' + x + '</button></td>'; })) + '</tr></table>'; ok.disabled = rep.every(function (x) { return x === ''; });
      }; m();
      g.toucher(boite, function (k) { var i = +k.replace(/\D/, ''); if (k[0] === 'c') { top[i]--; top[i + 1] += 10; g.coup(); } else if (k[0] === 'r') { ret[i] = { '': 1, 1: 2, 2: '' }[ret[i]]; g.tic(); } else { ici = i; g.tic(); } m(); });
      z.querySelector('.touches').addEventListener('click', function (ev) {
        var b = ev.target.closest('button'); if (!b || !g.actif()) return;
        if (b !== ok) { if (b.dataset.t === 'e') { if (rep[ici] === '' && ici < col - 1) ici++; rep[ici] = ''; } else { rep[ici] = b.dataset.t; if (ici) ici--; } g.tic(); m(); return; }
        var tete = true, faux = []; but.forEach(function (x, i) { if (x !== '' && (+x || i >= W - 1)) tete = false; if (tete ? rep[i] !== '' && rep[i] !== '0' : rep[i] !== String(x)) faux.push(i); });
        g.juger(!faux.length, function () { rep = but.map(String); ici = -1; m(); }, function () { ici = faux[faux.length - 1]; faux.forEach(function (i) { rep[i] = ''; }); m(); });
        if (faux.length) { var f = faux[faux.length - 1], b0 = +bas[0][f]; g.conseil(moins ? top[f] < b0 ? 'Colonne des ' + nom(f) + ' : ' + top[f] + ' − ' + b0 + ', il n’y en a pas assez. Touche la flèche au-dessus de la colonne des ' + nom(f - 1) + ' : on en prend un, et il en devient dix ici.' : 'Regarde la colonne des ' + nom(f) + ' : ' + top[f] + ' − ' + b0 + '. Compte encore.' : 'Regarde la colonne des ' + nom(f) + '. As-tu ajouté la retenue ?'); }
      });
    };
    if (!q.aligner) { poser(); return; }
    // le nombre du bas est mal rangé : l'enfant le fait glisser
    var L = P.map(function (p) { return p[0] + (p[1] ? ',' + p[1] : ''); }), cale = function (t) { return (t + ',').indexOf(','); }, decal = L[0].length - L[1].length, juste = cale(L[0]) - cale(L[1]), k0 = decal === juste ? decal + 1 : decal, x = k0, haut2, dessine = function () { var a = Math.min(0, x, juste, k0) - 1, f = function (t, d, c) { var s = '<div class="glissant ' + c + '">', i; for (i = a; i < 9 + a + 1; i++) s += '<i' + (t[i - d] === ',' ? ' class="v"' : '') + '>' + (t[i - d] === ',' ? virguleEcrite() : t[i - d] || '') + '</i>'; return s + '</div>'; }; haut2.innerHTML = f(L[0], 0, '') + f(L[1], x, 'bouge'); };
    z.innerHTML = '<div class="aligner"></div><div class="outils"><button type="button" data-k="-1" aria-label="Glisser le nombre du bas vers la gauche">←</button><b>Aligne les virgules</b><button type="button" data-k="1" aria-label="Glisser le nombre du bas vers la droite">→</button></div>'; haut2 = z.firstChild; dessine();
    var b = g.verifier(function () { if (x === juste) { g.tic(); b.remove(); poser(); return; } g.juger(false, function () { x = juste; dessine(); }); g.conseil('Les unités doivent être sous les unités, et les dixièmes sous les dixièmes. Glisse le nombre du bas.'); }); b.textContent = 'C’est aligné';
    g.toucher(z.lastChild, function (k) { if (!b.isConnected) return; x = borne(x + +k, Math.min(k0, juste) - 1, Math.max(k0, juste) + 1); g.tic(); dessine(); });
  };

  /* ---------- la division posée ---------- */
  G.potence = function (z, vue, q, g) {
    var S = String(q.n), fin, p, i, quot = [], lignes = [], c = null, boite, suite, depart = function () { i = 0; p = +S[0]; while (p < q.d && i < S.length - 1) { i++; p = p * 10 + +S[i]; } quot = []; lignes = []; c = null; }; depart();
    var m = function () {
      fin = i === S.length - 1; var r = c === null ? null : p - c * q.d, l = lignes.map(function (x) { return '<li>' + x[0] + ' − ' + x[1] + ' = <b>' + x[2] + '</b></li>'; }).join('');
      boite.innerHTML = '<div class="potence"><div class="gauche"><p class="dividende">' + S.split('').map(function (x, j) { return '<i class="' + (j <= i ? 'pris' : '') + '">' + x + '</i>'; }).join('') + '</p><ol>' + l + '</ol></div><div class="droite"><p>' + q.d + '</p><p class="quotient">' + quot.join('') + '<u>' + (c === null ? '?' : c) + '</u></p></div></div><p class="etape">Dans ' + p + ', combien de fois ' + q.d + ' ?' + (r === null ? '' : ' <b class="' + (r < 0 || r >= q.d ? 'trop' : '') + '">' + c + ' × ' + q.d + ' = ' + c * q.d + (r < 0 ? ', c’est trop' : ', il reste ' + r) + '</b>') + '</p>';
      suite.disabled = c === null; suite.textContent = fin ? 'Vérifier' : 'Abaisser le ' + S[i + 1];
    }, tout = function () { depart(); for (;;) { c = Math.floor(p / q.d); if (i === S.length - 1) break; avance(); } m(); }, avance = function () { quot.push(c); lignes.push([p, c * q.d, p - c * q.d]); p = (p - c * q.d) * 10 + +S[++i]; c = null; };
    z.innerHTML = '<div></div><div class="touches cinq">' + [1, 2, 3, 4, 5, 6, 7, 8, 9, 0].map(function (t) { return '<button type="button" data-t="' + t + '">' + t + '</button>'; }).join('') + '</div>'; boite = z.firstChild;
    suite = g.verifier(function () {
      var r = p - c * q.d; if (r < 0 || r >= q.d) { var dit = r < 0 ? c + ' × ' + q.d + ' = ' + c * q.d + ', c’est plus que ' + p + '. Prends un chiffre plus petit.' : 'Il reste ' + r + ' : on peut encore prendre ' + q.d + '. Prends un chiffre plus grand.'; g.juger(false, tout); g.conseil(dit); return; }
      if (fin) g.juger(true, tout); else { avance(); g.tic(); m(); }
    }); m(); z.lastChild.addEventListener('click', function (ev) { var b = ev.target.closest('button'); if (!b || !g.actif()) return; c = +b.dataset.t; g.tic(); m(); });
  };

  /* ---------- l'aire et le périmètre ---------- */
  G.contour = function (t, l) { return t.reduce(function (s, i) { return s + [[-1, i % l > 0], [1, i % l < l - 1], [-l, true], [l, true]].filter(function (v) { return !v[1] || t.indexOf(i + v[0]) < 0; }).length; }, 0); };
  G.relie = function (t, l) { if (!t.length) return false; var vu = [t[0]], f = [t[0]]; while (f.length) { var i = f.pop(); [[-1, i % l > 0], [1, i % l < l - 1], [-l, true], [l, true]].forEach(function (v) { var j = i + v[0]; if (v[1] && t.indexOf(j) >= 0 && vu.indexOf(j) < 0) { vu.push(j); f.push(j); } }); } return vu.length === t.length; };
  G.paver = function (z, vue, q, g) {
    var t = [], U = 52, boite, m = function () {
      var s = '', i; for (i = 0; i < q.l * q.h; i++) { var x = 4 + i % q.l * U, y = 4 + Math.floor(i / q.l) * U, on = t.indexOf(i) >= 0; s += '<g class="cible carreau' + (on ? ' mis' : '') + '" data-k="' + i + '" role="button" tabindex="0" aria-label="carreau ligne ' + (Math.floor(i / q.l) + 1) + ' colonne ' + (i % q.l + 1) + '"><rect class="fond" x="' + x + '" y="' + y + '" width="' + U + '" height="' + U + '"/>' + '</g>'; }
      t.forEach(function (i) { var x = 4 + i % q.l * U, y = 4 + Math.floor(i / q.l) * U; [[-1, i % q.l > 0, x, y, x, y + U], [1, i % q.l < q.l - 1, x + U, y, x + U, y + U], [-q.l, true, x, y, x + U, y], [q.l, true, x, y + U, x + U, y + U]].forEach(function (v) { if (!v[1] || t.indexOf(i + v[0]) < 0) s += trait(v[2], v[3], v[4], v[5], '#e2543b', 6); }); });
      boite.innerHTML = g.X.svg(q.l * U + 8, q.h * U + 8, s) + '<p class="compte"><span>Dedans : ' + t.length + N + 'cm²</span> <span class="tour">Tour : ' + G.contour(t, q.l) + N + 'cm</span></p>'; var b = document.getElementById('ok'); if (b) b.disabled = !t.length;
    };
    z.innerHTML = '<div class="pave2"></div>'; boite = z.firstChild;
    g.verifier(function () { var A = t.length, P = G.contour(t, q.l), un = G.relie(t, q.l), bien = un && (!q.aire || A === q.aire) && (!q.perimetre || P === q.perimetre); g.juger(bien, function () { t = q.sol.slice(); m(); }); if (!bien) g.conseil(!un ? 'Ta figure est en plusieurs morceaux. Les carreaux doivent se toucher par un côté.' : q.aire && A !== q.aire ? 'L’aire, c’est le nombre de carreaux dedans : tu en as ' + A + ', il en faut ' + q.aire + '.' : 'L’aire est bonne. Le tour mesure ' + P + ' cm, il faut ' + q.perimetre + ' cm. ' + (P > q.perimetre ? 'Serre les carreaux les uns contre les autres.' : 'Étire la figure.')); }); m();
    g.toucher(z, function (k) { var i = t.indexOf(+k); if (i < 0) t.push(+k); else t.splice(i, 1); g.tic(); m(); });
  };

  /* ---------- les angles ---------- */
  function bout(x, y, L, a) { a = a * Math.PI / 180; return [+(x + L * Math.cos(a)).toFixed(1), +(y - L * Math.sin(a)).toFixed(1)]; }
  // un angle de sommet (x, y), ouvert de a degrés à partir de la direction t
  G.dessinAngle = function (x, y, a, t, L, M, c) { var A = bout(x, y, L, t), B = bout(x, y, M, t + a), p = bout(x, y, 30, t), r = bout(x, y, 30, t + a); return '<path d="M' + x + ' ' + y + 'L' + p.join(' ') + 'A30 30 0 ' + (a > 180 ? 1 : 0) + ' 0 ' + r.join(' ') + 'z" fill="' + c + '" fill-opacity=".35"/><path class="angle" d="M' + A.join(' ') + 'L' + x + ' ' + y + 'L' + B.join(' ') + '" fill="none" stroke="' + c + '" stroke-width="5"/>'; };
  G.ouvrir = function (z, vue, q, g) {
    var a = q.depart, dessus = false, boite, M = q.modele, m = function () { var W = M ? 340 : 230, s = '', X = M ? 205 : 70; if (M) s += trait(170, 10, 170, 170, '#d5dbe8', 2) + G.dessinAngle(M.x, M.y, q.bon, M.tourne, M.l, M.l, '#2f8fd0'); if (dessus) s += '<g class="dessus">' + G.dessinAngle(M.x, M.y, a, M.tourne, 80, 80, '#e2543b') + '</g>'; s += G.dessinAngle(X + (a > 90 ? 45 : 5), 150, a, 0, 80, 100, '#e2543b'); boite.innerHTML = g.X.svg(W, 176, s); };
    z.innerHTML = '<div class="tout"></div><div class="reglages"><div class="outils"><button type="button" data-k="-" aria-label="Fermer l’angle">−</button><b>Ouvre l’angle</b><button type="button" data-k="+" aria-label="Ouvrir l’angle">+</button></div>' + (M ? '<button type="button" class="reprendre" data-k="p">Poser sur le modèle</button>' : '') + '</div>'; boite = z.firstChild; m();
    var bien = function () { return q.entre ? a >= q.entre[0] && a <= q.entre[1] : a === q.bon; };
    g.verifier(function () { var b = bien(), b0 = q.entre ? a < q.entre[0] : a < q.bon; g.juger(b, function () { a = q.bon; dessus = !!M; m(); }); if (!b) { if (M) { dessus = true; m(); } g.conseil('Ton angle est trop ' + (b0 ? 'fermé' : 'ouvert') + '. ' + (M ? 'Regarde : le rouge est posé sur le bleu. ' + 'La longueur des côtés ne compte pas.' : 'Compare avec le coin d’une feuille : c’est un angle droit.')); } });
    g.toucher(z.lastChild, function (k) { if (k === 'p') dessus = !dessus; else a = borne(a + (k === '+' ? 15 : -15), 15, 165); g.tic(); m(); });
    tirer(boite, g, function (x, y) { var X = (M ? 205 : 70) + (a > 90 ? 45 : 5); if (M && x < 170) return; var b = borne(Math.round(Math.atan2(150 - y, x - X) * 12 / Math.PI) * 15, 15, 165); if (b !== a && y < 150) { a = b; m(); } });
  };

  /* ---------- mesurer au millimètre, écrire avec une virgule ---------- */
  G.mesurer = function (z, vue, q, g) {
    var x = q.decale, U = 4.8, boite, m = function () { var s = trait(20, 26, 20 + q.bon * U, 26, '#e2543b', 6) + trait(20, 14, 20, 38, '#e2543b', 3) + trait(20 + q.bon * U, 14, 20 + q.bon * U, 38, '#e2543b', 3), i, r = '<rect x="-14" y="0" width="' + (70 * U + 28) + '" height="50" rx="4" fill="#ffe9a8" fill-opacity=".9" stroke="#b98a1c" stroke-width="2"/>'; for (i = 0; i <= 70; i++) r += trait(+(i * U).toFixed(1), 0, +(i * U).toFixed(1), i % 10 ? i % 5 ? 9 : 14 : 20, E, i % 10 ? 1.1 : 2.4) + (i % 10 ? '' : mot(+(i * U).toFixed(1), 40, i / 10, 18)); boite.innerHTML = g.X.svg(376, 98, s + '<g class="reglet" transform="translate(' + (20 + x * 10 * U) + ' 42)">' + r + '</g>'); };
    z.innerHTML = '<div class="tout"></div><div class="droite2"><div class="outils"><button type="button" data-k="-" aria-label="Glisser la règle vers la gauche">←</button><b>Glisse la règle</b><button type="button" data-k="+" aria-label="Glisser la règle vers la droite">→</button></div><div></div></div>'; boite = z.firstChild; m();
    g.toucher(z.querySelector('.outils'), function (k) { x = borne(x + (k === '+' ? 1 : -1), -2, 2); g.tic(); m(); }); var prise = null; tirer(boite, g, function (a) { var y = borne(Math.round((a - 20) / U / 10) - (prise || 0), -2, 2); if (y !== x && a < 140) { x = y; m(); } });
    var c = paveVirgule(z.querySelector('.droite2').lastChild, 'cm', g, function (n) { var bien = n === q.bon * 10; g.juger(bien, function () { x = 0; m(); c.mettre(q.bon * 10); }, function () { c.vider(); }); if (!bien) g.conseil(x ? 'Le zéro de la règle doit être juste au début du trait rouge. Glisse la règle.' : n === q.bon * 100 ? 'Tu as compté les millimètres. Écris la mesure en centimètres : dix millimètres font un centimètre.' : 'Lis les centimètres entiers, puis compte les millimètres : chacun est un dixième de centimètre.'); });
  };

  /* ---------- plier un patron ---------- */
  // on roule le cube sur les carrés du patron : la face posée sous chacun
  G.rouler = function (cs) { var vu = {}, a = {}; cs.forEach(function (c) { a[c.join()] = 1; }); (function va(x, y, o) { if (vu[x + ',' + y]) return; vu[x + ',' + y] = o[0]; [[1, 0, [o[1], o[2], o[3], o[0], o[4], o[5]]], [-1, 0, [o[3], o[0], o[1], o[2], o[4], o[5]]], [0, 1, [o[4], o[1], o[5], o[3], o[2], o[0]]], [0, -1, [o[5], o[1], o[4], o[3], o[0], o[2]]]].forEach(function (d) { if (a[(x + d[0]) + ',' + (y + d[1])]) va(x + d[0], y + d[1], d[2]); }); })(cs[0][0], cs[0][1], [0, 1, 2, 3, 4, 5]); return cs.map(function (c) { return vu[c.join()]; }); };
  // le patron en vrai volume : chaque face tient à la précédente par une charnière
  function patron3d(cs, rouges) {
    var a = {}, fait = {}, base = cs.map(function (c, i) { return [cs.filter(function (d) { return Math.abs(c[0] - d[0]) + Math.abs(c[1] - d[1]) === 1; }).length, i]; }).sort(function (x, y) { return y[0] - x[0]; })[0][1]; cs.forEach(function (c, i) { a[c.join()] = i; });
    var face = function (i, sens) { fait[i] = 1; var c = cs[i], s = '<div class="face3 ' + sens + (rouges && rouges.indexOf(i) >= 0 ? ' double' : '') + '"><i></i>'; [[1, 0, 'est'], [-1, 0, 'ouest'], [0, 1, 'sud'], [0, -1, 'nord']].forEach(function (d) { var j = a[(c[0] + d[0]) + ',' + (c[1] + d[1])]; if (j !== undefined && !fait[j]) s += face(j, d[2]); }); return s + '</div>'; }; return { h: face(base, 'base'), c: cs[base] };
  }
  G.pliage = function (z, vue, q, g) {
    var mis = null, boite, U = 46, L = q.l, H = q.h, m = function () { var s = '', i, x, y; for (i = 0; i < L * H; i++) { x = i % L; y = Math.floor(i / L); var la = q.faces.some(function (c) { return c[0] === x && c[1] === y; }), touche = q.places && q.places.some(function (c) { return c[0] === x && c[1] === y; }); if (la) s += '<rect class="pli" x="' + (4 + x * U) + '" y="' + (4 + y * U) + '" width="' + U + '" height="' + U + '" fill="#8fd0f0" stroke="' + E + '" stroke-width="2.5"/>'; if (touche) s += '<g class="cible place3' + (mis === i ? ' mis' : '') + '" data-k="' + i + '" role="button" tabindex="0" aria-label="place ligne ' + (y + 1) + ' colonne ' + (x + 1) + '"><rect class="fond" x="' + (4 + x * U) + '" y="' + (4 + y * U) + '" width="' + U + '" height="' + U + '" rx="6"/></g>'; } boite.innerHTML = g.X.svg(L * U + 8, H * U + 8, s); };
    var plier = function (cs) { var f = G.rouler(cs), rouges = f.map(function (x, i) { return f.indexOf(x) !== i || f.lastIndexOf(x) !== i ? i : -1; }).filter(function (i) { return i >= 0; }), p = patron3d(cs, rouges); boite.innerHTML = '<div class="scene3" style="--cx:' + (p.c[0] - (L - 1) / 2) + ';--cy:' + (p.c[1] - (H - 1) / 2) + '"><div class="monde3">' + p.h + '</div></div>'; var s = boite.firstChild; void s.offsetWidth; g.plusTard(function () { s.classList.add('plie'); }, 200); };
    z.innerHTML = '<div class="tout"></div>' + (q.places ? '' : '<div class="choix n2">' + ['Oui, un cube', 'Non'].map(function (t, i) { return '<button type="button" data-k="' + i + '">' + t + '</button>'; }).join('') + '</div>'); boite = z.firstChild; m();
    if (!q.places) { g.toucher(z.lastChild, function (k, b) { var bien = +k === q.bon; b.classList.add(bien ? 'bon' : 'faux'); if (!bien) b.disabled = true; g.juger(bien, function () { z.querySelector('.choix [data-k="' + q.bon + '"]').classList.add('bon'); }); plier(q.faces); if (!bien) g.conseil('Regarde le patron se plier. ' + (q.bon ? 'Les faces rouges se retrouvent au même endroit.' : 'Chaque face trouve sa place.')); }); return; }
    var ok = g.verifier(function () { var c = [mis % L, Math.floor(mis / L)], bien = q.bons.some(function (b) { return b[0] === c[0] && b[1] === c[1]; }); g.juger(bien, function () { plier(q.faces.concat([q.bons[0]])); }, function () { ok.disabled = true; g.plusTard(function () { mis = null; m(); }, 2600); }); plier(q.faces.concat([bien ? c : c])); if (!bien) g.conseil('Regarde : les deux faces rouges tombent au même endroit, et il reste un trou. Essaie une autre place.'); }); ok.disabled = true;
    g.toucher(boite, function (k) { mis = +k; ok.disabled = false; g.tic(); m(); });
  };

  /* ---------- le problème en barres ---------- */
  G.schema = function (z, vue, q, g) {
    var pose = q.bons.map(function () { return -1; }), ici = 0, fini = false, haut, bas, m = function () {
      haut.innerHTML = q.barres.map(function (b) { return '<div class="rangee"><span>' + (b.nom || '') + '</span><div class="barre5">' + b.cases.map(function (c) { return c.s === undefined ? '<em style="flex:' + c.w + '" class="' + (c.vide ? 'vide' : '') + '">' + (c.t || '') + '</em>' : '<button type="button" data-k="s' + c.s + '" style="flex:' + c.w + '" class="' + (c.s === ici && !fini ? 'ici' : '') + '" aria-label="' + c.nom + (pose[c.s] < 0 ? ', vide' : ' : ' + q.etiquettes[pose[c.s]]) + '">' + (pose[c.s] < 0 ? '' : q.etiquettes[pose[c.s]]) + '</button>'; }).join('') + '</div></div>'; }).join('');
      if (!fini) { bas.innerHTML = q.etiquettes.map(function (t, i) { return pose.indexOf(i) < 0 ? '<button type="button" data-k="e' + i + '">' + t + '</button>' : ''; }).join(''); var b = document.getElementById('ok'); if (b) b.disabled = pose.indexOf(-1) >= 0; }
    }, vide = function () { ici = pose.indexOf(-1); };
    z.innerHTML = '<div class="barres5"></div><div class="reserve"></div>'; haut = z.firstChild; bas = z.lastChild;
    var calcule = function () { fini = true; pose = q.bons.map(function (t) { return q.etiquettes.indexOf(t); }); if (ok) ok.remove(); m(); bas.className = 'calcul'; var c = g.clavier(bas, function (n) { g.juger(n === q.bon, function () { c.mettre(q.bon); }, function () { c.vider(); }); if (n !== q.bon) g.conseil('Le schéma est juste. ' + q.piste); }); return c; };
    var ok = g.verifier(function () { var montre = function () { calcule().mettre(q.bon); }, faux = pose.map(function (p, i) { return q.etiquettes[p] === q.bons[i] ? -1 : i; }).filter(function (i) { return i >= 0; }); if (!faux.length) { g.tic(); calcule(); return; } g.juger(false, montre, function () { faux.forEach(function (i) { pose[i] = -1; }); vide(); m(); }); g.conseil((faux.length > 1 ? 'Ces cases sont à revoir : ' : 'Cette case est à revoir : ') + faux.map(function (i) { return q.nomsCases[i]; }).join(', ') + '. Le « ? » va sur ce que l’on cherche.'); }); ok.textContent = 'Mon schéma est prêt';
    m(); g.toucher(z, function (k) { if (fini) return; var i = +k.slice(1); if (k[0] === 's') { if (pose[i] >= 0) pose[i] = -1; ici = i; } else if (ici >= 0) { pose[ici] = i; vide(); } g.tic(); m(); });
  };

  /* ---------- avancer dans le temps ---------- */
  function hm(t) { return Math.floor(t / 60) % 24 + N + 'h' + (t % 60 ? N + (t % 60 < 10 ? '0' : '') + t % 60 : ''); }
  G.temps = function (z, vue, q, g) {
    var s = [], t = q.debut, B = [[60, '1' + N + 'h'], [10, '10' + N + 'min'], [5, '5' + N + 'min'], [1, '1' + N + 'min']], haut, m = function () { var c = q.debut, h = '<b>' + hm(c) + '</b>', x = s.slice(), g2 = []; x.forEach(function (v) { if (g2.length && g2[g2.length - 1][0] === v) g2[g2.length - 1][1]++; else g2.push([v, 1]); }); g2.forEach(function (v) { c += v[0] * v[1]; h += '<i>+ ' + (v[0] === 60 ? v[1] + N + 'h' : v[0] * v[1] + N + 'min') + '</i><b>' + hm(c) + '</b>'; }); haut.innerHTML = h; };
    z.innerHTML = '<div class="file"></div><div class="ordres">' + B.map(function (b) { return '<button type="button" class="saut" data-k="' + b[0] + '" aria-label="Avancer de ' + b[1] + '">+ ' + b[1] + '</button>'; }).join('') + '<button type="button" data-k="x" aria-label="Effacer le dernier saut">⌫</button></div><p class="etape"></p>'; haut = z.firstChild; m(); var note = z.lastChild; note.textContent = 'Avance jusqu’à ' + hm(q.fin) + '.';
    g.toucher(z.children[1], function (k) { if (k === 'x') { if (s.length) t -= s.pop(); } else if (t + +k > q.fin) { note.textContent = hm(t + +k) + ', c’est trop tard. Fais un saut plus petit.'; g.coup(); return; } else { s.push(+k); t += +k; } g.tic(); note.textContent = 'Avance jusqu’à ' + hm(q.fin) + '.'; m(); if (t === q.fin) { z.children[1].remove(); note.textContent = 'Arrivé ! Additionne tes sauts.'; var b = document.createElement('div'); b.className = 'suite5'; z.appendChild(b); G.cases(b, vue, { lignes: [[{ b: Math.floor((q.fin - q.debut) / 60), nom: 'heures' }, 'h', { b: (q.fin - q.debut) % 60, nom: 'minutes' }, 'min']], long: 2, piste: 'Ajoute les heures, puis les minutes de tes sauts.' }, g); } });
  };

  /* ---------- le robot qui répète ---------- */
  var FL = { a: 'M12 20V5M5 12l7-7 7 7', g: 'M20 19v-6a5 5 0 0 0-5-5H5M10 3L5 8l5 5', d: 'M4 19v-6a5 5 0 0 1 5-5h10M14 3l5 5-5 5' }, DITS = { a: 'Avancer', g: 'Tourner à gauche', d: 'Tourner à droite' };
  G.fleche = function (c) { return '<svg viewBox="0 0 24 24" class="fleche" aria-hidden="true"><path d="' + FL[c] + '"/></svg>'; };
  G.arrivee = function (X, q, corps, fois) { var r = q.depart.slice(), i; for (i = 0; i < corps.length * fois; i++) { r = X.pas(r, corps[i % corps.length]); if (r[0] < 0 || r[1] < 0 || r[0] >= q.l || r[1] >= q.h) return null; } return r; };
  G.boucle = function (z, vue, q, g) {
    var corps = q.libre ? [] : q.corps.slice(), n = q.foisFixe || 1, route = false, terrain, prog, m = function () { prog.innerHTML = '<div class="repete"><b>Répète ' + n + ' fois</b>' + (q.foisFixe ? '' : '<button type="button" data-k="n-" aria-label="Une fois de moins">−</button><button type="button" data-k="n+" aria-label="Une fois de plus">+</button>') + '</div><div class="programme">' + (corps.length ? corps.map(function (c) { return '<i>' + G.fleche(c) + '</i>'; }).join('') : '<em>Ce qu’il répète</em>') + '</div>'; ok.disabled = !corps.length; }, place = function (r) { terrain.innerHTML = g.X.plateau(q.l, q.h, r, q.but); };
    var partir = function (apres) { var r = q.depart.slice(), i = 0, T = corps.length * n; route = true; place(r); (function un() { if (i >= T) { route = false; apres(r); return; } var s = g.X.pas(r, corps[i % corps.length]); [].forEach.call(prog.querySelectorAll('i'), function (e, j) { e.classList.toggle('ici', j === i % corps.length); }); i++; if (s[0] < 0 || s[1] < 0 || s[0] >= q.l || s[1] >= q.h) { route = false; apres(null); return; } r = s; place(r); g.plusTard(un, 300); })(); };
    z.innerHTML = '<div class="terrain"></div><div class="droite2"><div></div>' + (q.libre ? '<div class="ordres">' + ['g', 'a', 'd'].map(function (c) { return '<button type="button" data-k="' + c + '" aria-label="' + DITS[c] + '">' + G.fleche(c) + '</button>'; }).join('') + '<button type="button" data-k="x" aria-label="Effacer le dernier ordre">⌫</button></div>' : '') + '</div>'; terrain = z.firstChild; prog = z.lastChild.firstChild;
    var ok = g.verifier(function () { if (route) return; ok.disabled = true; partir(function (r) { var bien = !!r && r[0] === q.but[0] && r[1] === q.but[1]; ok.disabled = false; g.juger(bien, function () { corps = q.corps.slice(); n = q.fois; m(); partir(function () { }); }, function () { g.plusTard(function () { place(q.depart); }, 900); }); if (!bien) g.conseil(r ? 'Le robot ne s’arrête pas sur le drapeau. Suis-le du doigt : que fait-il à chaque tour ?' : 'Le robot sort du terrain. Compte les cases d’un seul tour.'); }); }); ok.textContent = 'Partir'; place(q.depart); m();
    g.toucher(z.lastChild, function (k) { if (route) return; if (k[0] === 'n') n = borne(n + (k[1] === '+' ? 1 : -1), 1, 6); else if (k === 'x') corps.pop(); else if (corps.length < 4) corps.push(k); g.tic(); m(); });
  };

  /* ---------- perpendiculaire, parallèle ---------- */
  G.pivoter = function (z, vue, q, g) {
    var a = q.depart, outil = false, boite, W = 320, H = 200, C = [160, 150], A = q.point, R = Math.PI / 180, but = (q.droite + (q.sorte === 'perp' ? 90 : 0)) % 180;
    var bord = function (p, t, c, nom) { var u = bout(p[0], p[1], 400, t), v = bout(p[0], p[1], 400, t + 180); return '<line x1="' + u[0] + '" y1="' + u[1] + '" x2="' + v[0] + '" y2="' + v[1] + '" stroke="' + c + '" stroke-width="5"/>' + nom; };
    var pied = function (p) { var ux = Math.cos(q.droite * R), uy = -Math.sin(q.droite * R), t = (p[0] - C[0]) * ux + (p[1] - C[1]) * uy; return [C[0] + t * ux, C[1] + t * uy]; };
    var m = function () { var s = bord(C, q.droite, '#2f8fd0', '') + bord(A, a, '#e2543b', ''); if (outil) { if (q.sorte === 'perp') { var P = pied(A), h = Math.hypot(A[0] - P[0], A[1] - P[1]) || 1, d = [(A[0] - P[0]) / h, (A[1] - P[1]) / h], ux = Math.cos(q.droite * R), uy = -Math.sin(q.droite * R); s += '<path class="outil" d="M' + P.join(' ') + 'L' + [P[0] + d[0] * 100, P[1] + d[1] * 100].join(' ') + 'L' + [P[0] + ux * 60, P[1] + uy * 60].join(' ') + 'z" fill="rgba(255,190,60,.7)" stroke="#a87512" stroke-width="2"/>'; } else [-70, 70].forEach(function (t) { var X = [A[0] + t * Math.cos(a * R), A[1] - t * Math.sin(a * R)], P2 = pied(X); s += '<g class="outil">' + trait(X[0], X[1], P2[0], P2[1], '#a87512', 5) + mot((X[0] + P2[0]) / 2 + (t < 0 ? -20 : 20), (X[1] + P2[1]) / 2 + 5, Math.round(Math.hypot(X[0] - P2[0], X[1] - P2[1]) / 2), 17, '#7a5a12') + '</g>'; }); } boite.innerHTML = '<svg viewBox="0 0 ' + W + ' ' + H + '" aria-hidden="true" stroke-linecap="round" stroke-linejoin="round">' + s + '<circle cx="' + A[0] + '" cy="' + A[1] + '" r="7" fill="#fff" stroke="' + E + '" stroke-width="3"/>' + mot(A[0] - 18, A[1] - 9, 'A', 19) + '</svg>'; };
    z.innerHTML = '<div class="tout"></div><div class="reglages"><div class="outils"><button type="button" data-k="5" aria-label="Tourner vers la gauche">↺</button><b>Tourne la rouge</b><button type="button" data-k="-5" aria-label="Tourner vers la droite">↻</button></div><button type="button" class="reprendre" data-k="o">' + (q.sorte === 'perp' ? 'Poser l’équerre' : 'Mesurer l’écart') + '</button></div>'; boite = z.firstChild; m();
    g.verifier(function () { var bien = a === but; g.juger(bien, function () { a = but; outil = true; m(); }); if (!bien) { outil = true; m(); g.conseil(q.sorte === 'perp' ? 'L’équerre est posée : la droite rouge doit suivre son bord.' : 'Les deux écarts ne sont pas pareils : les droites finiraient par se croiser. Tourne jusqu’à avoir le même écart partout.'); } });
    g.toucher(z.lastChild, function (k) { if (k === 'o') outil = !outil; else a = (a + +k + 180) % 180; g.tic(); m(); }); tirer(boite, g, function (x, y) { if (Math.hypot(x - A[0], y - A[1]) < 25) return; var b = (Math.round(Math.atan2(A[1] - y, x - A[0]) / R / 5) * 5 + 360) % 180; if (b !== a) { a = b; m(); } });
  };

  G.reflet = function (z, vue, q, g) {
    var t = [], pris = -1, m = function () {
      var d = G.quadrillage(q.l, q.h, t, true, pris, '#e2543b'), i = d.indexOf('<g class="cible'), p = function (x) { return (24 + x % q.l * 48) + ' ' + (24 + Math.floor(x / q.l) * 48); };
      z.innerHTML = d.slice(0, i) + q.deja.map(function (x) { return '<path class="fait" d="M' + p(x[0]) + 'L' + p(x[1]) + '" stroke="#2b3358" stroke-width="6"/>'; }).join('') + '<path class="axe" d="M6 ' + (24 + q.axe * 48) + 'h' + (q.l * 48 - 12) + '" stroke="#e2543b" stroke-width="3" stroke-dasharray="9 7"/>' + d.slice(i) + G.signe('x', 'Effacer le dernier trait', !(t.length || pris >= 0)); var b = document.getElementById('ok'); if (b) b.disabled = !t.length;
    };
    g.verifier(function () { var c = G.morceaux(q.l, q.deja), a = G.morceaux(q.l, t).filter(function (x) { return c.indexOf(x) < 0; }), b = G.morceaux(q.l, q.modele), bien = a.join() === b.join(); g.juger(bien, function () { t = q.modele.slice(); pris = -1; m(); }); if (!bien) g.conseil(b.some(function (x) { return a.indexOf(x) < 0; }) ? 'Il manque un trait. Compte les carreaux entre chaque sommet et l’axe.' : 'Il y a un trait de trop. Imagine que tu plies sur l’axe rouge.'); }); m();
    g.toucher(z, function (k) { if (k === 'x') { if (pris >= 0) pris = -1; else t.pop(); } else if (pris < 0) pris = +k; else { if (pris !== +k) t.push([pris, +k]); pris = -1; } g.tic(); m(); });
  };

  /* ---------- le sac et le hasard ---------- */
  // la règle : ce que le sac doit donner. [mot] ou ['sur', n, d]
  G.sacJuste = function (regle, r, b) { var t = r + b; if (!t) return false; return regle[0] === 'egal' ? r === b : regle[0] === 'impossible' ? !r : regle[0] === 'certain' ? !b : regle[0] === 'plus' ? r > b && b > 0 : regle[0] === 'moins' ? r < b && r > 0 : r * regle[2] === t * regle[1]; };
  G.sac = function (z, vue, q, g) {
    var n = [0, 0], tire = null, m = function () {
      var s = '', i, t = []; for (i = 0; i < n[0]; i++) t.push('#e2543b'); for (i = 0; i < n[1]; i++) t.push('#2f8fd0'); t.forEach(function (c, i) { s += '<circle cx="' + (38 + i % 6 * 26) + '" cy="' + (110 - Math.floor(i / 6) * 26) + '" r="12" fill="' + c + '" stroke="' + E + '" stroke-width="2"/>'; });
      if (tire) s += [0, 1].map(function (i) { return '<rect x="230" y="' + (52 + i * 40) + '" width="' + Math.max(2, tire[i] * 4.4) + '" height="28" fill="' + ['#e2543b', '#2f8fd0'][i] + '" stroke="' + E + '" stroke-width="2"/>' + mot(236 + tire[i] * 4.4, 73 + i * 40, tire[i], 19, E, 'start'); }).join('') + mot(285, 34, '20 tirages', 17);
      z.innerHTML = '<div class="tout">' + g.X.svg(350, 140, '<path d="M30 28q-26 54-12 94 4 12 18 12h134q14 0 18-12 14-40-12-94z" fill="#f3e2bd" stroke="#a87512" stroke-width="3"/><path d="M26 28h154" stroke="#7a4a2a" stroke-width="7"/>' + s) + '</div><div class="reglages">' + compteur('0', n[0] + ' rouge' + (n[0] > 1 ? 's' : ''), 'Enlever une boule rouge', 'Mettre une boule rouge') + compteur('1', n[1] + ' bleue' + (n[1] > 1 ? 's' : ''), 'Enlever une boule bleue', 'Mettre une boule bleue') + '</div><button type="button" class="reprendre" data-k="t"' + (n[0] + n[1] ? '' : ' disabled') + '>Tirer 20 fois pour voir</button>'; var b = document.getElementById('ok'); if (b) b.disabled = !(n[0] + n[1]);
    };
    g.verifier(function () { var bien = G.sacJuste(q.veut, n[0], n[1]); g.juger(bien, function () { n = q.sol.slice(); tire = null; m(); }); if (!bien) g.conseil('Dans ton sac, il y a ' + pluriel(n[0], 'rouge') + ' sur ' + pluriel(n[0] + n[1], 'boule') + '. ' + q.piste); }); m();
    g.toucher(z, function (k) { if (k === 't') { tire = [0, 0]; for (var i = 0; i < 20; i++) tire[Math.random() * (n[0] + n[1]) < n[0] ? 0 : 1]++; g.coup(); } else { tire = null; n[+k[0]] = borne(n[+k[0]] + (k[1] === '+' ? 1 : -1), 0, 9); g.tic(); } m(); });
  };
  // ce que jeu.js ne doit pas prendre pour des façons de répondre
  G.interne = { borne: borne, pluriel: pluriel, compteur: compteur, touches: touches, trait: trait, mot: mot, tirer: tirer };      // pour gestes-cm2.js
  G.outils = ['signe', 'garderPlace', 'interne', 'centiemes', 'ecrit', 'lireTableau', 'dessinCarre', 'contour', 'relie', 'dessinAngle', 'rouler', 'fleche', 'arrivee', 'sacJuste', 'outils'];
})(typeof window === 'undefined' ? global : window);
