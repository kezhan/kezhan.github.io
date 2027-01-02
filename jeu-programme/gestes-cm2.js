/* Les gestes du CM2 : même forme que dans gestes-cm1.js. jeu.js leur passe la question q et ses outils g.
 * Les nombres à virgule sont gardés en millièmes, des entiers : 3,5 est 3500. Une question qui les emploie porte mil: true.
 * Beaucoup de gestes ont deux temps : on fait (dans le dessin), puis on écrit le nombre trouvé.
 *   decimal     bon, u, pieges [[millièmes, ce qu'on explique]] : écrire un nombre à virgule, jusqu'aux millièmes
 *   zoom        base, pas, fin (en millièmes), bon : choisir l'intervalle, zoomer, zoomer encore, puis planter le drapeau
 *   divise      n (le nombre écrit), d, bon : poser une division, la virgule comprise, en abaissant des zéros
 *   produit     a, b (écrits), bon : les lignes d'une multiplication posée, puis la place de la virgule
 *   pourcent    total, pct, bon, u : régler la jauge sur le pourcentage, puis écrire la quantité
 *   table       noms, depart [haut, bas en millièmes], but, ops, sol, bon : multiplier, diviser, ajouter des colonnes jusqu'au nombre cherché
 *   remplir     L, P, H, bon : remplir une boite de cubes d'un centimètre, puis écrire le volume
 *   batir       v, sol [L, P, H], H : construire un pavé d'un volume donné
 *   rapporteur  bon, tourne, depart : poser le rapporteur, lire l'angle
 *   tracerangle bon, depart : ouvrir un angle sur le rapporteur
 *   arcs        c, b, a (en centimètres) : construire un triangle au compas
 *   hauteur     x1, x2, sommet [x, y], tourne, depart : glisser l'équerre jusqu'à la hauteur
 *   chantier    l, h, pts [[nom, point]], etapes [['s' ou 'c', point, point]] : suivre un programme de construction
 *   arbre       listes, bon : trouver toutes les issues, sans en oublier
 *   niveler     noms, piles, bon : égaliser des piles (la moyenne)
 *   courbe      noms, valeurs, pas, u : placer les points d'une courbe
 *   condition   l, h, depart, but, rouges, bleues, sol [rouge, bleu] : un robot qui obéit à « si… alors »
 *   arpenter    n, vaut, u, bon : reporter le centimètre d'un plan, puis trouver la vraie distance
 *   partager2   n, d, total, u, bon : prendre une fraction d'une quantité
 *   roue        d, bon : faire rouler une roue d'un tour */
(function (monde) {
  'use strict';
  var G = monde.Gestes, I = G.interne, E = '#2b3358', N = '\u00a0', ROUGE = '#e2543b', BLEU = '#2f8fd0', borne = I.borne, trait = I.trait, mot = I.mot, tirer = I.tirer, touches = I.touches, compteur = I.compteur, pluriel = I.pluriel, RAD = Math.PI / 180;
  function f1(x) { return +x.toFixed(1); }

  /* ---------- les millièmes ---------- */
  function virguleEcrite() { return monde.Langues && monde.Langues.active ? monde.Langues.t('0,5').charAt(1) : ','; }      // dans une autre langue, la virgule toute seule est un point : 2.5
  G.milliemes = function (t) { var m = /^(\d+)(?:,(\d{0,3}))?$/.exec(String(t).replace(/\u00a0/g, '')); return m ? +m[1] * 1000 + +((m[2] || '') + '000').slice(0, 3) : NaN; };
  G.ecritM = function (n, u) { var e = Math.floor(n / 1000), d = String(n % 1000 + 1000).slice(1).replace(/0+$/, ''); if (u === '€' && d.length === 1) d += '0'; return String(e).replace(/\B(?=(\d{3})+$)/g, N) + (d ? ',' + d : ''); };
  function pave(z, u, g, fait) {
    var v = '', ecran, ok, m = function () { ecran.textContent = v.replace(/^\d+/, function (x) { return x.replace(/\B(?=(\d{3})+$)/g, N); }).replace(/,$/, virguleEcrite()); ok.disabled = !v; }, valide = function () { if (g.actif() && !ok.disabled) fait(G.milliemes(v)); };
    var frappe = function (t) { if (!g.actif()) return; if (t === 'e') v = v.slice(0, -1); else if (t === 'v') { if (v.indexOf(',') < 0) v = (v || '0') + ','; } else { var p = v.split(','); if (p[1] === undefined ? p[0].length < 6 : p[1].length < 3) v = v === '0' ? t : v + t; } g.tic(); m(); };
    z.innerHTML = '<p class="ecran"><output id="ecrit"></output>' + (u ? '<small>' + u + '</small>' : '') + '</p>' + touches(true); ecran = z.querySelector('#ecrit'); ok = z.querySelector('#ok');
    z.querySelector('.touches').addEventListener('click', function (ev) { var b = ev.target.closest('button'); if (!b) return; if (b === ok) valide(); else frappe(b.dataset.t); });
    g.clavier.touche = function (ev) { if (!z.isConnected) return; if (/^\d$/.test(ev.key)) frappe(ev.key); else if (ev.key === ',' || ev.key === '.') frappe('v'); else if (ev.key === 'Backspace') frappe('e'); else if (ev.key === 'Enter' && document.activeElement && !document.activeElement.closest('button')) valide(); };
    m(); return { vider: function () { v = ''; m(); }, mettre: function (n) { v = G.ecritM(n, u).replace(/\u00a0/g, ''); m(); } };
  }
  // écrire la réponse, avec l'explication des erreurs attendues
  function ecrire(z, q, g, avant, montre) {
    var c = pave(z, q.u, g, function (n) { var bien = n === q.bon, p = (q.pieges || []).filter(function (x) { return x[0] === n; })[0]; g.juger(bien, function () { c.mettre(q.bon); if (montre) montre(); }, function () { c.vider(); }); if (!bien) { var t = p ? p[1] : avant && avant(n) || q.piste; if (t) g.conseil(t); } }); return c;
  }
  G.decimal = function (z, vue, q, g) { ecrire(z, q, g); };
  // la scène des gestes à deux temps : le dessin, puis les boutons à côté
  function scene(z, g, boutons) { g.clavier.touche = null; z.innerHTML = '<div class="tout"></div><div class="cote">' + boutons + '</div>'; return z.firstChild; }
  // le deuxième temps : les boutons laissent la place au clavier
  function puis(z, q, g, note, avant, montre) { var ok = document.querySelector('#bas #ok'), c = z.querySelector('.cote'), d; if (ok) ok.remove(); c.className = 'cote ecrit2'; c.innerHTML = '<p class="etape">' + note + '</p><div></div>'; d = c.lastChild; return ecrire(d, q, g, avant, montre); }
  function boutons(t) { return '<div class="outils">' + t.map(function (b) { return '<button type="button" data-k="' + b[0] + '" aria-label="' + b[2] + '">' + b[1] + '</button>'; }).join('') + '</div>'; }
  function outil(moins, nom, plus) { return '<div class="outils"><button type="button" data-k="' + moins[0] + '" aria-label="' + moins[2] + '">' + moins[1] + '</button><b>' + nom + '</b><button type="button" data-k="' + plus[0] + '" aria-label="' + plus[2] + '">' + plus[1] + '</button></div>'; }

  /* ---------- la droite qui grossit ---------- */
  G.zoom = function (z, vue, q, g) {
    var L = 440, X0 = 30, W = 38, pile, i, ok, boite, haut = function () { return pile[pile.length - 1]; }, dernier = function () { return haut()[1] === q.fin; };
    var m = function () {
      var b = haut(), s = '', j, x; if (!dernier()) s += '<rect class="fenetre" x="' + (X0 + i * W) + '" y="34" width="' + W + '" height="52" rx="6" fill="#ffd97a" stroke="#a87512" stroke-width="3"/>'; s += trait(12, 74, L - 12, 74, E, 4);
      for (j = 0; j <= 10; j++) { x = X0 + j * W; s += trait(x, j % 5 ? 64 : 56, x, j % 5 ? 84 : 92, E, j % 5 ? 2.5 : 4) + (j % 10 ? '' : mot(x, 114, G.ecritM(b[0] + j * b[1]), 19)); }
      if (dernier()) { x = X0 + i * W; s += '<g class="curseur">' + trait(x, 74, x, 14, ROUGE, 4) + '<path d="M' + x + ' 8h' + (x > L - 60 ? -34 : 34) + 'v24h' + (x > L - 60 ? 34 : -34) + 'z" fill="' + ROUGE + '"/><circle cx="' + x + '" cy="74" r="6" fill="' + ROUGE + '"/></g>'; }
      boite.innerHTML = g.X.svg(L, 122, s); var c = z.querySelector('.cote'); c.innerHTML = outil(['-1', '←', 'Vers la gauche'], dernier() ? 'le drapeau' : 'la loupe', ['1', '→', 'Vers la droite']) + (pile.length > 1 ? G.signe('r', 'Reculer d’un zoom') : ''); if (ok) ok.textContent = dernier() ? 'Vérifier' : 'Zoomer';
    }, montre = function () { pile = [[q.base, q.pas]]; while (!dernier()) avance(Math.floor((q.bon - haut()[0]) / haut()[1])); i = Math.round((q.bon - haut()[0]) / q.fin); m(); }, avance = function (j) { pile.push([haut()[0] + j * haut()[1], haut()[1] / 10]); };
    boite = scene(z, g, ''); pile = [[q.base, q.pas]]; i = 0;
    ok = g.verifier(function () {
      if (!dernier()) { avance(i); i = 0; g.coup(); m(); return; }
      var b = haut(), la = b[0] + i * b[1], bien = la === q.bon; g.juger(bien, montre); if (!bien) g.conseil(q.bon < b[0] || q.bon > b[0] + 10 * b[1] ? 'Ici, la droite va de ' + G.ecritM(b[0]) + ' à ' + G.ecritM(b[0] + 10 * b[1]) + '. Ton nombre n’y est pas : recule d’un zoom.' : 'Ton drapeau est sur ' + G.ecritM(la) + '. Un petit trait vaut ' + G.ecritM(b[1]) + '.');
    }); m();
    g.toucher(z.querySelector('.cote'), function (k) { if (k === 'r') { var b = pile.pop(); i = Math.round((b[0] - haut()[0]) / haut()[1]); } else i = borne(i + +k, 0, dernier() ? 10 : 9); g.tic(); m(); });
    tirer(boite, g, function (x) { var j = borne(dernier() ? Math.round((x - X0) / W) : Math.floor((x - X0) / W), 0, dernier() ? 10 : 9); if (j !== i) { i = j; m(); } });
  };

  /* ---------- la division avec une virgule ---------- */
  G.divise = function (z, vue, q, g) {
    var S = q.n.replace(',', ''), ent = (q.n + ',').indexOf(','), i, p, quot, lignes, virg, c, boite, suite, note = '';
    var chiffre = function (j) { return j < S.length ? S[j] : '0'; }, depart = function () { i = 0; p = +S[0]; while (p < q.d && i < ent - 1) { i++; p = p * 10 + +S[i]; } quot = ''; lignes = []; virg = false; c = null; };
    var reste = function () { return p - c * q.d; }, fini = function () { return i >= S.length - 1 && reste() === 0; }, avance = function () { lignes.push([p, c * q.d, reste()]); quot += c; p = reste() * 10 + +chiffre(++i); c = null; }, faut = function () { return i === ent - 1 && !virg; };
    var m = function () {
      var r = c === null ? null : reste(), h = ''; for (var j = 0; j < Math.max(S.length, i + 1); j++) h += (j === ent ? '<i class="pris">' + virguleEcrite() + '</i>' : '') + '<i class="' + (j <= i ? 'pris' : '') + (j >= S.length ? ' ajout' : '') + '">' + chiffre(j) + '</i>';
      boite.innerHTML = '<div class="potence"><div class="gauche"><p class="dividende">' + h + '</p><ol>' + lignes.slice(-4).map(function (x) { return '<li>' + x[0] + ' − ' + x[1] + ' = <b>' + x[2] + '</b></li>'; }).join('') + '</ol></div><div class="droite"><p>' + q.d + '</p><p class="quotient">' + quot + (virg === 'avant' ? '<u>' + (c === null ? '?' : c) + '</u>' + virguleEcrite() : '<u>' + (c === null ? '?' : c) + '</u>') + '</p></div></div><p class="etape">' + (note || 'Dans ' + p + ', combien de fois ' + q.d + ' ?') + (r === null ? '' : ' <b class="' + (r < 0 || r >= q.d ? 'trop' : '') + '">' + c + ' × ' + q.d + ' = ' + c * q.d + (r < 0 ? ', c’est trop' : ', il reste ' + r) + '</b>') + '</p>';
      suite.disabled = c === null; suite.textContent = c !== null && r >= 0 && r < q.d && fini() ? 'Vérifier' : i + 1 < S.length ? 'Abaisser le ' + S[i + 1] : 'Abaisser un zéro';
    }, tout = function () { note = ''; depart(); for (var t = 0; t < 12; t++) { c = Math.floor(p / q.d); if (fini()) break; if (i === ent - 1) virg = 'avant'; avance(); if (virg === 'avant') { quot += ','; virg = true; } } m(); };
    g.clavier.touche = null; z.innerHTML = '<div class="tout"></div><div class="cote"><div class="touches cinq">' + [1, 2, 3, 4, 5, 6, 7, 8, 9, 0].map(function (t) { return '<button type="button" data-t="' + t + '">' + t + '</button>'; }).join('') + '<button type="button" class="virgule2" data-t="v">' + virguleEcrite() + ' <span>virgule</span></button></div></div>'; boite = z.firstChild; depart();
    suite = g.verifier(function () {
      var r = reste(); note = '';
      if (r < 0 || r >= q.d) { var dit = r < 0 ? c + ' × ' + q.d + ' = ' + c * q.d + ', c’est plus que ' + p + '. Prends un chiffre plus petit.' : 'Il reste ' + r + ' : on peut encore prendre ' + q.d + '. Prends un chiffre plus grand.'; g.juger(false, tout); g.conseil(dit); return; }
      if (fini()) { g.juger(true, tout); return; }
      if (faut()) { g.juger(false, tout); g.conseil('Tu as fini de partager les unités. Avant d’abaisser les dixièmes, pose la virgule dans le quotient.'); return; }
      var v = virg === 'avant'; avance(); if (v) { quot += ','; virg = true; } g.tic(); m();
    }); m();
    g.clavier.touche = function (ev) { if (!z.isConnected) return; var b = /^\d$/.test(ev.key) ? ev.key : ev.key === ',' || ev.key === '.' ? 'v' : ''; if (b) z.querySelector('[data-t="' + b + '"]').click(); };
    z.lastChild.addEventListener('click', function (ev) { var b = ev.target.closest('button'); if (!b || !g.actif()) return; note = ''; if (b.dataset.t === 'v') { if (virg) return; if (i === ent - 1 && c !== null && reste() >= 0 && reste() < q.d) virg = 'avant'; else note = i < ent - 1 || i === ent - 1 ? 'Pas encore : la virgule vient quand on a fini de partager les unités.' : ''; } else c = +b.dataset.t; g.tic(); m(); });
  };

  /* ---------- la multiplication posée, et sa virgule ---------- */
  G.produit = function (z, vue, q, g) {
    var A = q.a.replace(',', ''), B = q.b.replace(',', ''), dec = function (t) { return (t.split(',')[1] || '').length; }, D = dec(q.a) + dec(q.b), na = +A, L = B.split('').reverse().map(function (x, j) { return [na * +x * Math.pow(10, j), +x, j]; }), T = na * +B, but = L.map(function (x) { return x[0]; }), ecrits = [], v = '', place = 0, boite, cote; if (L.length > 1) but.push(T);
    var tete = function (t, c) { return '<p class="' + (c || '') + '">' + t + '</p>'; }, etape = function () { return ecrits.length; };
    var m = function () {
      var n = etape(), h = '<div class="pose2">' + tete(q.a) + tete('<span>×</span> ' + q.b, 'trait'), chiffres = String(T); while (chiffres.length < D + 1) chiffres = '0' + chiffres;
      but.forEach(function (x, j) { var der = L.length > 1 && j === L.length, t = j < n ? String(ecrits[j]) : j === n ? v : ''; if (j === but.length - 1 && n === but.length && D) t = chiffres.slice(0, chiffres.length - place) + '<s>' + virguleEcrite() + '</s>' + chiffres.slice(chiffres.length - place); h += tete((L.length > 1 && !der ? '<small>' + q.a.replace(',', '') + ' × ' + L[j][1] * Math.pow(10, j) + '</small>' : '') + (der ? '<span>+</span>' : '') + '<b class="' + (j === n ? 'ici' : '') + '">' + (t || N) + '</b>', der ? 'dessus' : ''); }); boite.innerHTML = h + '</div>';
      if (n < but.length) { var o = z.querySelector('#ok'); if (o) o.disabled = !v; }
    }, glisse = function () {
      cote.innerHTML = '<p class="etape">Où va la virgule ?</p>' + outil(['1', '←', 'Virgule vers la gauche'], 'la virgule', ['-1', '→', 'Virgule vers la droite']); m();
      g.verifier(function () { var bien = place === D; g.juger(bien, function () { place = D; m(); }); if (!bien) g.conseil(place ? 'Compte les chiffres après la virgule dans ' + q.a + ' et dans ' + q.b + ' : il y en a ' + D + ' en tout. Le résultat en a autant.' : 'Sans virgule, le résultat est beaucoup trop grand. Fais un ordre de grandeur : ' + q.a + ' × ' + q.b + '.'); });
    }, montre = function () { ecrits = but.slice(); place = D; m(); };
    g.clavier.touche = null; z.innerHTML = '<div class="tout"></div><div class="cote"><p class="etape">' + (D ? 'Calcule d’abord sans la virgule.' : 'Une ligne après l’autre.') + '</p>' + touches(false) + '</div>'; boite = z.firstChild; cote = z.lastChild; m();
    var frappe = function (t) { if (t === 'e') v = v.slice(0, -1); else if (v.length < 6) v = v === '0' ? t : v + t; g.tic(); m(); }, valide = function () {
      var n = etape(), x = +v, bon = but[n]; if (x === bon) { ecrits.push(x); v = ''; if (n < but.length - 1) { g.tic(); m(); return; } if (D) { g.tic(); g.clavier.touche = null; glisse(); return; } g.juger(true, montre); return; }
      v = ''; g.juger(false, montre, m); var j = L[n]; g.conseil(!j ? 'Additionne les deux lignes : ' + ecrits.join(' + ') + '.' : j[2] && x === na * j[1] ? 'Ici, on multiplie par ' + j[1] * 10 + ', pas par ' + j[1] + ' : la ligne finit par un zéro.' : 'Reprends cette ligne : ' + na + ' × ' + j[1] + (j[2] ? ', puis un zéro à la fin.' : '. N’oublie pas les retenues.'));
    };
    cote.addEventListener('click', function (ev) { var b = ev.target.closest('.touches button'); if (!b || !g.actif()) return; if (b.id === 'ok') valide(); else frappe(b.dataset.t); });
    g.clavier.touche = function (ev) { if (!z.isConnected || !g.actif()) return; if (/^\d$/.test(ev.key)) frappe(ev.key); else if (ev.key === 'Backspace') frappe('e'); else if (ev.key === 'Enter' && v && !document.activeElement.closest('button')) valide(); };
    g.toucher(cote, function (k) { place = borne(place + +k, 0, Math.max(String(T).length, D + 1) - 1); g.tic(); m(); });
  };

  /* ---------- la jauge des pourcentages ---------- */
  G.pourcent = function (z, vue, q, g) {
    var p = 0, X0 = 30, W = 380, boite, fait = false, m = function () {
      var s = '<rect x="' + X0 + '" y="42" width="' + W + '" height="46" rx="8" fill="#fff" stroke="' + E + '" stroke-width="3"/><rect class="niveau" x="' + X0 + '" y="42" width="' + f1(W * p / 100) + '" height="46" rx="8" fill="#7ed0a0" stroke="' + E + '" stroke-width="3"/>', j, x; for (j = 0; j <= 20; j++) { x = X0 + j * W / 20; s += trait(f1(x), j % 2 ? 80 : 72, f1(x), 88, E, j % 10 ? 1.5 : 3); if (j % 10 === 0) s += mot(x, 30, j * 5 + N + '%', 18); }
      s += mot(X0 + W, 112, q.total + N + q.u, 18, E, 'middle') + '<path d="M' + f1(X0 + W * p / 100) + ' 90l-10 17h20z" fill="' + ROUGE + '"/>' + (fait ? mot(f1(X0 + W * p / 100), 126, '?', 20, ROUGE) : ''); boite.innerHTML = g.X.svg(440, 130, s);
    }, second = function () { fait = true; p = q.pct; m(); return puis(z, q, g, q.pct + N + '% de ' + q.total + N + q.u + ', cela fait…'); };
    boite = scene(z, g, outil(['-10', '−', 'Baisser de dix'], 'dix de plus', ['10', '+', 'Monter de dix']) + outil(['-5', '−', 'Baisser de cinq'], 'cinq de plus', ['5', '+', 'Monter de cinq'])); m();
    g.verifier(function () { if (p === q.pct) { g.tic(); second(); return; } g.juger(false, function () { second().mettre(q.bon); }); g.conseil('Ta jauge est à ' + p + ' %. Toute la barre fait 100 %, la moitié 50 %. Un petit trait vaut 5 %.'); });
    g.toucher(z.lastChild, function (k) { if (fait) return; p = borne(p + +k, 0, 100); g.tic(); m(); }); tirer(boite, g, function (x) { if (fait) return; var n = borne(Math.round((x - X0) / W * 20) * 5, 0, 100); if (n !== p) { p = n; m(); } });
  };

  /* ---------- le tableau où l'on multiplie des colonnes ---------- */
  // une étape : « ×3 », « ÷2 », « +1 » (ajouter la première colonne)
  G.colonne = function (v, op, premier) { var n = +op.slice(1); return op[0] === '×' ? v * n : op[0] === '÷' ? v / n : v + premier; };
  G.table = function (z, vue, q, g) {
    var pas = [], fait = false, boite, note, hauts = function () { return pas.reduce(function (t, o) { return t.concat(G.colonne(t[t.length - 1], o, q.depart[0])); }, [q.depart[0]]); }, dire = function (o) { return o[0] === '+' ? '+ 1<sup>re</sup> colonne' : o[0] + ' ' + o.slice(1); };
    var m = function (fin) { var h = hauts(); boite.innerHTML = '<table class="proportion' + (h.length > 2 ? ' serre' : '') + '"><tr><th>' + q.noms[0] + '</th>' + h.map(function (x, i) { return (i ? '<td class="op">' + dire(pas[i - 1]) + '</td>' : '') + '<td' + (x === q.but ? ' class="but"' : '') + '>' + G.ecritM(x * 1000) + '</td>'; }).join('') + '</tr><tr><th>' + q.noms[1] + '</th>' + h.map(function (x, i) { return (i ? '<td class="op">' + dire(pas[i - 1]) + '</td>' : '') + '<td>' + (i ? fin && i === h.length - 1 ? G.ecritM(q.bon, q.u) : '?' : G.ecritM(q.depart[1], q.u)) + '</td>'; }).join('') + '</tr></table>'; };
    var second = function () { fait = true; m(); return puis(z, q, g, 'Fais la même chose en bas.', null, function () { m(true); }); }, texte = function () { return 'En haut, arrive à ' + q.but + '.'; };
    boite = scene(z, g, '<p class="etape"></p><div class="ordres">' + q.ops.map(function (o) { return '<button type="button" class="saut' + (o[0] === '+' ? ' large2' : '') + '" data-k="' + o + '" aria-label="' + (o[0] === '+' ? 'Ajouter la première colonne' : (o[0] === '×' ? 'Multiplier par ' : 'Diviser par ') + o.slice(1)) + '">' + dire(o) + '</button>'; }).join('') + '<button type="button" data-k="x" aria-label="Effacer la dernière colonne">⌫</button></div>'); note = z.querySelector('.etape'); note.textContent = texte(); m();
    g.toucher(z.lastChild, function (k) {
      if (fait) return; note.textContent = texte(); var h = hauts(), n; if (k === 'x') pas.pop(); else { n = G.colonne(h[h.length - 1], k, q.depart[0]); if (n % 1) { note.textContent = h[h.length - 1] + ' ne se partage pas exactement par ' + k.slice(1) + '.'; g.coup(); return; } if (n > 200 || pas.length > 2) { note.textContent = 'C’est trop loin. Efface, et cherche plus court.'; g.coup(); return; } pas.push(k); } g.tic(); m(); if (n === q.but) second();
    });
  };

  /* ---------- le volume : des cubes d'un centimètre ---------- */
  G.dessinPave = function (X, L, P, H, n) {
    var a = Math.min(26, 300 / ((L + P) * 0.87), 190 / ((L + P) / 2 + H)), ux = a * 0.87, uy = a / 2, ox = P * ux + 6, oy = H * a + 6, p = function (x, y, h) { return f1(ox + (x - y) * ux) + ' ' + f1(oy + (x + y) * uy - h * a); }, s = '', face = function (t, c, w) { return '<path d="M' + t.map(function (v) { return p(v[0], v[1], v[2]); }).join('L') + 'z" fill="' + c + '" stroke="' + E + '" stroke-width="' + (w || 1.4) + '"/>'; };
    s += face([[0, 0, 0], [L, 0, 0], [L, P, 0], [0, P, 0]], '#eef3fa', 1.5) + '<path d="M' + p(0, 0, 0) + 'L' + p(0, 0, H) + 'M' + p(0, 0, H) + 'L' + p(L, 0, H) + 'M' + p(0, 0, H) + 'L' + p(0, P, H) + '" fill="none" stroke="#8796b3" stroke-width="2" stroke-dasharray="5 5"/>';
    for (var i = 0; i < n; i++) { var x = i % L, y = Math.floor(i / L) % P, h = Math.floor(i / (L * P)); s += '<g class="cube">' + face([[x, y + 1, h], [x + 1, y + 1, h], [x + 1, y + 1, h + 1], [x, y + 1, h + 1]], '#f2a52b') + face([[x + 1, y, h], [x + 1, y + 1, h], [x + 1, y + 1, h + 1], [x + 1, y, h + 1]], '#d6861a') + face([[x, y, h + 1], [x + 1, y, h + 1], [x + 1, y + 1, h + 1], [x, y + 1, h + 1]], '#ffd97a') + '</g>'; }
    s += '<path class="boite" d="M' + p(L, 0, H) + 'L' + p(L, P, H) + 'L' + p(0, P, H) + 'M' + p(L, P, H) + 'L' + p(L, P, 0) + 'M' + p(L, 0, H) + 'L' + p(L, 0, 0) + 'L' + p(L, P, 0) + 'L' + p(0, P, 0) + 'L' + p(0, P, H) + '" fill="none" stroke="' + E + '" stroke-width="2.5"/>'; return X.svg(Math.ceil((L + P) * ux + 12), Math.ceil((L + P) * uy + H * a + 12), s);
  };
  G.remplir = function (z, vue, q, g) {
    var n = 0, T = q.L * q.P * q.H, B = [[1, 'un cube'], [q.L, 'une rangée'], [q.L * q.P, 'une couche']], boite, fait = false, m = function () { boite.innerHTML = g.X.svg ? G.dessinPave(g.X, q.L, q.P, q.H, n) : ''; }, second = function () { fait = true; n = T; m(); return puis(z, q, g, 'C’est plein ! Combien de cubes de 1' + N + 'cm³' + N + '?', function (x) { return x === (q.L + q.P + q.H) * 1000 ? 'Tu as additionné les trois longueurs. Compte plutôt les cubes d’une couche, puis les couches.' : ''; }); };
    boite = scene(z, g, '<p class="etape">Remplis la boite.</p><div class="ordres">' + B.map(function (b) { return '<button type="button" class="saut large2" data-k="' + b[0] + '" data-quoi="' + b[1] + '">+ ' + b[1] + '</button>'; }).join('') + '<button type="button" data-k="x" aria-label="Vider la boite">⌫</button></div>'); m();
    g.toucher(z.lastChild, function (k) { if (fait) return; if (k === 'x') n = 0; else if (n + +k > T) { z.querySelector('.etape').textContent = 'Ça déborde. Prends plus petit.'; g.coup(); return; } else n += +k; z.querySelector('.etape').textContent = n === T ? '' : 'Remplis la boite.'; g.tic(); m(); if (n === T) second(); });
  };
  G.batir = function (z, vue, q, g) {
    var d = [1, 1, q.H || 1], M = 6, boite, noms = ['longueur', 'largeur', 'hauteur'], m = function () { boite.innerHTML = G.dessinPave(g.X, d[0], d[1], d[2], d[0] * d[1] * d[2]); z.lastChild.innerHTML = noms.map(function (x, i) { return i === 2 && q.H ? '<p class="fixe">hauteur : ' + q.H + ' cm</p>' : compteur(String(i), x + ' ' + d[i] + ' cm', 'Diminuer la ' + x, 'Augmenter la ' + x); }).join(''); };
    boite = scene(z, g, ''); m();
    g.verifier(function () { var v = d[0] * d[1] * d[2], bien = v === q.v; g.juger(bien, function () { d = q.sol.slice(); m(); }); if (!bien) g.conseil('Ton pavé a ' + d[0] + ' × ' + d[1] + ' = ' + pluriel(d[0] * d[1], 'cube') + ' par couche, et ' + pluriel(d[2], 'couche') + ' : ' + v + ' cm³. Il faut ' + q.v + ' cm³.'); });
    g.toucher(z.lastChild, function (k) { var i = +k[0]; d[i] = borne(d[i] + (k[1] === '+' ? 1 : -1), 1, M); g.tic(); m(); });
  };

  /* ---------- le rapporteur ---------- */
  function au(x, y, L, a) { return [f1(x + L * Math.cos(a * RAD)), f1(y - L * Math.sin(a * RAD))]; }
  // le rapporteur, posé sur (x, y) : 0 à droite sur la graduation du bord, 0 à gauche sur l'autre
  G.dessinRapporteur = function (x, y, R, tourne) {
    var s = '<path d="M' + (x - R) + ' ' + y + 'A' + R + ' ' + R + ' 0 0 1 ' + (x + R) + ' ' + y + 'v10H' + (x - R) + 'z" fill="#cfe8fb" fill-opacity=".62" stroke="' + BLEU + '" stroke-width="2"/>', a, p, t; for (a = 0; a <= 180; a += 5) { p = au(x, y, R, a); t = au(x, y, R - (a % 10 ? 6 : 11), a); s += trait(p[0], p[1], t[0], t[1], '#1f5c8a', a % 90 ? 1.3 : 2.6); if (a % 20 === 0) { p = au(x, y, R - 20, a); s += '<g transform="rotate(' + (90 - a) + ' ' + p[0] + ' ' + p[1] + ')">' + mot(p[0], p[1] + 4, a, 12, '#1f3d63') + '</g>'; p = au(x, y, R - 36, a); s += '<g transform="rotate(' + (90 - a) + ' ' + p[0] + ' ' + p[1] + ')">' + mot(p[0], p[1] + 4, 180 - a, 10.5, '#8a5a10') + '</g>'; } }
    return '<g class="rapporteur" data-tourne="' + tourne + '" transform="rotate(' + -tourne + ' ' + x + ' ' + y + ')">' + s + trait(x - 9, y, x + 9, y, '#1f5c8a', 2) + trait(x, y - 9, x, y + 9, '#1f5c8a', 2) + '</g>';
  };
  function angle(x, y, a, t, L, c) { var A = au(x, y, L, t), B = au(x, y, L, t + a); return '<path class="angle" data-a="' + a + '" data-b="' + t + '" d="M' + A.join(' ') + 'L' + x + ' ' + y + 'L' + B.join(' ') + '" fill="none" stroke="' + (c || ROUGE) + '" stroke-width="4"/>'; }
  G.rapporteur = function (z, vue, q, g) {
    var t = q.depart, X = 170, Y = 158, boite, m = function () { boite.innerHTML = g.X.svg(340, Math.max(204, Math.ceil(170 + 128 * Math.sin(q.tourne * RAD))), angle(X, Y, q.bon, q.tourne, 152) + G.dessinRapporteur(X, Y, 128, t)); };
    boite = scene(z, g, outil(['5', '↺', 'Tourner le rapporteur vers la gauche'], 'le rapporteur', ['-5', '↻', 'Tourner le rapporteur vers la droite']) + '<div class="pave3"></div>'); m();
    ecrire(z.querySelector('.pave3'), { bon: q.bon * 1000, u: '°' }, g, function (n) { return n === (180 - q.bon) * 1000 ? 'Tu as lu l’autre graduation. Cet angle est plus ' + (q.bon < 90 ? 'petit' : 'grand') + ' qu’un angle droit : il fait ' + (q.bon < 90 ? 'moins' : 'plus') + ' de 90°.' : t !== q.tourne && t + 180 !== q.tourne + q.bon ? 'Tourne d’abord le rapporteur : un des zéros doit être sur un côté de l’angle.' : 'Pars du zéro qui est posé sur un côté, et suis cette graduation jusqu’à l’autre côté.'; }, function () { t = q.tourne; m(); });
    g.toucher(z.querySelector('.outils'), function (k) { t = borne(t + +k, -40, 60); g.tic(); m(); });
  };
  G.tracerangle = function (z, vue, q, g) {
    var a = q.depart, X = 170, Y = 158, boite, m = function () { boite.innerHTML = g.X.svg(340, 178, G.dessinRapporteur(X, Y, 128, 0) + angle(X, Y, a, 0, 152)); };
    boite = scene(z, g, outil(['-30', '−', 'Fermer de trente degrés'], 'beaucoup', ['30', '+', 'Ouvrir de trente degrés']) + outil(['-5', '−', 'Fermer de cinq degrés'], 'un peu', ['5', '+', 'Ouvrir de cinq degrés'])); m();
    g.verifier(function () { var bien = a === q.bon; g.juger(bien, function () { a = q.bon; m(); }); if (!bien) g.conseil(a === 180 - q.bon ? 'Tu as suivi l’autre graduation. ' + q.bon + '°, c’est ' + (q.bon < 90 ? 'moins' : 'plus') + ' qu’un angle droit.' : 'Ton angle mesure ' + a + '°. Il est trop ' + (a < q.bon ? 'fermé' : 'ouvert') + '. Un petit trait vaut 5°.'); });
    g.toucher(z.lastChild, function (k) { a = borne(a + +k, 5, 175); g.tic(); m(); }); tirer(boite, g, function (x, y) { if (y > Y || Math.hypot(x - X, y - Y) < 20) return; var b = borne(Math.round(Math.atan2(Y - y, x - X) / RAD / 5) * 5, 5, 175); if (b !== a) { a = b; m(); } });
  };

  /* ---------- le triangle au compas ---------- */
  G.arcs = function (z, vue, q, g) {
    var r = [1, 1], U = 24, X = 60, Y = 176, boite, m = function () {
      var B = X + q.c * U, s = '', x, h; [[X, r[0], BLEU], [B, r[1], '#1f9d6b']].forEach(function (c) { var R = c[1] * U; s += '<path class="arc" data-r="' + c[1] + '" d="M' + (c[0] - R) + ' ' + Y + 'A' + R + ' ' + R + ' 0 0 1 ' + (c[0] + R) + ' ' + Y + '" fill="none" stroke="' + c[2] + '" stroke-width="2.5" stroke-dasharray="7 5"/>'; });
      x = (r[0] * r[0] - r[1] * r[1] + q.c * q.c) / (2 * q.c); h = r[0] * r[0] - x * x; if (h > 0.05) { h = Math.sqrt(h); var c = [f1(X + x * U), f1(Y - h * U)]; s += '<path class="triangle2" d="M' + X + ' ' + Y + 'L' + c.join(' ') + 'L' + B + ' ' + Y + '" fill="rgba(255,217,122,.6)" stroke="' + E + '" stroke-width="3.5"/><circle cx="' + c[0] + '" cy="' + c[1] + '" r="5" fill="' + ROUGE + '"/>' + mot(c[0], c[1] - 9, 'C', 18); }
      boite.innerHTML = g.X.svg(340, 202, s + trait(X, Y, B, Y, E, 5) + mot(X - 13, Y + 8, 'A', 18) + mot(B + 13, Y + 8, 'B', 18) + mot((X + B) / 2, Y + 21, q.c + N + 'cm', 16));
      z.lastChild.innerHTML = compteur('0', 'compas sur A : ' + r[0] + ' cm', 'Fermer le compas posé sur A', 'Ouvrir le compas posé sur A') + compteur('1', 'compas sur B : ' + r[1] + ' cm', 'Fermer le compas posé sur B', 'Ouvrir le compas posé sur B');
    }; boite = scene(z, g, ''); m();
    g.verifier(function () { var bien = r[0] === q.b && r[1] === q.a; g.juger(bien, function () { r = [q.b, q.a]; m(); }); if (!bien) g.conseil(r[0] === q.a && r[1] === q.b ? 'Les deux longueurs sont échangées. Le côté [AC] part de A : c’est le compas posé sur A.' : r[0] !== q.b ? 'Le compas posé sur A trace tous les points à la bonne distance de A. Regarde la longueur de [AC].' : 'Le compas posé sur A est bien ouvert. Regarde maintenant la longueur de [BC].'); });
    g.toucher(z.lastChild, function (k) { r[+k[0]] = borne(r[+k[0]] + (k[1] === '+' ? 1 : -1), 1, 9); g.tic(); m(); });
  };

  /* ---------- la hauteur, avec l'équerre ---------- */
  G.hauteur = function (z, vue, q, g) {
    var x = q.depart, Y = 150, boite, m = function () {
      var S = q.sommet, s = '<path d="M' + q.x1 + ' ' + Y + 'H' + q.x2 + 'L' + S.join(' ') + 'z" fill="#d9edc9" stroke="' + E + '" stroke-width="4"/>' + trait(20, Y, 320, Y, '#8796b3', 2, ' stroke-dasharray="6 6"') + '<path class="equerre" data-x="' + x + '" d="M' + x + ' ' + Y + 'V' + (S[1] - 14) + 'L' + (x + 62) + ' ' + Y + 'z" fill="rgba(255,190,60,.6)" stroke="#a87512" stroke-width="2.5"/>' + trait(x, Y, x, S[1] - 14, ROUGE, 4) + '<path d="M' + x + ' ' + (Y - 14) + 'h14v14" fill="none" stroke="#a87512" stroke-width="2"/><circle cx="' + S[0] + '" cy="' + S[1] + '" r="6" fill="#fff" stroke="' + E + '" stroke-width="3"/>' + mot(S[0] + (S[0] > x ? 16 : -16), S[1] - 4, 'A', 19);
      boite.innerHTML = g.X.svg(340, 190, '<g transform="rotate(' + (q.tourne || 0) + ' 170 95)">' + s + '</g>');
    }; boite = scene(z, g, outil(['-10', '←', 'Glisser l’équerre vers la gauche'], 'l’équerre', ['10', '→', 'Glisser l’équerre vers la droite'])); m();
    g.verifier(function () { var bien = x === q.sommet[0]; g.juger(bien, function () { x = q.sommet[0]; m(); }); if (!bien) g.conseil('La hauteur part du sommet A et arrive tout droit sur le côté d’en face, ou sur son prolongement. Le trait rouge ne passe pas encore par A.'); });
    g.toucher(z.lastChild, function (k) { x = borne(x + +k, 30, 310); g.tic(); m(); });
    tirer(boite, g, function (a, b) { var t = -(q.tourne || 0) * RAD, X = 170 + (a - 170) * Math.cos(t) - (b - 95) * Math.sin(t), n = borne(Math.round(X / 10) * 10, 30, 310); if (n !== x) { x = n; m(); } });
  };

  /* ---------- le programme de construction ---------- */
  G.memeFigure = function (a, b) { var c = function (t) { return t.map(function (e) { return e[0] === 's' ? 's' + Math.min(e[1], e[2]) + '-' + Math.max(e[1], e[2]) : 'c' + e[1] + '-' + e[2]; }).sort().join(); }; return c(a) === c(b); };
  G.chantier = function (z, vue, q, g) {
    var t = [], pris = -1, sorte = '', boite, P = 48, M = 24, xy = function (i) { return [M + i % q.l * P, M + Math.floor(i / q.l) * P]; };
    var m = function () {
      var s = '', i, ok; for (i = 0; i < q.l; i++) s += trait(M + i * P, 4, M + i * P, M * 2 + (q.h - 1) * P - 4, '#dbe5f1', 1.5); for (i = 0; i < q.h; i++) s += trait(4, M + i * P, M * 2 + (q.l - 1) * P - 4, M + i * P, '#dbe5f1', 1.5);
      t.forEach(function (e) { var a = xy(e[1]), b = xy(e[2]); s += e[0] === 's' ? trait(a[0], a[1], b[0], b[1], ROUGE, 5) : '<circle class="cercle2" cx="' + a[0] + '" cy="' + a[1] + '" r="' + f1(Math.hypot(a[0] - b[0], a[1] - b[1])) + '" fill="none" stroke="' + BLEU + '" stroke-width="5"/>'; });
      q.pts.forEach(function (p) { var a = xy(p[1]); s += '<g class="cible pt' + (pris === p[1] ? ' mis' : '') + '" data-k="' + p[1] + '" role="button" tabindex="0" aria-label="point ' + p[0] + '"><rect class="fond" x="' + (a[0] - 23) + '" y="' + (a[1] - 23) + '" width="46" height="46" rx="23"/><circle cx="' + a[0] + '" cy="' + a[1] + '" r="' + (pris === p[1] ? 9 : 5) + '"/>' + mot(a[0] + 13, Math.max(20, a[1] - 9), p[0], 18) + '</g>'; });
      boite.innerHTML = g.X.svg(M * 2 + (q.l - 1) * P, M * 2 + (q.h - 1) * P, s); [].forEach.call(z.querySelectorAll('.genre button'), function (b) { b.setAttribute('aria-pressed', b.dataset.k === sorte); }); z.querySelector('.etape').textContent = sorte === 's' ? 'Touche les deux bouts.' : sorte ? 'Touche le centre, puis un point du cercle.' : 'Choisis : segment ou cercle\u00a0?'; z.querySelector('.signe').disabled = !t.length && pris < 0; ok = document.getElementById('ok'); if (ok) ok.disabled = !t.length;
    };
    boite = scene(z, g, '<div class="genre"><button type="button" data-k="s">Segment</button><button type="button" data-k="c">Cercle</button></div><p class="etape"></p>' + G.signe('x', 'Effacer le dernier tracé'));
    g.verifier(function () { var bien = G.memeFigure(t, q.etapes), manque = q.etapes.filter(function (e) { return !t.some(function (f) { return G.memeFigure([e], [f]); }); })[0], nom = function (i) { return q.pts.filter(function (p) { return p[1] === i; })[0][0]; }; g.juger(bien, function () { t = q.etapes.slice(); pris = -1; m(); }); if (!bien) g.conseil(!manque ? 'Il y a un tracé de trop. Relis le programme, et efface-le.' : manque[0] === 's' ? 'Il manque le segment entre ' + nom(manque[1]) + ' et ' + nom(manque[2]) + '.' : t.some(function (f) { return f[0] === 'c' && f[1] === manque[2] && f[2] === manque[1]; }) ? 'Tu as échangé le centre et le point. Le centre, c’est là où se pose la pointe du compas : ' + nom(manque[1]) + '.' : 'Il manque un cercle : son centre est ' + nom(manque[1]) + ', et il passe par ' + nom(manque[2]) + '.'); }); m();
    g.toucher(z, function (k) { if (k === 's' || k === 'c') { sorte = k; pris = -1; } else if (k === 'x') { if (pris >= 0) pris = -1; else t.pop(); } else if (!sorte) return g.conseil('Choisis d’abord ce que tu traces : un segment, ou un cercle ?'); else if (pris < 0) pris = +k; else { if (pris !== +k && t.length < 8 && !t.some(function (f) { return G.memeFigure([f], [[sorte, pris, +k]]); })) t.push([sorte, pris, +k]); pris = -1; } g.tic(); m(); });
  };

  /* ---------- toutes les issues ---------- */
  G.arbre = function (z, vue, q, g) {
    var pris = q.listes.map(function () { return -1; }), t = [], boite, note, m = function () {
      boite.innerHTML = '<div class="issues">' + (t.length ? t.map(function (x) { return '<i>' + x.map(function (i, j) { return q.listes[j][i]; }).join(' · ') + '</i>'; }).join('') : '<em>Tes trouvailles</em>') + '</div>'; [].forEach.call(z.querySelectorAll('.listes button'), function (b) { var k = b.dataset.k.split('-'); b.setAttribute('aria-pressed', pris[+k[0]] === +k[1]); }); var ok = document.getElementById('ok'); if (ok) ok.disabled = !t.length;
    }, tout = function () { t = [[]]; q.listes.forEach(function (l) { t = [].concat.apply([], t.map(function (x) { return l.map(function (y, i) { return x.concat(i); }); })); }); m(); };
    boite = scene(z, g, '<div class="listes">' + q.listes.map(function (l, j) { return '<div>' + l.map(function (x, i) { return '<button type="button" data-k="' + j + '-' + i + '">' + x + '</button>'; }).join('') + '</div>'; }).join('') + '</div><p class="etape">Choisis-en un dans chaque ligne.</p>'); note = z.querySelector('.etape');
    var ok = g.verifier(function () { var bien = t.length === q.bon; g.juger(bien, tout); if (!bien) g.conseil('Tu en as ' + t.length + ', mais il en manque. Garde « ' + q.listes[0][0] + ' » et change tout le reste. Puis fais pareil avec « ' + q.listes[0][1] + ' ».'); }); ok.textContent = 'J’ai tout trouvé'; m();
    g.toucher(z.lastChild, function (k) { var p = k.split('-').map(Number); pris[p[0]] = pris[p[0]] === p[1] ? -1 : p[1]; note.textContent = 'Choisis-en un dans chaque ligne.'; if (pris.indexOf(-1) < 0) { if (t.some(function (x) { return x.join() === pris.join(); })) { note.textContent = 'Celle-là, tu l’as déjà.'; g.coup(); } else { t.push(pris.slice()); note.textContent = 'Une de plus !'; } pris = pris.map(function () { return -1; }); } g.tic(); m(); });
  };

  /* ---------- la moyenne : mettre à niveau ---------- */
  G.niveler = function (z, vue, q, g) {
    var h = q.piles.slice(), pris = -1, m = function () { z.innerHTML = '<div class="niveaux">' + h.map(function (n, i) { return '<button type="button" data-k="' + i + '" class="' + (pris === i ? 'mis' : '') + '" aria-label="' + q.noms[i] + ' : ' + n + '"><span>' + Array.apply(null, Array(n)).map(function () { return '<i></i>'; }).join('') + '</span><b>' + n + '</b><small>' + q.noms[i] + '</small></button>'; }).join('') + '</div><p class="etape">' + (pris < 0 ? 'Touche la pile qui donne.' : 'Touche la pile qui reçoit.') + '</p>'; };
    g.clavier.touche = null; m(); g.verifier(function () { var bien = h.every(function (x) { return x === h[0]; }), M = Math.max.apply(null, h), mi = Math.min.apply(null, h); g.juger(bien, function () { h = h.map(function () { return q.bon; }); pris = -1; m(); }); if (!bien) g.conseil('Les piles ne sont pas égales : la plus haute a ' + M + ', la plus basse ' + mi + '. La plus haute donne à la plus basse.'); });
    g.toucher(z, function (k) { k = +k; if (pris < 0) { if (h[k]) pris = k; } else { if (pris !== k && h[k] < 12) { h[pris]--; h[k]++; } pris = -1; } g.tic(); m(); });
  };

  /* ---------- placer les points d'une courbe ---------- */
  G.courbe = function (z, vue, q, g) {
    var n = q.noms.length, h = q.noms.map(function () { return 0; }), ici = 0, M = 8, X0 = 52, W = (350 - X0) / (n - 0.4), U = 19, Y = 12 + M * U, boite, x = function (i) { return f1(X0 + W * (i + 0.45)); }, m = function () {
      var s = '', i; for (i = 0; i <= M; i++) s += trait(X0, Y - i * U, 350, Y - i * U, i ? '#d5deeb' : E, i ? 1.5 : 3) + mot(X0 - 7, Y - i * U + 5, i * q.pas, 14, E, 'end'); s += '<rect x="' + (x(ici) - 17) + '" y="8" width="34" height="' + (Y - 4) + '" rx="8" fill="#ffd97a" fill-opacity=".5"/>'; s += '<path class="ligne" d="M' + h.map(function (v, i) { return x(i) + ' ' + (Y - v * U); }).join('L') + '" fill="none" stroke="' + BLEU + '" stroke-width="3.5"/>'; h.forEach(function (v, i) { s += '<circle cx="' + x(i) + '" cy="' + (Y - v * U) + '" r="6.5" fill="' + (i === ici ? ROUGE : BLEU) + '" stroke="#fff" stroke-width="2"/>' + mot(x(i), Y + 18, q.noms[i], 14); });
      boite.innerHTML = g.X.svg(360, Y + 26, s); z.querySelector('.cote b').textContent = q.noms[ici];
    }; boite = scene(z, g, outil(['g', '←', 'Point précédent'], '', ['d', '→', 'Point suivant']) + outil(['-', '↓', 'Descendre le point'], 'le point', ['+', '↑', 'Monter le point'])); m();
    g.verifier(function () { var f = h.findIndex(function (v, i) { return v * q.pas !== q.valeurs[i]; }); g.juger(f < 0, function () { h = q.valeurs.map(function (v) { return v / q.pas; }); m(); }); if (f >= 0) { g.conseil('Regarde le point « ' + q.noms[f] + ' » : il est à la hauteur ' + h[f] * q.pas + '. Le tableau dit autre chose. Une ligne vaut ' + q.pas + '.'); } });
    g.toucher(z.lastChild, function (k) { if (k === 'g' || k === 'd') ici = (ici + (k === 'd' ? 1 : n - 1)) % n; else h[ici] = borne(h[ici] + (k === '+' ? 1 : -1), 0, M); g.tic(); m(); });
    tirer(boite, g, function (a, b) { var i = borne(Math.round((a - X0) / W - 0.45), 0, n - 1), v = borne(Math.round((Y - b) / U), 0, M); if (i !== ici || v !== h[i]) { ici = i; h[i] = v; m(); } });
  };

  /* ---------- si… alors ---------- */
  // un tour : sur une case de couleur, le robot fait ce qu'on lui a dit ; puis il avance d'une case
  G.marcher = function (X, q, sol) { var r = q.depart.slice(), t = [r], i, sur = function (l) { return l.some(function (c) { return c[0] === r[0] && c[1] === r[1]; }); }; for (i = 0; i < 24; i++) { if (r[0] === q.but[0] && r[1] === q.but[1]) return { route: t, bien: true }; var o = sur(q.rouges) ? sol[0] : sur(q.bleues) ? sol[1] : 'a'; if (o !== 'a') { r = X.pas(r, o); t.push(r); } r = X.pas(r, 'a'); if (r[0] < 0 || r[1] < 0 || r[0] >= q.l || r[1] >= q.h) return { route: t, bien: false, sort: true }; t.push(r); } return { route: t, bien: false }; };
  G.condition = function (z, vue, q, g) {
    var s = ['', ''], route = false, boite, ok, NOMS = ['rouge', 'bleue'], D = { g: 'tourner à gauche', d: 'tourner à droite' };
    var place = function (r) { var v = g.X.plateau(q.l, q.h, r, q.but), b = /viewBox="0 0 ([\d.]+) ([\d.]+)"/.exec(v), w = b[1] / q.l, h = b[2] / q.h, c = function (t, f) { return t.map(function (p) { return '<circle class="pastille" cx="' + f1((p[0] + 0.5) * w) + '" cy="' + f1((p[1] + 0.5) * h) + '" r="' + f1(w * 0.36) + '" fill="' + f + '" fill-opacity=".85"/>'; }).join(''); }; boite.innerHTML = v.replace('<g transform', function (x) { return c(q.rouges, '#ff8a72') + c(q.bleues, '#7cc4ee') + x; }); };
    var m = function () { z.querySelector('.cote').innerHTML = '<div class="regles2"><p><b>Répète</b> jusqu’au drapeau :</p>' + [0, 1].map(function (i) { return !(i ? q.bleues : q.rouges).length ? '' : '<div><span><i class="c' + i + '"></i> Si la case est ' + NOMS[i] + ' :</span>' + ['g', 'd'].map(function (c) { return '<button type="button" data-k="' + i + c + '" aria-pressed="' + (s[i] === c) + '" aria-label="Case ' + NOMS[i] + ' : ' + D[c] + '">' + G.fleche(c) + '</button>'; }).join('') + '</div>'; }).join('') + '<p>Puis avance.</p></div>'; if (ok) ok.disabled = route || !s[0] || q.bleues.length && !s[1]; };
    var partir = function (apres) { var R = G.marcher(g.X, q, s), i = 0; route = true; (function un() { if (i >= R.route.length) { route = false; apres(R); return; } place(R.route[i++]); g.plusTard(un, 230); })(); };
    boite = scene(z, g, ''); place(q.depart); ok = g.verifier(function () { if (route) return; ok.disabled = true; partir(function (R) { ok.disabled = false; g.juger(R.bien, function () { s = q.sol.slice(); m(); partir(function () { }); }, function () { g.plusTard(function () { place(q.depart); }, 900); }); if (!R.bien) g.conseil((R.sort ? 'Le robot sort du terrain. ' : 'Le robot tourne en rond. ') + 'Mets ton doigt sur lui, et regarde de quel côté il doit tourner à la première case de couleur.'); }); }); ok.textContent = 'Partir'; m();
    g.toucher(z.lastChild, function (k) { if (route) return; s[+k[0]] = k[1]; g.tic(); m(); });
  };

  /* ---------- l'échelle d'un plan ---------- */
  G.arpenter = function (z, vue, q, g) {
    var n = 0, U = 34, X0 = 22, fait = false, boite, m = function () { var s = '<rect x="4" y="4" width="352" height="116" rx="10" fill="#e9f4dd" stroke="#9dbb84" stroke-width="2"/><path d="M4 92q90-26 180-4t172-14v36q0 10-10 10H14q-10 0-10-10z" fill="#c8e4f6"/>', i, F = X0 + q.n * U; s += trait(X0, 60, F, 60, '#7d8aa6', 4, ' stroke-dasharray="2 7"'); for (i = 0; i < n; i++) s += '<g class="report">' + trait(X0 + i * U, 60, X0 + (i + 1) * U, 60, i % 2 ? '#f2a52b' : ROUGE, 8) + trait(X0 + (i + 1) * U, 50, X0 + (i + 1) * U, 70, E, 2.5) + '</g>'; [[X0, q.de], [F, q.vers]].forEach(function (p, j) { s += '<circle cx="' + p[0] + '" cy="60" r="8" fill="#fff" stroke="' + E + '" stroke-width="4"/>' + mot(p[0] + (j ? 6 : -10), 36, p[1], 16, E, j ? 'end' : 'start'); }); s += trait(X0, 104, X0 + U, 104, ROUGE, 8) + mot(X0 + U + 10, 110, '1' + N + 'cm = ' + q.vaut + N + q.u, 16, E, 'start'); boite.innerHTML = g.X.svg(360, 124, s); }, second = function () { fait = true; n = q.n; m(); return puis(z, q, g, 'Sur le plan : ' + q.n + ' cm. En vrai ?'); };
    boite = scene(z, g, outil(['-1', '−', 'Enlever un centimètre'], 'un centimètre', ['1', '+', 'Reporter un centimètre'])); m();
    g.verifier(function () { if (n === q.n) { g.tic(); second(); return; } g.juger(false, function () { second().mettre(q.bon); }); g.conseil('Reporte le centimètre rouge de « ' + q.de + ' » à « ' + q.vers + ' », bout à bout, sans trou et sans dépasser. Tu en as mis ' + n + '.'); });
    g.toucher(z.lastChild, function (k) { if (fait) return; n = borne(n + +k, 0, 9); g.tic(); m(); });
  };

  /* ---------- une fraction d'une quantité ---------- */
  G.partager2 = function (z, vue, q, g) {
    var d = 1, n = 0, fait = false, boite, m = function () { var s = '', i, w = 340 / d; for (i = 0; i < d; i++) s += '<rect class="part' + (i < n ? ' mise' : '') + '" x="' + f1(10 + i * w) + '" y="34" width="' + f1(w) + '" height="50" fill="' + (i < n ? '#f2a52b' : '#fff') + '" stroke="' + E + '" stroke-width="2.5"/>'; s += '<path d="M10 26v-8h340v8" fill="none" stroke="' + E + '" stroke-width="2.5"/>' + '<rect x="130" y="4" width="100" height="26" fill="#f6f9fd"/>' + mot(180, 23, q.total + N + q.u, 18); if (fait) s += '<path d="M10 92v8h' + f1(n * w) + 'v-8" fill="none" stroke="' + ROUGE + '" stroke-width="2.5"/>' + mot(f1(10 + n * w / 2), 120, '?', 20, ROUGE); boite.innerHTML = g.X.svg(360, 126, s); if (!fait) z.lastChild.innerHTML = compteur('d', d > 1 ? d + ' parts égales' : 'pas encore coupée', 'Une part de moins', 'Une part de plus') + compteur('n', pluriel(n, 'part') + (n > 1 ? ' prises' : ' prise'), 'Rendre une part', 'Prendre une part'); }, second = function () { d = q.d; n = q.n; fait = true; m(); return puis(z, q, g, q.n + '/' + q.d + ' de ' + q.total + N + q.u + ', cela fait…'); };
    boite = scene(z, g, ''); m();
    g.verifier(function () { if (d === q.d && n === q.n) { g.tic(); second(); return; } var h = d !== q.d ? 'Le nombre du bas dit en combien de parts égales on coupe : ' + q.d + '.' : 'Le nombre du haut dit combien de parts on prend : ' + q.n + '.'; g.juger(false, function () { second().mettre(q.bon); }); g.conseil(h); });
    g.toucher(z.lastChild, function (k) { if (fait) return; if (k[0] === 'd') { d = borne(d + (k[1] === '+' ? 1 : -1), 1, 12); n = Math.min(n, d); } else n = borne(n + (k[1] === '+' ? 1 : -1), 0, d); g.tic(); m(); });
  };

  /* ---------- la roue qui déroule son tour ---------- */
  G.roue = function (z, vue, q, g) {
    var h = 0, R = 26, X0 = 40, Y = 72, fait = false, boite, m = function () { var x = X0 + h / 8 * 2 * Math.PI * R, a = -90 - h * 45, b = [x + R * Math.cos(a * RAD), Y - R * Math.sin(a * RAD)], s = trait(10, Y + R, 350, Y + R, E, 3), i; for (i = 0; i < 4; i++) s += '<path class="diametre" d="M' + (X0 + i * 2 * R) + ' ' + (Y + R + 8) + 'v10h' + 2 * R + 'v-10" fill="none" stroke="#8796b3" stroke-width="2"/>' + mot(X0 + (i + 0.5) * 2 * R, Y + R + 34, i + 1, 15, '#5b6a88'); s += trait(X0, Y + R, f1(x), Y + R, ROUGE, 7) + '<circle cx="' + f1(x) + '" cy="' + Y + '" r="' + R + '" fill="#fff" stroke="' + E + '" stroke-width="5"/>' + trait(f1(x), Y, f1(b[0]), f1(b[1]), '#c9d6e6', 3) + '<circle cx="' + f1(b[0]) + '" cy="' + f1(b[1]) + '" r="7" fill="' + ROUGE + '"/>'; boite.innerHTML = g.X.svg(360, 142, s); }, second = function () { fait = true; h = 8; m(); return puis(z, q, g, 'Un tour, c’est 3 diamètres et un petit bout : 3,14 fois le diamètre, ' + q.d + ' cm.'); };
    boite = scene(z, g, outil(['-1', '←', 'Reculer la roue'], 'la roue', ['1', '→', 'Avancer la roue'])); m();
    g.verifier(function () { if (h === 8) { g.tic(); second(); return; } g.juger(false, function () { second().mettre(q.bon); }); g.conseil('Un tour est fini quand le point rouge est revenu tout en bas. Avance encore la roue, ou recule.'); });
    g.toucher(z.lastChild, function (k) { if (fait) return; h = borne(h + +k, 0, 10); g.tic(); m(); });
  };
  G.outils = G.outils.concat(['milliemes', 'ecritM', 'colonne', 'dessinPave', 'dessinRapporteur', 'memeFigure', 'marcher']);
})(typeof window === 'undefined' ? global : window);
