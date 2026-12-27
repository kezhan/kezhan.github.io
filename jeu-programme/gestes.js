/* Les gestes du CE1 : des façons de répondre où l'on manipule. jeu.js les ajoute aux siennes (T) et leur passe la question q et ses outils g.
 *   fraction  bon [numérateur, dénominateur], coupe (l'enfant partage lui-même), forme bande ou disque : partager, puis colorier
 *   cases     lignes de cases { t texte, b chiffre attendu, r retenue facultative } : opération posée, tableau à remplir ; un : un seul chiffre par case
 *   rangees   bon [rangées, points par rangée] : fabriquer le rectangle d'une multiplication
 *   sauts     depart, boutons [10, -1…], bon (l'arrivée), max (nombre de sauts) : calculer en sautant sur la file des nombres
 *   mesure    la vue porte un trait (début x0, un centimètre = pas) et une règle à glisser ; decale (place de départ), bon (la longueur)
 *   report    objet, bon : reporter un bâton d'un mètre le long d'un objet
 *   tri       boites [noms], items [{ t, b numéro de la boite }] : ranger des étiquettes une par une
 *   jetons    genre « sous » (centimes) ou « poids » (grammes, avec la balance), pieces, bon, max : faire une somme, ou peser
 *   aiguilles bon [heure, minutes], depart : tourner les aiguilles, quart d'heure par quart d'heure
 *   tracer    l, h, modele [[point, point]…] : refaire une figure sur le quadrillage, trait par trait
 *   partage   n jetons, taille (de quoi un tour enlève), bon (nombre de tours), groupes (l'enfant fait des paquets) ou nb assiettes à servir */
(function (monde) {
  'use strict';
  var G = monde.Gestes = {};
  // une ligne « moins, nom, plus »
  function compteur(k, nom, moins, plus) { return '<div class="outils"><button type="button" data-k="' + k + '-" aria-label="' + moins + '">−</button><b>' + nom + '</b><button type="button" data-k="' + k + '+" aria-label="' + plus + '">+</button></div>'; }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }

  G.fraction = function (z, vue, q, g) {
    var d = q.coupe ? 1 : q.bon[1], n = 0, pris = [], m = function () {
      z.innerHTML = '<div class="tout">' + g.X.partage(q.forme, d, function (i) { return pris.indexOf(i) >= 0; }, true) + '</div>' + (q.coupe ? compteur('d', d + (d > 1 ? ' parts égales' : ' seule part'), 'Une part de moins', 'Une part de plus') : '') + compteur('n', n + (n > 1 ? ' parts coloriées' : ' part coloriée'), 'Effacer une part', 'Colorier une part');
    }, premieres = function (x) { pris = []; for (var i = 0; i < x; i++) pris.push(i); n = x; };
    g.verifier(function () {
      var bien = n * q.bon[1] === q.bon[0] * d; g.juger(bien, function () { d = q.bon[1]; premieres(q.bon[0]); m(); });
      if (!bien) g.conseil(d !== q.bon[1] ? 'Tu as fait ' + d + (d > 1 ? ' parts' : ' part') + '. Le nombre du bas dit en combien de parts égales on partage : ' + q.bon[1] + '.' : 'Tu as colorié ' + n + (n > 1 ? ' parts' : ' part') + '. Le nombre du haut dit combien de parts on prend : ' + q.bon[0] + '.');
    });
    m(); g.toucher(z, function (k) {
      if (k[0] === 'p') { var i = +k.slice(1), j = pris.indexOf(i); if (j < 0) pris.push(i); else pris.splice(j, 1); n = pris.length; }
      else if (k[0] === 'd') { d = borne(d + (k[1] === '+' ? 1 : -1), 1, 12); premieres(0); }
      else if (k[1] === '+') { if (n < d) for (i = 0; i < d; i++) if (pris.indexOf(i) < 0) { pris.push(i); n++; break; } }
      else if (n) { pris.sort(function (a, b) { return a - b; }).pop(); n--; }
      g.tic(); m();
    });
  };

  G.cases = function (z, vue, q, g) {
    var C = [], ici = 0, H = '<table class="cases' + (q.tableau ? ' tableau' : q.un ? ' posee' : '') + '">' + q.lignes.map(function (l, nl) {
      return '<tr' + (q.un && !q.tableau && (nl === q.lignes.length - 1 || q.traits && q.traits.indexOf(nl) >= 0) ? ' class="total"' : '') + '>' + l.map(function (c) { if (!c || typeof c !== 'object') return '<td>' + (c === undefined || c === null ? '' : c) + '</td>'; C.push({ b: c.b, r: c.r, v: '', nom: c.nom, l: nl }); return '<td><button type="button" class="case' + (c.r ? ' retenue' : '') + '" data-k="' + (C.length - 1) + '"></button></td>'; }).join('') + '</tr>';
    }).join('') + '</table><div class="touches">' + [1, 2, 3, 4, 5, 6, 7, 8, 9, 'e', 0].map(function (t) { return '<button type="button" data-t="' + t + '"' + (t === 'e' ? ' aria-label="Effacer">⌫' : '>' + t) + '</button>'; }).join('') + '<button type="button" id="ok" class="valide" aria-label="Vérifier">✓</button></div>';
    z.innerHTML = H; var ordre = C.map(function (c, i) { return i; }).filter(function (i) { return !C[i].r; }); if (q.un) ordre.reverse(); if (q.parLigne) ordre.sort(function (i, j) { return C[i].l - C[j].l || j - i; }); ici = ordre[0];
    var ok = z.querySelector('#ok'), m = function () { [].forEach.call(z.querySelectorAll('.case'), function (b, i) { b.textContent = C[i].v; b.classList.toggle('ici', i === ici); b.setAttribute('aria-label', (C[i].nom || (C[i].r ? 'retenue' : 'case ' + (i + 1))) + (C[i].v ? ' : ' + C[i].v : ', vide')); }); ok.disabled = ordre.some(function (i) { return C[i].v === ''; }); };
    var suivante = function () { var j = ordre.indexOf(ici); for (var i = 1; i <= ordre.length; i++) { var c = ordre[(j + i) % ordre.length]; if (C[c].v === '') { ici = c; return; } } };
    g.toucher(z, function (k) { ici = +k; g.tic(); m(); });
    z.querySelector('.touches').addEventListener('click', function (ev) {
      var b = ev.target.closest('button'); if (!b || !g.actif()) return;
      if (b === ok) { var faux = ordre.filter(function (i) { return C[i].v !== String(C[i].b); }); g.juger(!faux.length, function () { C.forEach(function (c) { if (!c.r) c.v = String(c.b); }); ici = -1; m(); }, function () { faux.forEach(function (i) { C[i].v = ''; }); ici = faux[0]; m(); }); if (faux.length) g.conseil('Regarde encore : ' + (faux.length > 1 ? faux.length + ' cases sont à refaire.' : 'une case est à refaire.') + (q.piste ? ' ' + q.piste : '')); return; }
      var c = C[ici], t = b.dataset.t; if (!c) return; if (t === 'e') c.v = c.v.slice(0, -1); else if (q.un) { c.v = t; if (!c.r) suivante(); else ici = ordre.filter(function (i) { return C[i].v === ''; })[0]; if (ici === undefined) ici = ordre[ordre.length - 1]; } else if (c.v.length < (q.long || 3)) c.v = c.v === '0' ? t : c.v + t; g.tic(); m();
    }); m();
  };

  G.rangees = function (z, vue, q, g) {
    var l = 1, c = 1, m = function () { z.innerHTML = '<div class="tout">' + g.X.rectangle(l, c, 5) + '</div>' + compteur('l', l + (l > 1 ? ' rangées' : ' rangée'), 'Une rangée de moins', 'Une rangée de plus') + compteur('c', c + (c > 1 ? ' points par rangée' : ' point par rangée'), 'Un point de moins par rangée', 'Un point de plus par rangée'); };
    m(); g.verifier(function () { var bien = l === q.bon[0] && c === q.bon[1], dit = l + ' × ' + c; g.juger(bien, function () { l = q.bon[0]; c = q.bon[1]; m(); }); if (!bien) g.conseil('Tu as fait ' + dit + '. ' + (l !== q.bon[0] ? 'Il faut ' + q.bon[0] + ' rangées.' : 'Il faut ' + q.bon[1] + ' points dans chaque rangée.')); });
    g.toucher(z, function (k) { var p = k[1] === '+' ? 1 : -1; if (k[0] === 'l') l = borne(l + p, 1, 10); else c = borne(c + p, 1, 10); g.tic(); m(); });
  };

  G.sauts = function (z, vue, q, g) {
    var s = [], signe = function (v) { return (v > 0 ? '+ ' : '− ') + Math.abs(v); }, ou = function () { return s.reduce(function (a, b) { return a + b; }, q.depart); }, m = function () {
      var n = q.depart; z.innerHTML = '<div class="file"><b>' + n + '</b>' + s.map(function (v) { n += v; return '<i>' + signe(v) + '</i><b>' + n + '</b>'; }).join('') + '</div><div class="ordres">' + q.boutons.map(function (v) { return '<button type="button" class="saut" data-k="' + v + '" aria-label="' + (v > 0 ? 'Avancer de ' : 'Reculer de ') + Math.abs(v) + '">' + signe(v) + '</button>'; }).join('') + '<button type="button" data-k="x" aria-label="Effacer le dernier saut">⌫</button></div>'; var b = document.getElementById('ok'); if (b) b.disabled = !s.length;
    };
    g.verifier(function () { var bien = ou() === q.bon; g.juger(bien, function () { s = q.sol.slice(); m(); }); if (!bien) g.conseil('Tu arrives à ' + ou() + '. ' + (q.piste || '')); }); m();
    g.toucher(z, function (k) { if (k === 'x') s.pop(); else if (s.length < q.max && ou() + +k >= 0 && ou() + +k <= (q.plafond || 1000)) s.push(+k); g.tic(); m(); });
  };

  G.partage = function (z, vue, q, g) {
    var x = 0, m = function () {
      var reste = q.n - x * q.taille, a = q.groupes ? x : q.nb, par = q.groupes ? q.taille : x, i, H = ''; for (i = 0; i < a; i++) H += '<span class="assiette">' + jetons(par) + '</span>';
      z.innerHTML = '<div class="pile"><b>' + (reste > 0 ? 'Il en reste ' + reste : reste ? 'Il en manque ' + -reste : 'Tout est ' + (q.groupes ? 'rangé' : 'distribué')) + '</b>' + jetons(Math.max(0, reste)) + '</div><div class="assiettes">' + H + '</div>' + (q.groupes ? compteur('x', x + (x > 1 ? ' paquets' : ' paquet'), 'Un paquet de moins', 'Un paquet de plus') : compteur('x', x + ' pour chacun', 'Un de moins pour chacun', 'Un de plus pour chacun'));
    }, jetons = function (n) { return '<span class="jetons">' + new Array(n + 1).join('<i></i>') + '</span>'; };
    m(); g.verifier(function () { var bien = x === q.bon, r = q.n - x * q.taille; g.juger(bien, function () { x = q.bon; m(); }); if (!bien) g.conseil(r > 0 ? 'Il en reste ' + r + ' : on peut encore continuer.' : 'Il n’y en a pas assez.'); });
    g.toucher(z, function (k) { x = borne(x + (k[1] === '+' ? 1 : -1), 0, Math.floor(q.n / q.taille)); g.tic(); m(); });
  };

  G.mesure = function (z, vue, q, g) {
    var x = q.decale, svg = vue.querySelector('svg'), R = svg.querySelector('.reglet'), tenu = null, m = function () { R.setAttribute('transform', 'translate(' + (q.x0 + x * q.pas) + ' ' + q.y + ')'); };
    z.innerHTML = '<div class="outils"><button type="button" data-k="-" aria-label="Glisser la règle vers la gauche">←</button><b>Glisse la règle</b><button type="button" data-k="+" aria-label="Glisser la règle vers la droite">→</button></div><div class="pave"></div>'; m();
    g.toucher(z.firstChild, function (k) { x = borne(x + (k === '+' ? 1 : -1), -2, 2); g.tic(); m(); });
    svg.addEventListener('pointerdown', function (ev) { if (g.actif()) { tenu = [ev.clientX, x]; try { svg.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ } } });
    svg.addEventListener('pointermove', function (ev) { if (!tenu || !g.actif()) return; var y = borne(Math.round(tenu[1] + (ev.clientX - tenu[0]) * svg.viewBox.baseVal.width / svg.getBoundingClientRect().width / q.pas), -2, 2); if (y !== x) { x = y; m(); } });
    ['pointerup', 'pointercancel'].forEach(function (e) { svg.addEventListener(e, function () { tenu = null; }); });
    var c = g.clavier(z.lastChild, function (n) { g.juger(n === q.bon, function () { x = 0; m(); c.mettre(q.bon); }, function () { c.vider(); }); if (n !== q.bon) g.conseil(x ? 'Le zéro de la règle doit être juste au début du trait. Glisse la règle.' : 'Le zéro est bien placé. Lis maintenant le nombre à l’autre bout du trait.'); });
  };

  G.report = function (z, vue, q, g) {
    var n = 0, m = function () { z.innerHTML = '<div class="tout">' + g.X.echelle(q.objet, q.bon, n) + '</div>' + compteur('n', n + (n > 1 ? ' bâtons' : ' bâton'), 'Un bâton de moins', 'Un bâton de plus'); }; m();
    g.verifier(function () { var bien = n === q.bon; g.juger(bien, function () { n = q.bon; m(); }); if (!bien) g.conseil(n < q.bon ? 'Les bâtons n’arrivent pas encore au bout.' : 'Les bâtons dépassent : il y en a trop.'); });
    g.toucher(z, function (k) { n = borne(n + (k[1] === '+' ? 1 : -1), 0, 9); g.tic(); m(); });
  };

  G.tri = function (z, vue, q, g) {
    var ou = q.items.map(function () { return -1; }), ordre = [], m = function () {
      var i = ou.indexOf(-1); z.innerHTML = '<p class="etiquette">' + (i < 0 ? 'Tout est rangé.' : q.items[i].t) + '</p><div class="boites n' + q.boites.length + '">' + q.boites.map(function (b, j) { return '<button type="button" data-k="' + j + '"><b>' + b + '</b>' + q.items.map(function (o, a) { return ou[a] === j ? '<span>' + o.t + '</span>' : ''; }).join('') + '</button>'; }).join('') + '</div><button type="button" class="reprendre" data-k="x"' + (ordre.length ? '' : ' disabled') + '>Reprendre la dernière</button>';
      var b = document.getElementById('ok'); if (b) b.disabled = i >= 0;
    };
    g.verifier(function () { var faux = q.items.filter(function (o, i) { return ou[i] !== o.b; }).length; g.juger(!faux, function () { ou = q.items.map(function (o) { return o.b; }); m(); }, function () { q.items.forEach(function (o, i) { if (ou[i] !== o.b) { ou[i] = -1; ordre = ordre.filter(function (x) { return x !== i; }); } }); m(); }); if (faux) g.conseil((faux > 1 ? faux + ' étiquettes ne sont pas à leur place' : 'Une étiquette n’est pas à sa place') + ' : range-' + (faux > 1 ? 'les' : 'la') + ' encore.' + (q.piste ? ' ' + q.piste : '')); }); m();
    g.toucher(z, function (k) { var i = ou.indexOf(-1); if (k === 'x') { if (ordre.length) ou[ordre.pop()] = -1; } else if (i >= 0) { ou[i] = +k; ordre.push(i); } g.tic(); m(); });
  };

  G.jetons = function (z, vue, q, g) {
    var t = [], poids = q.genre === 'poids', nom = poids ? g.X.masse : g.X.prix, im = poids ? g.X.poids : g.X.sou, s = function () { return t.reduce(function (a, b) { return a + b; }, 0); }, m = function () {
      z.innerHTML = (poids ? '<div class="tout">' + g.X.balance(q.objet, t, s() - q.bon, q.bon) + '</div>' : '') + '<div class="comptoir">' + (t.length ? t.map(function (v, i) { return '<button type="button" class="sous" data-k="-' + i + '" aria-label="Reprendre ' + nom(v) + '">' + im(v) + '</button>'; }).join('') : '<p>' + (poids ? 'Pose des masses.' : 'Touche les pièces et les billets.') + '</p>') + '</div><div class="caisse">' + q.pieces.map(function (v) { return '<button type="button" class="sous" data-k="+' + v + '" aria-label="Ajouter ' + nom(v) + '">' + im(v) + '</button>'; }).join('') + '</div>';
      var b = document.getElementById('ok'); if (b) b.disabled = !t.length;
    };
    g.verifier(function () { var a = s(), bien = a === q.bon && (!q.max || t.length <= q.max); g.juger(bien, function () { t = g.X.moins(q.bon, q.pieces); m(); }); if (!bien) g.conseil(a === q.bon ? 'Le compte est bon, mais on peut utiliser moins de pièces et de billets.' : poids ? (a < q.bon ? 'Le plateau des masses est trop léger : ajoutes-en.' : 'Le plateau des masses est trop lourd : enlèves-en.') : 'Tu as mis ' + nom(a) + '. Il faut ' + nom(q.bon) + '.'); }); m();
    g.toucher(z, function (k) { if (k[0] === '+') { if (t.length < 12) t.push(+k.slice(1)); } else t.splice(+k.slice(1), 1); g.tic(); m(); });
  };

  G.aiguilles = function (z, vue, q, g) {
    var t = (q.depart || [12, 0])[0] % 12 * 60 + (q.depart || [12, 0])[1], but = q.bon[0] % 12 * 60 + q.bon[1], tenu = false, m = function () { $c.innerHTML = g.X.montre(Math.floor(t / 60) || 12, t % 60, true); }, $c;
    z.innerHTML = '<div class="tout"></div><div class="reglages"><div class="outils"><button type="button" data-k="-60" aria-label="Reculer d’une heure">−</button><b><i class="rouge">petite</i> 1 heure</b><button type="button" data-k="60" aria-label="Avancer d’une heure">+</button></div><div class="outils"><button type="button" data-k="-15" aria-label="Reculer d’un quart d’heure">−</button><b><i class="bleue">grande</i> 15 min</b><button type="button" data-k="15" aria-label="Avancer d’un quart d’heure">+</button></div></div>'; $c = z.firstChild; m();
    var va = function (d) { t = (t + d + 1440) % 720; m(); }; g.toucher(z, function (k) { va(+k); g.tic(); });
    // on peut aussi tirer la grande aiguille : la petite suit
    var tire = function (ev) { var r = $c.querySelector('svg').getBoundingClientRect(), a = Math.atan2(ev.clientX - r.left - r.width / 2, r.top + r.height / 2 - ev.clientY), v = Math.round(a / Math.PI * 2 + 4) % 4 * 15, d = v - t % 60; if (d > 30) d -= 60; if (d < -30) d += 60; if (d) va(d); };
    $c.addEventListener('pointerdown', function (ev) { if (!g.actif()) return; tenu = true; try { $c.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ } tire(ev); }); $c.addEventListener('pointermove', function (ev) { if (tenu && g.actif()) tire(ev); }); ['pointerup', 'pointercancel'].forEach(function (e) { $c.addEventListener(e, function () { tenu = false; }); });
    g.verifier(function () { var bien = t === but; g.juger(bien, function () { t = but; m(); }); if (!bien) g.conseil('Ton horloge montre ' + g.X.heure(Math.floor(t / 60) || 12, t % 60) + '. ' + (t % 60 !== but % 60 ? { 0: 'La grande aiguille doit être sur 12.', 15: 'Pour « et quart », la grande aiguille va sur 3.', 30: 'Pour la demie, la grande aiguille va sur 6.', 45: 'Pour « moins le quart », la grande aiguille va sur 9.' }[but % 60] : 'La grande aiguille est bien placée. Regarde la petite, la rouge.')); });
  };

  // les traits découpés d'un point du quadrillage au suivant : deux façons de tracer la même figure donnent la même liste
  G.morceaux = function (l, t) { var s = {}, pgcd = function (a, b) { return b ? pgcd(b, a % b) : a; }; t.forEach(function (x) { var a = [x[0] % l, Math.floor(x[0] / l)], b = [x[1] % l, Math.floor(x[1] / l)], n = pgcd(Math.abs(b[0] - a[0]), Math.abs(b[1] - a[1])), i; for (i = 0; i < n; i++) s[[0, 1].map(function (j) { return a[0] + (b[0] - a[0]) / n * (i + j) + l * (a[1] + (b[1] - a[1]) / n * (i + j)); }).sort(function (u, v) { return u - v; }).join('-')] = 1; }); return Object.keys(s).sort(); };
  G.quadrillage = function (l, h, t, pts, pris, coul) {
    var P = 48, M = 24, xy = function (i) { return [M + i % l * P, M + Math.floor(i / l) * P]; }, s = '', i; for (i = 0; i < l; i++) s += '<path d="M' + (M + i * P) + ' ' + M + 'v' + (h - 1) * P + '" stroke="#cfdcec" stroke-width="1.5"/>'; for (i = 0; i < h; i++) s += '<path d="M' + M + ' ' + (M + i * P) + 'h' + (l - 1) * P + '" stroke="#cfdcec" stroke-width="1.5"/>';
    t.forEach(function (x) { var a = xy(x[0]), b = xy(x[1]); s += '<path class="trait" d="M' + a.join(' ') + 'L' + b.join(' ') + '" stroke="' + coul + '" stroke-width="6"/>'; });
    for (i = 0; i < l * h; i++) { var p = xy(i); s += pts ? '<g class="cible pt' + (pris === i ? ' mis' : '') + '" data-k="' + i + '" role="button" tabindex="0" aria-label="point ligne ' + (Math.floor(i / l) + 1) + ' colonne ' + (i % l + 1) + '"><rect class="fond" x="' + (p[0] - 23) + '" y="' + (p[1] - 23) + '" width="46" height="46" rx="23"/><circle cx="' + p[0] + '" cy="' + p[1] + '" r="' + (pris === i ? 10 : 4) + '"/></g>' : '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="4" fill="#8aa0bf"/>'; }
    return monde.Exos.svg(M * 2 + (l - 1) * P, M * 2 + (h - 1) * P, s);
  };
  G.tracer = function (z, vue, q, g) {
    var t = [], pris = -1, m = function () { z.innerHTML = G.quadrillage(q.l, q.h, t, true, pris, '#e2543b') + '<button type="button" class="reprendre" data-k="x"' + (t.length || pris >= 0 ? '' : ' disabled') + '>Effacer le dernier trait</button>'; var b = document.getElementById('ok'); if (b) b.disabled = !t.length; };
    vue.hidden = false; vue.innerHTML = G.quadrillage(q.l, q.h, q.modele, false, -1, '#2b3358');
    g.verifier(function () { var a = G.morceaux(q.l, t), b = G.morceaux(q.l, q.modele), bien = a.join() === b.join(); g.juger(bien, function () { t = q.modele.slice(); pris = -1; m(); }); if (!bien) g.conseil(b.some(function (x) { return a.indexOf(x) < 0; }) ? 'Il manque un trait. Compare avec le modèle, carreau par carreau.' : 'Il y a un trait de trop. Compare avec le modèle.'); }); m();
    g.toucher(z, function (k) { if (k === 'x') { if (pris >= 0) pris = -1; else t.pop(); } else if (pris < 0) pris = +k; else { if (pris !== +k) t.push([pris, +k]); pris = -1; } g.tic(); m(); });
  };
})(typeof window === 'undefined' ? global : window);
