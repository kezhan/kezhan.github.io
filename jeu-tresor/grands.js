// Le troisième archipel (série 9) : huit vents, ordres relatifs, relèvements croisés, message codé, kilomètres, relief, temps de marche,
// coordonnées négatives, globe et pancartes menteuses. Complète donnees.js et cartes.js ; joué par MODULES.enigme (jeu.js).
// Chaque fabrique rend de quoi afficher (consigne, carnet, carte, choix ou case à toucher, aides) et « brut » : les données de l'énigme,
// que verifier.js résout de son côté.
(function (racine) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, D = node ? require('./donnees.js') : racine.TRESOR_DONNEES, C = node ? require('./cartes.js') : racine.TRESOR_CARTES;
  var F = C.fab, S = D.symboles, ABC = 'ABCDEFGH';
  var V8 = { N: [0, -1], NE: [1, -1], E: [1, 0], SE: [1, 1], S: [0, 1], SO: [-1, 1], O: [-1, 0], NO: [-1, -1] }, NOM8 = ['N', 'NE', 'E', 'SE', 'S', 'SO', 'O', 'NO'];
  var LE8 = { N: 'le nord', NE: 'le nord-est', E: 'l’est', SE: 'le sud-est', S: 'le sud', SO: 'le sud-ouest', O: 'l’ouest', NO: 'le nord-ouest' };
  function dans(c, w, h) { return c[0] >= 0 && c[1] >= 0 && c[0] < w && c[1] < h; }
  function pareil(a, b) { return a[0] === b[0] && a[1] === b[1]; }
  function fr(n) { return String(Math.round(n * 1000) / 1000).replace('.', ',').replace(/^(\d+)(\d{3})$/, '$1\u202f$2'); }
  function moins(n) { return n < 0 ? '−' + -n : String(n); }
  function s(n) { return n > 1 ? 's' : ''; }
  function gras(t) { return '<b>' + t + '</b>'; }
  function nomCase(c) { return ABC[c[0]] + (c[1] + 1); }
  function serie(a, b) { var t = [], i, k = a <= b ? 1 : -1; for (i = a; i !== b + k; i += k) t.push(i); return t; }
  function unique(ch) { var v = {}; return ch.every(function (c) { if (v[c]) return false; v[c] = 1; return true; }); }
  function marche8(depart, jambes) { var c = depart.slice(), ch = [c]; jambes.forEach(function (j) { for (var k = 0; k < j.n; k++) { c = [c[0] + V8[j.d][0], c[1] + V8[j.d][1]]; ch.push(c); } }); return ch; }
  // des nombres à choisir : la bonne réponse, les erreurs probables, puis des voisins ; toujours quatre, rangés
  function nombres(r, bon, pieges, pas) {
    var t = [bon], k = 1; function met(x) { x = Math.round(x * 1000) / 1000; if (t.length < 4 && x > 0 && t.indexOf(x) < 0) t.push(x); }
    r.melange(pieges).forEach(met); while (t.length < 4) { met(bon + k * pas); met(bon - k * pas); k++; }
    return t.sort(function (a, b) { return a - b; });
  }
  function repondre(o, liste, bon, dire) { o.choix = liste.map(dire); o.reponse = liste.indexOf(bon); return o; }

  // ---------- les huit vents, et les caps en degrés ----------
  F.vents = function (d, r) {
    var t, depart, jambes, ch, i;
    for (t = 0; t < 5000; t++) {
      depart = [r.n(d.w), r.n(d.h)]; jambes = [];
      for (i = 0; i < d.jambes; i++) jambes.push({ d: r.un(NOM8), n: r.entre(1, d.max || 3) });
      ch = marche8(depart, jambes);
      if (ch.every(function (c) { return dans(c, d.w, d.h); }) && unique(ch) && jambes.some(function (j) { return j.d.length === 2; }) && jambes.every(function (j, k) { return !k || j.d !== jambes[k - 1].d; })) break;
    }
    var fin = ch[ch.length - 1], pris = {}; pris[depart] = pris[fin] = 1;
    function cap(j) { return NOM8.indexOf(j.d) * 45; }
    return { brut: { depart: depart, jambes: jambes, degres: !!d.degres }, depart: depart, cible: fin, chemin: ch, coffre: true, rose: true, syms: decor(r, d, pris, 4),
      titre: d.degres ? 'Le cap du navire' : 'Les ordres de marche',
      consigne: d.degres ? 'Le cap se donne en degrés : on tourne depuis le nord, dans le sens des aiguilles d’une montre. Où arrive Lison ?' : 'Entre le nord et l’est, il y a le nord-est : on avance en diagonale. Où arrive Lison ?',
      lignes: jambes.map(function (j) { return gras(j.n) + ' case' + s(j.n) + (d.degres ? ', cap ' + gras(cap(j) + '°') : ' vers ' + gras(LE8[j.d])); }),
      aides: [{ t: (d.degres ? 'Le cap ' + cap(jambes[0]) + '° va vers ' : 'La première étape va vers ') + LE8[jambes[0].d] + ' : voici le début.', trace: ch.slice(0, jambes[0].n + 1) }, { t: (d.degres ? 'Nord 0°, est 90°, sud 180°, ouest 270°. ' : '') + 'Voici tout le trajet : ' + jambes.map(function (j) { return j.n + ' vers ' + LE8[j.d]; }).join(', puis ') + '.', trace: ch }],
      fin: jambes.map(function (j) { return j.n + ' vers ' + LE8[j.d]; }).join(', puis ') + ' : arrivée en ' + nomCase(fin) + ' !', lettres: true };
  };
  function decor(r, d, pris, n) { var l = r.melange(C.SYMS).slice(0, n), libres = [], x, y; for (y = 0; y < d.h; y++) for (x = 0; x < d.w; x++) if (!pris[[x, y]]) libres.push([x, y]); libres = r.melange(libres); return l.map(function (n, i) { return { s: n, x: libres[i][0], y: libres[i][1] }; }); }

  // ---------- tourner à droite, tourner à gauche : la direction dépend de l'endroit où l'on regarde ----------
  F.relatif = function (d, r) {
    var CARD = ['N', 'E', 'S', 'O'], t, depart, regard, ordres, ch, k, i, j, c;
    for (t = 0; t < 5000; t++) {
      depart = [r.n(d.w), r.n(d.h)]; regard = r.n(4); k = regard; ordres = []; ch = [depart]; c = depart;
      for (i = 0; i < d.virages + 1; i++) {
        if (i) { j = r.n(2) ? 1 : 3; k = (k + j) % 4; ordres.push({ k: j === 1 ? 'droite' : 'gauche' }); }
        j = r.entre(1, d.max || 3); ordres.push({ k: 'avance', n: j }); while (j--) { c = [c[0] + C.VEC[CARD[k]][0], c[1] + C.VEC[CARD[k]][1]]; ch.push(c); }
      }
      if (ch.every(function (p) { return dans(p, d.w, d.h); }) && unique(ch) && (regard || t > 50)) break;
    }
    var pris = {}, o = { brut: { depart: depart, regard: CARD[regard], ordres: ordres, mode: d.mode || 'arrivee' }, depart: depart, chemin: ch, rose: true, lettres: true, dense: true, titre: 'Les ordres du capitaine',
      lignes: ['Lison regarde vers ' + gras(D.cardinaux[CARD[regard]].le) + '.'].concat(ordres.map(function (o, i) { var v = ordres[i + 1]; return o.k === 'avance' ? 'Avance de ' + (v ? gras(o.n) + ', tourne à ' + gras(v.k) : gras(o.n + ' case' + s(o.n))) + '.' : ''; }).filter(Boolean)) };
    ch.forEach(function (p) { pris[p] = 1; }); o.syms = decor(r, d, pris, 3);
    var premier = ch.slice(0, ordres[0].n + 1), second = ch.slice(0, ordres[0].n + ordres[2].n + 1);
    o.aides = [{ t: 'Mets-toi à la place de Lison : elle regarde vers ' + D.cardinaux[CARD[regard]].le + '. Voici le début.', trace: premier }, { t: 'Après le premier virage, elle va par ici.', trace: second }, { t: 'Voici tout le trajet.', trace: ch }];
    if (d.mode === 'regard') { o.consigne = 'Suis les ordres dans ta tête. À la fin, dans quelle direction Lison regarde-t-elle ?'; o.fin = 'Oui : elle regarde vers ' + D.cardinaux[CARD[k]].le + '.'; return repondre(o, CARD, CARD[k], function (x) { return D.cardinaux[x].nom; }); }
    o.consigne = 'La droite et la gauche sont celles de Lison, pas les tiennes ! Dans quelle case arrive-t-elle ?'; o.cible = c; o.coffre = true; o.fin = 'Elle arrive en ' + nomCase(c) + ', tournée vers ' + D.cardinaux[CARD[k]].le + '.';
    return o;
  };

  // ---------- deux relèvements qui se croisent ----------
  function rayon(p, d, w, h) { var l = [], c = [p[0] + V8[d][0], p[1] + V8[d][1]]; while (dans(c, w, h)) { l.push(c); c = [c[0] + V8[d][0], c[1] + V8[d][1]]; } return l; }
  F.croise = function (d, r) {
    var dirs = d.diagonales ? NOM8 : C.CARD, t, syms, a, b, da, db, ra, rb, com, pris;
    for (t = 0; t < 9000; t++) {
      syms = decor(r, d, {}, 5); a = syms[0]; b = syms[1]; da = r.un(dirs); db = r.un(dirs); ra = rayon([a.x, a.y], da, d.w, d.h); rb = rayon([b.x, b.y], db, d.w, d.h);
      com = ra.filter(function (c) { return rb.some(function (e) { return pareil(c, e); }); }); pris = com.length === 1 && syms.some(function (z) { return pareil([z.x, z.y], com[0]); });
      if (com.length === 1 && !pris && NOM8.indexOf(da) % 4 !== NOM8.indexOf(db) % 4 && (!d.diagonales || da.length + db.length > 2) && ra.length > 2 && rb.length > 1) break;
    }
    return { brut: { a: [a.x, a.y], da: da, b: [b.x, b.y], db: db }, syms: syms, cible: com[0], coffre: true, rose: true, lettres: true, titre: 'Deux guetteurs',
      consigne: 'Deux guetteurs voient le trésor. Il se trouve là où leurs regards se croisent : touche la case.',
      lignes: ['Depuis ' + gras(S[a.s].le) + ', on le voit droit vers ' + gras(LE8[da]) + '.', 'Depuis ' + gras(S[b.s].le) + ', on le voit droit vers ' + gras(LE8[db]) + '.'],
      aides: [{ t: 'Voici ce que l’on voit depuis ' + S[a.s].le + '. Le trésor est sur cette ligne.', trace: [[a.x, a.y]].concat(ra) }, { t: 'Et voici l’autre regard. Où les deux lignes se croisent-elles ?', trace: [[a.x, a.y]].concat(ra), trace2: [[b.x, b.y]].concat(rb) }], fin: 'Les deux lignes se croisent en ' + nomCase(com[0]) + '.' };
  };

  // ---------- le message codé : chaque case cache une lettre ----------
  var MOTS = [['PIRATE', 'PILOTE', 'PINCES', 'PIERRE'], ['SABLES', 'SAPINS', 'SAVANT', 'SALADE'], ['BATEAU', 'BARQUE', 'BAGUES', 'BALISE'], ['RADEAU', 'RAMEUR', 'RAYONS', 'RACINE'], ['MARINS', 'MAISON', 'MARCHE', 'MATINS'], ['PHARE', 'PLAGE', 'PERLE', 'PLUIE'], ['VOILE', 'VAGUE', 'VOLER', 'VALSE'], ['CARTE', 'CANOT', 'CABLE', 'CANNE'], ['CORAIL', 'COFFRE', 'CORDES', 'COLLER'], ['TUNNEL', 'TULIPE', 'TUILES', 'TURBOT']];
  // le même message pour qui joue en anglais : autant de listes, quatre mots de même longueur et de même début (un « O » reste un « O » : ces lettres ne passent pas par la traduction)
  var MOTS_EN = [['PIRATE', 'PICNIC', 'PIGEON', 'PILLOW'], ['SAILOR', 'SALMON', 'SADDLE', 'SANDAL'], ['BARREL', 'BASKET', 'BANANA', 'BALLET'], ['CASTLE', 'CANDLE', 'CANNON', 'CARROT'], ['MARBLE', 'MARKET', 'MAGNET', 'MARINE'], ['PLANK', 'PLATE', 'PLANT', 'PLANE'], ['WAVES', 'WATER', 'WAGON', 'WATCH'], ['CORAL', 'COAST', 'COACH', 'COUNT'], ['ANCHOR', 'ANIMAL', 'ANSWER', 'ANYONE'], ['TURTLE', 'TUNNEL', 'TURNIP', 'TURKEY']];
  D.motsCodes = { fr: MOTS, en: MOTS_EN };
  function motsCodes() { var L = racine.Langues; return L && L.active && D.motsCodes[L.langue] || MOTS; }
  F.message = function (d, r) {
    var mots = r.melange(r.un(motsCodes())), mot = mots[0], libres = [], x, y, g = [], cle = d.cle ? r.un([['à droite', 1, 0], ['à gauche', -1, 0], ['au-dessus', 0, -1], ['au-dessous', 0, 1]]) : ['', 0, 0];
    for (y = 0; y < d.h; y++) { g.push([]); for (x = 0; x < d.w; x++) { g[y].push(''); if (dans([x - cle[1], y - cle[2]], d.w, d.h)) libres.push([x, y]); } }
    libres = r.melange(libres); var ou = mot.split('').map(function (l, i) { g[libres[i][1]][libres[i][0]] = l; return libres[i]; }), code = ou.map(function (c) { return [c[0] - cle[1], c[1] - cle[2]]; });
    g = g.map(function (l) { return l.map(function (z) { return z || r.un('ABCDEFGILMNOPRSTUV'.split('')); }); });
    var o = { brut: { grille: g, code: code, cle: [cle[1], cle[2]], mots: mots }, syms: [], lettres: true, fond: g.map(function (l) { return l.map(function (z) { return { t: z }; }); }), titre: 'Le message codé',
      consigne: d.cle ? 'Attention, le message est brouillé ! Utilise la clé, lis les lettres dans l’ordre, puis choisis le mot.' : 'Chaque case de la carte cache une lettre. Lis-les dans l’ordre, puis choisis le mot.',
      lignes: ['<span class="codeC">' + code.map(function (c) { return gras(nomCase(c)); }).join(' · ') + '</span>'].concat(d.cle ? ['La clé : prends toujours la lettre juste ' + gras(cle[0]) + '.'] : []),
      aides: [{ t: (d.cle ? nomCase(code[0]) + ' : la lettre juste ' + cle[0] + ' est ' : 'En ' + nomCase(code[0]) + ', il y a la lettre ') + mot[0] + '. Continue !', vise: [ou[0]] }, { t: 'Les lettres du message sont allumées. Lis-les dans l’ordre du code.', vise: ou }], fin: 'Le mot était : ' + mot + '.' };
    return repondre(o, mots.slice().sort(), mot, function (m) { return m; });
  };

  // ---------- l'échelle en mètres et kilomètres, et la vitesse ----------
  F.kilometres = function (d, r) {
    var u = r.un(d.unites), t, tr, n, bon, o, pris = {}, sy = r.melange(C.SYMS), v, total;
    for (t = 0; t < 3000; t++) { tr = C.trajet(r, d.w, d.h, d.jambes || 2, 4, 0); n = tr.chemin.length - 1; if (n < 4) continue; if (d.mode === 'vitesse') { v = r.un([2, 3, 4, 5, 6]); if (n * u % v || n * u / v < 2 || v === u) continue; } break; }
    if (t === 3000) { v = u * n; } tr.chemin.forEach(function (c) { pris[c] = 1; }); total = n * u;
    var a = { s: sy[0], x: tr.depart[0], y: tr.depart[1] }, b = { s: sy[1], x: tr.arrivee[0], y: tr.arrivee[1] }, reste = decor(r, d, pris, 5).filter(function (z) { return z.s !== a.s && z.s !== b.s; }).slice(0, 2);
    o = { brut: { mode: d.mode, chemin: tr.chemin, unite: u, vitesse: v || 0 }, syms: [a, b].concat(reste), routes: [tr.chemin], titre: 'L’échelle de la carte' };
    var de = gras(S[a.s].le) + ' et ' + gras(S[b.s].le);
    if (d.mode === 'vitesse') { bon = total / v; o.consigne = 'Combien d’heures faut-il au bateau pour suivre le pointillé entre ' + de + ' ?'; o.lignes = ['1 carreau = ' + gras(u + ' km'), 'Le bateau avance de ' + gras(v + ' km') + ' par heure.'];
      o.aides = [{ t: 'Il y a ' + n + ' carreaux de ' + u + ' km. Combien de kilomètres en tout ?', compte: true }, { t: total + ' km en tout, et ' + v + ' km chaque heure : combien de fois ' + v + ' dans ' + total + ' ?' }]; o.fin = n + ' × ' + u + ' = ' + total + ' km, et ' + total + ' ÷ ' + v + ' = ' + bon + ' heures.';
      return repondre(o, nombres(r, bon, [total, n, bon + 1, bon - 1, total - v], 1), bon, function (x) { return x + ' h'; }); }
    if (d.mode === 'inverse') { o.consigne = 'Le trajet en pointillé mesure ' + gras(fr(total / 1000) + ' km') + ' en tout. Combien de mètres représente un carreau ?'; o.lignes = ['1 km = 1 000 m', '1 carreau = ' + gras('?')];
      o.aides = [{ t: 'Compte les carreaux du chemin : il y en a ' + n + '.', compte: true }, { t: fr(total / 1000) + ' km, c’est ' + fr(total) + ' m. Partage-les en ' + n + ' parts égales.' }]; o.fin = fr(total) + ' m ÷ ' + n + ' carreaux = ' + u + ' m.';
      return repondre(o, nombres(r, u, [u * 2, u / 2, u + 50, u * 10], 50), u, function (x) { return fr(x) + ' m'; }); }
    bon = total / 1000; o.consigne = 'En suivant le pointillé, combien de kilomètres y a-t-il entre ' + de + ' ?'; o.lignes = ['1 carreau = ' + gras(fr(u) + ' m'), '1 km = 1 000 m'];
    o.aides = [{ t: 'Il y a ' + n + ' carreaux de ' + fr(u) + ' m. Combien de mètres en tout ?', compte: true }, { t: n + ' × ' + fr(u) + ' = ' + fr(total) + ' m. Il faut 1 000 m pour faire un kilomètre.' }]; o.fin = n + ' × ' + fr(u) + ' = ' + fr(total) + ' m, donc ' + fr(bon) + ' km.';
    return repondre(o, nombres(r, bon, [bon * 10, bon / 10, bon + u / 1000, bon - u / 1000], u / 1000), bon, function (x) { return fr(x) + ' km'; });
  };

  // ---------- le relief : une couleur par altitude ----------
  F.relief = function (d, r) {
    var t, p, q, H, x, y, syms, o, a, b, tr, bon, k, haut;
    function ha(c) { return H[c[1]][c[0]] * 100; }
    for (t = 0; t < 5000; t++) {
      p = [r.n(d.w), r.n(d.h)]; q = [r.n(d.w), r.n(d.h)]; H = [];
      for (y = 0; y < d.h; y++) { H.push([]); for (x = 0; x < d.w; x++) H[y].push(Math.max(0, 5 - Math.round(Math.hypot(x - p[0], y - p[1]) * 1.3), 3 - Math.round(Math.hypot(x - q[0], y - q[1]) * 1.2))); }
      if (Math.hypot(p[0] - q[0], p[1] - q[1]) < 3) continue;
      syms = decor(r, d, {}, 4); a = syms[0]; b = syms[1]; if (d.mode === 'sommet') { if (syms.some(function (z) { return pareil([z.x, z.y], p); })) continue; break; }
      if (d.mode === 'altitude') { if (ha([a.x, a.y]) >= 100) break; continue; }
      if (d.mode === 'denivele') { if (ha([b.x, b.y]) - ha([a.x, a.y]) >= 200 && ha([a.x, a.y]) >= 100) break; continue; }
      tr = C.trajet(r, d.w, d.h, 3, 4, 0); bon = 0; var descend = false; for (k = 1; k < tr.chemin.length; k++) { x = ha(tr.chemin[k]) - ha(tr.chemin[k - 1]); if (x > 0) bon += x; if (x < 0) descend = true; } if (bon >= 200 && descend) { syms = []; break; }
    }
    o = { brut: { mode: d.mode, H: H, a: a && [a.x, a.y], b: b && [b.x, b.y], chemin: tr && tr.chemin }, syms: syms, fond: H.map(function (l) { return l.map(function (n) { return { c: 'h' + n }; }); }), titre: 'Le relief', legende: [0, 1, 2, 3, 4, 5].map(function (n) { return ['h' + n, n * 100 + ' m']; }), lignes: [], lettres: true };
    var alt = [{ t: 'Les altitudes sont écrites sur la carte. Regarde bien !', altitudes: true }];
    if (d.mode === 'sommet') { o.cible = p; o.consigne = 'La couleur donne l’altitude. Touche le sommet, l’endroit le plus haut de l’île.'; o.aides = alt; o.fin = 'Le sommet est en ' + nomCase(p) + ', à 500 mètres d’altitude.'; return o; }
    if (d.mode === 'altitude') { bon = ha([a.x, a.y]); o.consigne = 'À quelle altitude se trouve' + (a.s === 'ruines' ? 'nt ' : ' ') + gras(S[a.s].le) + ' ?'; o.aides = [{ t: 'Regarde la couleur de cette case, puis cherche la même dans la légende.', vise: [[a.x, a.y]] }].concat(alt); o.fin = 'La couleur de la case indique ' + bon + ' m.'; return repondre(o, nombres(r, bon, [bon + 100, bon - 100, 500 - bon], 100), bon, function (x) { return x + ' m'; }); }
    if (d.mode === 'denivele') { haut = ha([b.x, b.y]); k = ha([a.x, a.y]); bon = haut - k; o.consigne = 'Lison grimpe. En bas, il y a ' + gras(S[a.s].le) + ' ; en haut, il y a ' + gras(S[b.s].le) + '. Combien de mètres les séparent en hauteur ?'; o.aides = [{ t: 'En bas : ' + k + ' m. En haut : ' + haut + ' m. Quelle est la différence ?', vise: [[a.x, a.y], [b.x, b.y]], altitudes: true }]; o.fin = haut + ' − ' + k + ' = ' + bon + ' m de dénivelé.'; return repondre(o, nombres(r, bon, [haut + k, haut, k, bon + 100], 100), bon, function (x) { return x + ' m'; }); }
    o.depart = tr.depart; o.routes = [tr.chemin]; haut = ha(tr.arrivee); k = ha(tr.depart); o.consigne = 'Lison suit le pointillé. Additionne seulement les montées : combien de mètres grimpe-t-elle en tout ?';
    o.aides = [{ t: 'Avance case par case : quand le nombre augmente, c’est une montée. Les descentes ne comptent pas.', altitudes: true }]; o.fin = 'Les montées ajoutées font ' + bon + ' m.'; return repondre(o, nombres(r, bon, [Math.abs(haut - k), bon + 100, bon - 100, haut], 100), bon, function (x) { return x + ' m'; });
  };

  // ---------- le plus rapide n'est pas toujours celui qu'on croit ----------
  var TERRAINS = [['sable', 'sable', 1], ['bois', 'forêt', 3], ['marais', 'marais', 5]];
  F.temps = function (d, r) {
    var t, a, b, g, x, y, routes, tot, mil, tri, sx, sy;
    function L(ordre) { var c = a.slice(), ch = [c]; ordre.forEach(function (v) { while (v[0] === 'x' ? c[0] !== v[1] : c[1] !== v[1]) { c = v[0] === 'x' ? [c[0] + Math.sign(v[1] - c[0]), c[1]] : [c[0], c[1] + Math.sign(v[1] - c[1])]; ch.push(c); } }); return ch; }
    for (t = 0; t < 5000; t++) {
      sx = r.n(2); sy = r.n(2); a = [sx ? d.w - 1 : 0, sy ? d.h - 1 : 0]; b = [sx ? 0 : d.w - 1, sy ? 0 : d.h - 1]; mil = r.entre(2, d.w - 3); g = [];
      for (y = 0; y < d.h; y++) { g.push([]); for (x = 0; x < d.w; x++) g[y].push(r.un([0, 0, 0, 1, 1, 2])); }
      routes = r.melange([L([['x', b[0]], ['y', b[1]]]), L([['y', b[1]], ['x', b[0]]]), L([['x', mil], ['y', b[1]], ['x', b[0]]])]);
      tot = routes.map(function (ch) { return ch.slice(1).reduce(function (n, c) { return n + TERRAINS[g[c[1]][c[0]]][2]; }, 0); }); tri = tot.slice().sort(function (p, q) { return p - q; });
      if (tri[1] - tri[0] >= 2 && tri[1] - tri[0] <= 6 && tri[2] > tri[1]) break;
    }
    var o = { brut: { grille: g, routes: routes, minutes: TERRAINS.map(function (z) { return z[2]; }) }, syms: [], depart: a, arrivee: b, routes: routes, abc: true, titre: 'Le temps de marche', fond: g.map(function (l) { return l.map(function (n) { return { c: 't' + TERRAINS[n][0] }; }); }), legende: TERRAINS.map(function (z) { return ['t' + z[0], z[1] + ' : ' + z[2] + ' min']; }), lignes: [],
      consigne: 'Les trois chemins ont autant de cases, mais on marche moins vite dans la forêt et dans les marais. Lequel est le plus rapide ?',
      aides: [{ t: 'Les minutes de chaque case sont écrites. Additionne-les le long de chaque chemin, sans la case de départ.', minutes: true }, { t: 'Le chemin A prend ' + tot[0] + ' min et le chemin B ' + tot[1] + ' min. Et le C ?', minutes: true }], fin: 'A : ' + tot[0] + ' min, B : ' + tot[1] + ' min, C : ' + tot[2] + ' min.' };
    return repondre(o, [0, 1, 2], tot.indexOf(tri[0]), function (i) { return 'ABC'[i]; });
  };

  // ---------- les nombres négatifs, puis les degrés du globe : le zéro est au milieu ----------
  F.repere = function (d, r) {
    var a = d.a, b = d.b, x, y, t, globe = d.globe;
    do { x = r.entre(-a, a); y = r.entre(-b, b); } while (!x || !y || Math.abs(x) === Math.abs(y) || x > 0 && y > 0);
    function lon(v) { return v ? Math.abs(v) * 10 + '° ' + (v < 0 ? 'ouest' : 'est') : '0°'; } function lat(v) { return v ? Math.abs(v) * 10 + '° ' + (v > 0 ? 'nord' : 'sud') : '0°'; }
    function nom(p) { return globe ? lat(p[1]) + ', ' + lon(p[0]) : '(' + moins(p[0]) + ' ; ' + moins(p[1]) + ')'; }
    function cas(p) { return [p[0] + a, b - p[1]]; }
    var c = cas([x, y]), o = { brut: { mode: d.mode, a: a, b: b, globe: !!globe, p: [x, y] }, axes: [a, b], syms: [], titre: globe ? 'Latitude et longitude' : 'Le point zéro',
      bas: serie(-a, a).map(function (v) { return globe ? (v ? Math.abs(v) * 10 + (v < 0 ? '°O' : '°E') : '0') : moins(v); }), gauche: serie(b, -b).map(function (v) { return globe ? (v ? Math.abs(v) * 10 + (v > 0 ? '°N' : '°S') : '0') : moins(v); }) };
    o.lignes = globe ? ['La ' + gras('latitude') + ' : au nord ou au sud de l’équateur.', 'La ' + gras('longitude') + ' : à l’est ou à l’ouest du méridien zéro.'] : ['Le premier nombre : vers la droite, ou vers la gauche s’il est ' + gras('négatif') + '.', 'Le second : vers le haut, ou vers le bas s’il est ' + gras('négatif') + '.'];
    var col = [[c[0], 0], [c[0], 2 * b]], lig = [[0, c[1]], [2 * a, c[1]]];
    if (d.mode === 'va') { o.cible = c; o.coffre = true; o.consigne = 'Le trésor est au point ' + gras(nom([x, y])) + '. Touche-le.'; o.aides = [{ t: globe ? 'Commence par la longitude : ' + lon(x) + '. C’est cette ligne.' : 'Commence par le premier nombre, ' + moins(x) + ' : le trésor est sur cette ligne.', trace: col }, { t: globe ? 'Puis la latitude : ' + lat(y) + '. Les deux lignes se croisent au trésor.' : 'Puis le second, ' + moins(y) + '. Les deux lignes se croisent au trésor.', trace: col, trace2: lig }]; o.fin = nom([x, y]) + ' : trouvé !'; return o; }
    var bon = [x, y], l, p0;
    if (d.mode === 'deplace') {
      do { p0 = [r.entre(-a, a), r.entre(-b, b)]; } while (p0[0] === x || p0[1] === y || p0[0] * x >= 0 && p0[1] * y >= 0);
      var dx = x - p0[0], dy = y - p0[1]; o.brut.de = p0; o.brut.dx = dx; o.brut.dy = dy; o.depart = cas(p0); o.chemin = marche8(cas(p0), [{ d: dx > 0 ? 'E' : 'O', n: Math.abs(dx) }, { d: dy > 0 ? 'N' : 'S', n: Math.abs(dy) }]);
      o.consigne = 'Lison part du point ' + gras(nom(p0)) + '. Elle avance de ' + gras(Math.abs(dx)) + ' vers la ' + (dx > 0 ? 'droite' : 'gauche') + ', puis de ' + gras(Math.abs(dy)) + ' vers le ' + (dy > 0 ? 'haut' : 'bas') + '. Où arrive-t-elle ?';
      o.aides = [{ t: 'Commence par aller vers la ' + (dx > 0 ? 'droite' : 'gauche') + '. En passant le zéro, le signe change.', trace: o.chemin.slice(0, Math.abs(dx) + 1) }, { t: 'Voici tout le trajet. Lis le nombre du bas, puis celui du côté.', trace: o.chemin }];
    } else { o.drapeau = c; o.consigne = globe ? 'À quelle latitude et à quelle longitude flotte le drapeau ?' : 'Sur quel point flotte le drapeau ?'; o.aides = [{ t: 'Descends le long de cette ligne pour lire ' + (globe ? 'la longitude' : 'le premier nombre') + '.', trace: col }, { t: 'Puis va sur le côté pour lire ' + (globe ? 'la latitude' : 'le second nombre') + '.', trace: col, trace2: lig }]; }
    o.fin = 'Oui : ' + nom(bon) + '.'; l = r.melange([bon].concat(r.melange([[-x, y], [x, -y], [-x, -y], [y, x]].filter(function (p) { return !globe || Math.abs(p[0]) <= 9; })).slice(0, 3)));
    t = l.map(String); o.brut.choix = l; o.larges = !!globe; o.choix = l.map(function (p) { return globe ? lat(p[1]).replace(/(nord|sud)/, function (m) { return m[0].toUpperCase(); }) + ' · ' + lon(p[0]).replace(/(est|ouest)/, function (m) { return m[0].toUpperCase(); }) : nom(p); }); o.reponse = t.indexOf(String(bon)); return o;
  };

  // ---------- les pancartes des coffres : une seule dit vrai (ou une seule ment) ----------
  F.menteurs = function (d, r) {
    var n = d.n, L = 'ABCD', t, ph, vrai, sol, i, tr;
    function vraies(x) { return ph.filter(function (p) { return (p.c === x) === p.oui; }).length; }
    for (t = 0; t < 9000; t++) {
      ph = []; for (i = 0; i < n; i++) ph.push({ c: r.n(n), oui: r.n(2) === 0 });
      vrai = d.mode === 'ment' ? n - 1 : 1; sol = []; for (i = 0; i < n; i++) if (vraies(i) === vrai) sol.push(i);
      if (sol.length === 1 && unique(ph.map(function (p) { return p.c + ' ' + p.oui; })) && ph.some(function (p) { return p.oui; }) && ph.some(function (p) { return !p.oui; })) break;
    }
    tr = sol[0]; var faux = r.un(serie(0, n - 1).filter(function (x) { return x !== tr; })), regle = d.mode === 'ment' ? 'Une seule pancarte ment.' : 'Une seule pancarte dit la vérité.';
    var o = { brut: { phrases: ph, vrai: vrai }, coffres: n, w: n, h: 1, syms: [], titre: 'Les pancartes', consigne: gras(regle) + ' Dans quel coffre est le trésor ?', solution: tr,
      lignes: ph.map(function (p, i) { return gras(L[i]) + ' : « Le trésor ' + (p.oui ? 'est' : 'n’est pas') + (p.c === i ? ' ici' : ' dans le coffre ' + L[p.c]) + '. »'; }),
      aides: [{ t: 'Fais comme si le trésor était en ' + L[faux] + ' : ' + (vraies(faux) || 'aucune') + ' pancarte' + s(vraies(faux)) + (vraies(faux) > 1 ? ' diraient vrai.' : ' ne dirait vrai.').replace(' ne dirait', vraies(faux) ? ' dirait' : ' ne dirait') + ' Cela ne va pas : essaie un autre coffre.' }, { t: 'Suppose que le trésor est en ' + L[tr] + ', puis relis chaque pancarte : vraie ou fausse ?' }], fin: 'Avec le trésor en ' + L[tr] + (d.mode === 'ment' ? ', une seule pancarte ment.' : ', une seule pancarte dit vrai.') };
    return repondre(o, serie(0, n - 1), tr, function (i) { return L[i]; });
  };

  D.missions['9'] = [
    { titre: 'Les huit vents', tresor: 'boussole', chute: 'Nord-est, sud-ouest : les huit vents n’ont plus de secret !', etapes: [
      { type: 'vents', w: 6, h: 5, jambes: 1 }, { type: 'vents', w: 7, h: 5, jambes: 2 }, { type: 'vents', w: 7, h: 5, jambes: 2 }, { type: 'vents', w: 7, h: 5, jambes: 3 }] },
    { titre: 'Les ordres du capitaine', tresor: 'coquillage', chute: 'À droite, à gauche : tu as gardé la tête froide dans les virages.', etapes: [
      { type: 'relatif', w: 7, h: 5, virages: 1 }, { type: 'relatif', w: 7, h: 5, virages: 2 }, { type: 'relatif', w: 7, h: 5, virages: 3, max: 2, mode: 'regard' }, { type: 'relatif', w: 7, h: 5, virages: 3 }] },
    { titre: 'Les deux guetteurs', tresor: 'longuevue', chute: 'Deux regards qui se croisent, et le trésor n’a plus de cachette.', etapes: [
      { type: 'croise', w: 6, h: 5 }, { type: 'croise', w: 7, h: 5 }, { type: 'croise', w: 7, h: 5, diagonales: true }, { type: 'croise', w: 7, h: 5, diagonales: true }] },
    { titre: 'Le message codé', tresor: 'cle', chute: 'Message déchiffré : la clé d’or est à toi !', etapes: [
      { type: 'message', w: 5, h: 4 }, { type: 'message', w: 6, h: 5 }, { type: 'message', w: 6, h: 5, cle: true }] },
    { titre: 'Mètres et kilomètres', tresor: 'piece', chute: 'Du petit carreau aux kilomètres : tu lis l’échelle comme un vrai capitaine.', etapes: [
      { type: 'kilometres', mode: 'km', w: 7, h: 5, unites: [500, 1000] }, { type: 'kilometres', mode: 'km', w: 7, h: 5, unites: [200, 250, 500] }, { type: 'kilometres', mode: 'inverse', w: 7, h: 5, unites: [100, 200, 250, 500] }, { type: 'kilometres', mode: 'vitesse', w: 7, h: 5, unites: [2, 3, 5, 10], jambes: 3 }] },
    { titre: 'L’île montagneuse', tresor: 'perle', chute: 'Une perle, tout là-haut ! Tu sais lire le relief d’une carte.', etapes: [
      { type: 'relief', mode: 'sommet', w: 7, h: 5 }, { type: 'relief', mode: 'altitude', w: 7, h: 5 }, { type: 'relief', mode: 'denivele', w: 7, h: 5 }, { type: 'relief', mode: 'montees', w: 7, h: 5 }] },
    { titre: 'Forêts et marais', tresor: 'bague', chute: 'Le plus rapide n’est pas toujours celui que l’on croit : bien calculé !', etapes: [
      { type: 'temps', w: 5, h: 3 }, { type: 'temps', w: 6, h: 4 }, { type: 'temps', w: 7, h: 5 }] },
    { titre: 'De l’autre côté du zéro', tresor: 'couronne', chute: 'À gauche du zéro, sous l’équateur : tu te repères sur toute la planète.', etapes: [
      { type: 'repere', mode: 'va', a: 3, b: 2 }, { type: 'repere', mode: 'lis', a: 4, b: 2 }, { type: 'repere', mode: 'deplace', a: 4, b: 2 }, { type: 'repere', mode: 'va', a: 3, b: 2, globe: true }, { type: 'repere', mode: 'lis', a: 3, b: 2, globe: true }] },
    { titre: 'Les coffres menteurs', tresor: 'diamant', chute: 'Aucune pancarte ne t’a trompé : le diamant est à toi !', etapes: [
      { type: 'menteurs', n: 3, mode: 'vrai' }, { type: 'menteurs', n: 3, mode: 'ment' }, { type: 'menteurs', n: 4, mode: 'vrai' }, { type: 'menteurs', n: 4, mode: 'ment' }] },
    { titre: 'La grande expédition', tresor: 'coffre', chute: 'Caps, relief, codes et calculs : le grand coffre récompense une vraie cartographe, un vrai cartographe !', etapes: [
      { type: 'vents', w: 7, h: 5, jambes: 3, degres: true }, { type: 'message', w: 7, h: 5, cle: true }, { type: 'relief', mode: 'montees', w: 7, h: 5 }, { type: 'croise', w: 7, h: 5, diagonales: true }, { type: 'kilometres', mode: 'vitesse', w: 7, h: 5, unites: [2, 4, 6, 10], jambes: 3 }] }
  ];
  D.missions['9'].forEach(function (q, i) { q.memo = i; });
  C.sortes = Object.keys(F); C.V8 = V8;
  if (node) module.exports = D;
})(typeof window !== 'undefined' ? window : this);
