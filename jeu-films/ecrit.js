/* Écrire à la main dans un film : un mot ou une date, au doigt ou au stylet. Les lettres viennent de jeu-ecriture/modeles.js (window.Modeles), trait par trait ;
 * les caractères chinois sont des traits simples, donnés ici, dans l'ordre où on les apprend.
 *   Ecrit.lire(encre, ['3', '4', '5'], 'chiffres') -> { mot } ou null : ce que l'enfant a écrit sans modèle
 *   Ecrit.modele('vent', 'cur' | 'caps' | 'chiffres' | 'chinois' | 'signes') -> { traits: [[{x, y}…]…], b: boîte }   Ecrit.juge(encre, modele, libre) -> { ok, texte }
 * Ici on accueille : le jugement dit s'il manque un bout, si le trait s'éloigne ou s'il est parti à l'envers, et ne bloque jamais.
 * Les mots (attachés ou en capitales) passent devant le juge commun, ../ecriture/juge.js : il reconnaît les lettres et dit laquelle revoir. Il se charge
 * tout seul après la page ; quand il hésite, il redemande, et l'enfant peut toujours garder le sien. Tant qu'il n'est pas là, et pour les dates et le chinois, on garde le regard simple ci-dessous. */
(function (racine) {
  'use strict';
  var CHINOIS = { '人': [[[150, 18], [146, 90], [112, 190], [18, 285]], [[150, 105], [190, 200], [286, 282]]] };
  var SIGNES = { '<': [[[165, -265], [25, -150], [165, -35]]], '>': [[[25, -265], [165, -150], [25, -35]]], '=': [[[20, -200], [180, -200]], [[20, -100], [180, -100]]],
    // la tête de bœuf du Sinaï (les cornes, puis la tête) et l'alef des Phéniciens (la tête couchée, en deux traits, puis la barre) : le film « boeuf »
    'bœuf': [[[20, -290], [22, -250], [40, -215], [75, -195], [140, -190], [205, -195], [240, -215], [258, -250], [260, -290]], [[75, -195], [85, -130], [110, -60], [140, -15], [170, -60], [195, -130], [205, -195]]],
    'alef': [[[270, -245], [20, -150]], [[20, -150], [270, -55]], [[165, -285], [165, -15]]] };
  function boite(tr) { var b = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 }; tr.forEach(function (t) { t.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); }); return b; }
  function pas(pts, n) { var o = [pts[0]], i, a, b, d, k, j; for (i = 1; i < pts.length; i++) { a = pts[i - 1]; b = pts[i]; d = Math.hypot(b.x - a.x, b.y - a.y); k = Math.max(1, Math.ceil(d / n)); for (j = 1; j <= k; j++) o.push({ x: a.x + (b.x - a.x) * j / k, y: a.y + (b.y - a.y) * j / k }); } return o; }
  function modele(mot, style) {
    var M = racine.Modeles, t = [], x = 0;
    if (style === 'chinois') mot.split('').forEach(function (c) { CHINOIS[c].forEach(function (l) { t.push(pas(l.map(function (p) { return { x: p[0] + x, y: p[1] }; }), 6)); }); x += 330; });
    else if (style === 'signes') SIGNES[mot].forEach(function (l) { t.push(pas(l.map(function (p) { return { x: p[0], y: p[1] }; }), 6)); });
    else if (style === 'chiffres') mot.split('').forEach(function (c) { if (c === '−') { t.push(pas([{ x: x, y: -150 }, { x: x + 105, y: -150 }], 6)); x += 165; return; } var f = M.serie('chiffre', [c])[0].traits, b = boite(f.map(function (u) { return u.pts; })); f.forEach(function (u) { t.push(u.pts.map(function (p) { return { x: p.x - b.x0 + x, y: p.y }; })); }); x += b.x1 - b.x0 + 60; });
    else t = (style === 'caps' ? M.capitales(mot.toUpperCase()) : M.mot(mot)).traits.map(function (u) { return u.pts; });
    return { traits: t, b: boite(t), mot: style === 'caps' ? mot.toUpperCase() : mot, style: style };
  }
  // encre : les traits de l'enfant, dans le repère du modèle. libre : écrit à côté, on ramène d'abord l'encre à la place et à la taille du modèle.
  function juge(encre, m, libre) {
    var r = regard(encre, m, libre), v; if (r.vide || !racine.Juge || !m.mot || m.style !== 'cur' && m.style !== 'caps') return r;
    try { v = racine.Juge.mot(encre.filter(function (t) { return t.length; }).map(function (t) { return t.map(function (p) { return { x: p.x, y: p.y }; }); }), m.mot, { langue: 'fr' }); } catch (e) { return r; }
    if (v.avis === 'bien' || v.avis === 'presque') { if (!r.ok) { r.ok = true; r.texte = 'Bien écrit ! On le lit sans hésiter.'; } }
    else if ((v.avis === 'refaire' || v.avis === 'doute') && v.conseil && v.conseil.texte) { r.ok = false; r.texte = v.conseil.texte; }
    return r;
  }
  function charge() {      // le juge commun, dans l'ordre ; s'il manque un fichier, le film continue sans lui
    var l = ['cursive', 'regard', 'lettres', 'juge'].filter(function (f) { return !(f === 'cursive' && racine.Cursive); }), ici = (document.currentScript && document.currentScript.src || '').replace(/[^\/]*$/, '');
    (function un() { var f = l.shift(), s; if (!f) return; s = document.createElement('script'); s.src = ici + '../ecriture/' + f + '.js'; s.onload = un; document.head.appendChild(s); })();
  }
  function regard(encre, m, libre) {
    var h = m.b.y1 - m.b.y0, l = m.b.x1 - m.b.x0, tol = Math.max(30, Math.min(h, 330) * 0.15), E = encre.filter(function (t) { return t.length; }).map(function (t) { return pas(t, 8); }), pts = [], long = 0;
    if (!E.length) return { ok: false, vide: true, texte: 'Pose ton doigt sur la feuille, et écris.' };
    if (libre) { var b = boite(E), k = Math.min(4, Math.max(0.2, Math.min(l / Math.max(20, b.x1 - b.x0), h / Math.max(20, b.y1 - b.y0)))), kx = Math.min(k * 1.5, Math.max(k / 1.5, l / Math.max(20, b.x1 - b.x0))), ky = Math.min(k * 1.5, Math.max(k / 1.5, h / Math.max(20, b.y1 - b.y0))); E = E.map(function (t) { return t.map(function (p) { return { x: m.b.x0 + (p.x - b.x0) * kx, y: m.b.y0 + (p.y - b.y0) * ky }; }); }); tol *= 1.5; }
    E.forEach(function (t) { t.forEach(function (p) { pts.push(p); }); }); var M = [], manque = [0, 0, 0], total = [0, 0, 0], loin = 0, somme = 0, bon = 0, endroit = 0, envers = 0;
    m.traits.forEach(function (t, i) { var u = t.length < 2 ? t : pas(t, 14); u.forEach(function (p, j) { M.push({ x: p.x, y: p.y, i: i, j: j }); }); });
    M.forEach(function (p) { var z = Math.min(2, Math.floor(3 * (p.x - m.b.x0) / Math.max(1, l))), vu = pts.some(function (q) { return Math.abs(q.x - p.x) < tol && Math.abs(q.y - p.y) < tol && Math.hypot(q.x - p.x, q.y - p.y) < tol; }); total[z]++; if (vu) bon++; else manque[z]++; });
    E.forEach(function (t) { var av = null; t.forEach(function (p, n) { var d = 1e9, q = null; M.forEach(function (r) { var e = Math.hypot(r.x - p.x, r.y - p.y); if (e < d) { d = e; q = r; } }); somme += Math.min(d, 90); if (d > tol * 1.25) loin++; if (n % 3 === 0) { if (av && av.i === q.i && Math.abs(q.j - av.j) < 9) { if (q.j > av.j) endroit += q.j - av.j; else envers += av.j - q.j; } av = q; } }); });
    long = pts.length; var r = { couvre: bon / M.length, loin: loin / long, moyen: somme / long / Math.max(100, h), sens: endroit + envers > 4 ? endroit / (endroit + envers) : 1 }, seuil = libre ? 0.7 : 0.78;
    r.ok = r.couvre >= seuil && r.loin <= (libre ? 0.3 : 0.2);
    if (r.ok) r.texte = r.sens < 0.4 ? 'On le lit très bien ! Un secret : la plupart de tes traits partent à l’envers. Suis le point vert.' : r.couvre > 0.95 && r.loin < 0.05 ? 'Quelle belle main ! On le lit d’un coup d’œil.' : 'Bien écrit ! On le lit sans hésiter.';
    else { var part = manque.map(function (x, i) { return total[i] ? x / total[i] : 0; }), pire = part.indexOf(Math.max.apply(null, part)); r.texte = r.loin > 0.45 ? 'Tu as fait à ta façon ! Pour qu’on te lise, passe plus près des pointillés.' : r.couvre < seuil && part[pire] > 0.3 ? ['On devine déjà ! Il manque un peu le début.', 'On devine déjà ! Il manque un peu le milieu.', 'On devine déjà ! Il manque un peu la fin.'][pire] : 'On peut te lire ! Va plus doucement dans les virages, et ce sera parfait.'; }
    return r;
  }
  // lire ce que l'enfant a écrit sans modèle : parmi quelques réponses possibles, celle qui ressemble le plus ; null si rien ne ressemble
  function lire(encre, parmi, style) {
    var E = encre.filter(function (t) { return t.length; }), bon = null; if (!E.length) return null; var b = boite(E), large = (b.x1 - b.x0) / Math.max(1, b.y1 - b.y0);
    parmi.forEach(function (mot) { var m = modele(mot, style), r = regard(encre, m, true), l = (m.b.x1 - m.b.x0) / (m.b.y1 - m.b.y0), v = r.couvre - 1.3 * r.loin - 0.55 * Math.abs(Math.log(Math.max(0.12, large) / Math.max(0.12, l))) - (r.moyen || 0) * 2.2 - 0.05 * Math.abs(E.length - m.traits.length); if (!bon || v > bon.v) bon = { mot: mot, v: v, couvre: r.couvre }; });
    return bon.couvre > 0.6 && bon.v > 0.05 ? bon : null;
  }
  var E = { lire: lire, SIGNES: SIGNES, modele: modele, juge: juge, boite: boite, CHINOIS: CHINOIS }; if (typeof module !== 'undefined') module.exports = E; else { racine.Ecrit = E; charge(); }
})(typeof window === 'undefined' ? this : window);
