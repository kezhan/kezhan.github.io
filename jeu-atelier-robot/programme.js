/* L'atelier du robot : le programme. À gauche les blocs, à droite le même programme en Python, ligne contre ligne. On touche un bloc de la palette pour le poser à la case « + » active ;
 * on touche un bloc posé pour le régler, le déplacer ou l'enlever. E.ouvrir(o) : o = { prog, cmd, max, fixe, simple, fige (rien ne se touche), robot, defauts, permis(cible), change(), dire(texte), bruit(nom) }. */
window.Editeur = (function () {
  'use strict';
  var P = window.Py, D = window.Dessins, $ = function (s) { return document.querySelector(s); }, o = null, place = null, choisi = null, E = {}, lignes = {}, blocs = {}, derniere = null;
  var ANGLES = [15, 30, 36, 45, 60, 72, 90, 108, 120, 135, 144, 150, 180], NOMS = { A: 'Avance', R: 'Recule', G: 'Tourne à gauche', D: 'Tourne à droite', P: 'Pivote, en tours de roue', M: 'Les deux moteurs', W: 'Attends', S: 'Stop', J: 'Avance jusqu’à', B: 'Répète', T: 'Toujours', Q: 'Tant que', I: 'Si' };
  var X = { moins: '<path d="M5 12h14"/>', plus: '<path d="M12 5v14M5 12h14"/>', poubelle: '<path d="M4.500 7h15M9.500 7V4.500h5V7M6.500 7l1 13h9l1-13M10 11v5.500M14 11v5.500"/>', haut: '<path d="M12 19V5M6 11l6-6 6 6"/>', bas: '<path d="M12 5v14M6 13l6 6 6-6"/>', ok: '<path d="M4.500 12.500l5 5L19.500 7"/>' };
  function svg(k) { return '<svg viewBox="0 0 24 24" aria-hidden="true">' + X[k] + '</svg>'; }
  function famille(t) { return /[ARVPGD]/.test(t) ? 'geste' : /[MWS]/.test(t) ? 'moteur' : t === 'J' ? 'capteur' : t === 'I' ? 'si' : 'boucle'; }
  function dessin(c) { return D.icone(c === 'G' || c === 'D' ? { t: 'V', c: c } : { t: c, c: c === 'P' ? 'D' : [], k: c === 'J' ? o.defauts.J : null }); }
  function valeur(b) {                                                                  // ce qui est écrit sur le bloc
    if (o.simple && 'ARV'.indexOf(b.t) >= 0) return ''; if (b.t === 'A' || b.t === 'R' || b.t === 'P') return P.virgule(b.n); if (b.t === 'V') return b.a + '°'; if (b.t === 'M') return b.g + '|' + b.d; if (b.t === 'W') return P.virgule(b.s) + ' s'; if (b.t === 'B') return '× ' + b.n;
    if (b.k) return b.k.q === 'distance' ? b.k.op + ' ' + b.k.v : b.t === 'J' && o.simple ? '' : null; return '';
  }

  E.ouvrir = function (x) { o = x; choisi = null; place = { id: null, k: 'c' }; var p = o.prog; if (p.length === 1 && p[0].c instanceof Array) { var vide = null; P.parcourir(p, function (b) { if (!vide && b.c instanceof Array && !b.c.length) vide = b; }); place = { id: vide ? vide.id : p[0].id, k: 'c' }; } E.dessiner(); };
  E.choisi = function () { return choisi; };
  function liste(q) { if (q.id === null) return o.prog; var t = P.trouver(o.prog, q.id); return t && t.b[q.k] || o.prog; }
  function complet() { return P.compter(o.prog) >= o.max; }
  function pose() { return !o.fixe && !o.fige && o.cmd.length; }

  /* ---------- les rangées ---------- */
  E.dessiner = function () {
    var z = $('#prog'), h = '', py = P.ecrire(o.prog), par = {}; py.forEach(function (l) { var c = l.id === null ? 'v' + l.vide + l.quoi : l.sous === 9 ? 'e' + l.id : 'b' + l.id; (par[c] = par[c] || []).push(l); }); z.className = (o.simple ? 'simple ' : '') + (o.fige ? 'fige' : '');
    function code(l) { return '<code>' + (l || []).map(function (x) { return '<span class="l" data-l="' + (x.id === null ? '' : x.id + '-' + x.sous) + '"><i>' + '    '.repeat(x.p) + '</i>' + colorer(x.t) + '</span>'; }).join('') + '</code>'; }
    function fente(id, k, p) { var ici = pose() && place.id === id && place.k === k, vide = id !== null && !(P.trouver(o.prog, id).b[k] || []).length; if ((!pose() || complet()) && !vide) return ''; h += '<div class="rang fente" style="--p:' + p + '">' + (pose() && !complet() ? '<button type="button" class="ajoute' + (ici ? ' ici' : '') + '" data-place="' + (id === null ? '' : id) + '" data-k="' + k + '" aria-label="' + (id === null ? 'Poser à la fin' : k === 's' ? 'Poser dans sinon' : 'Poser dans la boîte') + '" aria-pressed="' + ici + '">' + svg('plus') + '</button>' : '<span class="ajoute rien"></span>') + (vide ? code(par['v' + id + k]) : '<code></code>') + '</div>'; }
    function un(b, p) {
      var v = valeur(b); h += '<div class="rang" style="--p:' + p + '"><button type="button" class="bloc f-' + famille(b.t) + (choisi === b.id ? ' choisi' : '') + '" data-id="' + b.id + '" aria-label="' + P.mots(b).replace(/"/g, '') + '"' + (o.fige ? ' tabindex="-1"' : '') + '>' + D.icone(b) + (b.k && (b.t !== 'J' || !o.simple) ? D.capteur(b.k) : '') + (v ? '<b>' + v.replace('<', '&lt;') + '</b>' : '') + '</button>' + (o.simple ? '<span class="mots">' + P.mots(b) + '</span>' : '') + code(par['b' + b.id]) + '</div>';
      if (b.c instanceof Array) { b.c.forEach(function (x) { un(x, p + 1); }); fente(b.id, 'c', p + 1); } if (b.s instanceof Array) { h += '<div class="rang sinon" style="--p:' + p + '"><span class="etiq f-si">sinon</span>' + code(par['e' + b.id]) + '</div>'; b.s.forEach(function (x) { un(x, p + 1); }); fente(b.id, 's', p + 1); }
    }
    if (!o.simple) h += '<div class="rang tete"><span class="compte">' + (pose() ? P.compter(o.prog) + ' / ' + o.max : 'Blocs') + '</span><code><span class="l im"><u>from</u> robot <u>import</u> *</span></code></div>';
    o.prog.forEach(function (b) { un(b, 0); }); fente(null, 'c', 0); var haut = z.scrollTop; z.innerHTML = h; z.scrollTop = haut; lignes = {}; blocs = {}; derniere = null; [].forEach.call(z.querySelectorAll('.l[data-l]'), function (e) { lignes[e.dataset.l] = e; }); [].forEach.call(z.querySelectorAll('[data-id]'), function (e) { blocs[e.dataset.id] = e; });
    outils(); var a = choisi !== null ? blocs[choisi] : z.querySelector('.ajoute.ici'); if (a) voir(a);
  };
  function voir(a) { var z = $('#prog'), q = a.getBoundingClientRect(), r = z.getBoundingClientRect(); if (q.top < r.top + 2) z.scrollTop -= r.top - q.top + 6; else if (q.bottom > r.bottom - 2) z.scrollTop += q.bottom - r.bottom + 6; }
  function colorer(t) { return P.affiche(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"[a-z]+"|\b(while|for|in|if|else|not|pass|True)\b|\b\d+(\.\d+)?\b/g, function (x) { return x[0] === '"' ? '<q>' + x + '</q>' : /\d/.test(x[0]) ? '<em>' + x + '</em>' : '<u>' + x + '</u>'; }); }

  /* pendant que le robot roule : la ligne et le bloc en cours, et les boîtes autour */
  E.allumer = function (b, sous) {
    var c = b ? b.id + '-' + sous : null; if (c === derniere) return; derniere = c; [].forEach.call(document.querySelectorAll('#prog .on, #prog .dans'), function (e) { e.classList.remove('on', 'dans'); }); if (!b) return;
    if (lignes[c]) lignes[c].classList.add('on'); if (blocs[b.id]) { blocs[b.id].classList.add('on'); voir(blocs[b.id]); } var t = P.trouver(o.prog, b.id); while (t && t.p) { if (blocs[t.p.id]) blocs[t.p.id].classList.add('dans'); t = P.trouver(o.prog, t.p.id); }
  };
  E.signaler = function (b) { if (b && blocs[b.id]) { blocs[b.id].classList.add('rate'); voir(blocs[b.id]); } };
  E.figer = function (v) { o.fige = v; if (v) choisi = null; E.dessiner(); };

  /* ---------- la palette, ou les réglages du bloc choisi ---------- */
  function outils() {
    var z = $('#outils'), t = choisi !== null && P.trouver(o.prog, choisi); z.innerHTML = ''; z.className = t ? 'reglage' : 'palette'; if (o.fige || !t && !pose()) { z.hidden = true; return; } z.hidden = false;
    if (!t) { z.innerHTML = o.cmd.map(function (c) { return '<button type="button" class="outil' + (complet() ? ' plein' : '') + ' f-' + famille(c) + '" data-t="' + c + '" aria-label="' + NOMS[c] + '">' + dessin(c) + '</button>'; }).join(''); return; }
    regler(z, t);
  }
  function bouton(z, cl, h, nom, f) { var b = document.createElement('button'); b.type = 'button'; b.className = cl; b.innerHTML = h; b.setAttribute('aria-label', nom); b.onclick = f; z.appendChild(b); return b; }
  function regler(z, t) {
    var b = t.b, rang;
    function essai(f) { if (!o.permis(b.id)) return; f(); o.bruit('pose'); o.change(b.id); E.dessiner(); o.dire(P.mots(b), true); }
    function nouveau() { rang = document.createElement('div'); rang.className = 'rangee'; z.appendChild(rang); return rang; }
    function compteur(nom, cle, min, max, pas, fmt, saut) {
      var g = document.createElement('div'); g.className = 'compteur'; g.dataset.cle = cle; g.setAttribute('role', 'group'); g.setAttribute('aria-label', nom); var cible = cle === 'v' ? b.k : b;
      function va(s) { var v = cible[cle]; if (saut) { var i = saut.indexOf(v); v = saut[Math.max(0, Math.min(saut.length - 1, i + s))]; } else v = Math.max(min, Math.min(max, Math.round((v + s * pas) * 100) / 100)); if (v !== cible[cle]) essai(function () { cible[cle] = v; }); }
      bouton(g, 'pas', svg('moins'), 'Moins : ' + nom, function () { va(-1); }); var u = document.createElement('output'); u.innerHTML = '<small>' + nom + '</small>' + fmt(cible[cle]); g.appendChild(u); bouton(g, 'pas', svg('plus'), 'Plus : ' + nom, function () { va(1); }); rang.appendChild(g);
    }
    function choix(l, vu, f) { l.forEach(function (q) { bouton(rang, 'choix' + (vu === q[0] ? ' vu' : ''), q[1], q[2], function () { essai(function () { f(q[0]); }); }).setAttribute('aria-pressed', vu === q[0]); }); }
    nouveau(); var id = function (v) { return P.virgule(v); };
    if (!o.simple && 'ARP'.indexOf(b.t) >= 0) compteur('tours', 'n', 0.5, 12, 0.5, id); if (b.t === 'V' && !o.simple) compteur('degrés', 'a', 0, 0, 0, function (v) { return v + '°'; }, ANGLES);
    if ((b.t === 'V' || b.t === 'P') && !o.simple) choix([['G', D.icone({ t: b.t, c: 'G' }), 'Vers la gauche'], ['D', D.icone({ t: b.t, c: 'D' }), 'Vers la droite']], b.c, function (v) { b.c = v; });
    if (b.t === 'M') { compteur('gauche', 'g', -100, 100, 10, id); compteur('droite', 'd', -100, 100, 10, id); } if (b.t === 'W') compteur('secondes', 's', 0.5, 20, 0.5, id); if (b.t === 'B') compteur('fois', 'n', 2, 12, 1, function (v) { return '× ' + v; });
    if (b.k && !o.simple) {
      var S = ['couleur', 'distance', 'contact'].filter(function (q) { return o.robot()[q]; }); if (S.length > 1) choix(S.map(function (q) { return [q, D.capteur({ q: q, v: 'rouge' }), 'Capteur : ' + q]; }), b.k.q, function (q) { b.k = q === 'couleur' ? { q: q, v: 'noir' } : q === 'distance' ? { q: q, op: '<', v: 10 } : { q: q }; });
      if (b.k.q === 'couleur') { if (S.length > 1) nouveau(); choix(P.COULEURS.map(function (c) { return [c, D.capteur({ q: 'couleur', v: c }), 'La couleur : ' + c]; }), b.k.v, function (c) { b.k.v = c; }); } if (b.k.q === 'distance') { choix([['<', '&lt;', 'Moins de'], ['>', '&gt;', 'Plus de']], b.k.op, function (c) { b.k.op = c; }); compteur('cm', 'v', 5, 80, 5, id); }
      if (b.k.q !== 'distance' && !o.fixe) { bouton(rang, 'choix non' + (b.k.non ? ' vu' : ''), b.k.q === 'couleur' ? '≠' : 'non', 'Le contraire', function () { essai(function () { if (b.k.non) delete b.k.non; else b.k.non = true; }); }).setAttribute('aria-pressed', !!b.k.non); }
    }
    if (rang.children.length > 2 || b.t === 'M' || b.k) nouveau(); rang.classList.add('gestes');
    if (!o.fixe) {
      bouton(rang, 'geste enlever', svg('poubelle'), 'Enlever ce bloc', function () { if (!o.permis(b.id, 'enleve')) return; t.l.splice(t.i, 1); choisi = null; if (place.id !== null && !P.trouver(o.prog, place.id)) place = { id: null, k: 'c' }; o.bruit('enleve'); o.change(b.id); E.dessiner(); });
      if (t.l.length > 1) { bouton(rang, 'geste monter', svg('haut'), 'Monter ce bloc', function () { bouge(t, -1); }).disabled = t.i === 0; bouton(rang, 'geste descendre', svg('bas'), 'Descendre ce bloc', function () { bouge(t, 1); }).disabled = t.i === t.l.length - 1; }
    }
    bouton(rang, 'geste fini', svg('ok'), 'C’est réglé', function () { choisi = null; E.dessiner(); });
  }
  function bouge(t, s) { if (!o.permis(t.b.id)) return; t.l.splice(t.i, 1); t.l.splice(t.i + s, 0, t.b); o.bruit('pose'); o.change(t.b.id); E.dessiner(); }
  function ajouter(c) {
    if (complet()) { o.bruit('non'); o.dire('Tu as posé tous tes blocs : ' + o.max + ' en tout. Touche un bloc pour l’enlever ou le changer.'); return; } var t = c === 'G' || c === 'D' ? 'V' : c, b = P.neuf(t, c === 'G' || c === 'D' ? { c: c } : t === 'J' || t === 'Q' || t === 'I' ? { k: o.defauts[t] } : {}); if (t === 'I' && o.defauts.sansSinon) delete b.s;
    if (!o.permis(b.id, 'pose')) return; liste(place).push(b); if (b.c instanceof Array) place = { id: b.id, k: 'c' }; o.bruit('pose'); o.change(b.id); E.dessiner(); o.dire(o.simple && 'AV'.indexOf(t) >= 0 ? NOMS[c] + '.' : P.mots(b), true);
  }
  $('#outils').addEventListener('click', function (ev) { var b = ev.target.closest('[data-t]'); if (b && o && !o.fige) ajouter(b.dataset.t); });
  $('#prog').addEventListener('click', function (ev) {
    if (!o || o.fige) return; var q = ev.target.closest('[data-place]'), b = ev.target.closest('.rang') && ev.target.closest('.rang').querySelector('[data-id]');
    if (q) { place = { id: q.dataset.place ? +q.dataset.place : null, k: q.dataset.k }; choisi = null; o.bruit('pose'); E.dessiner(); return; }
    if (b) { var id = +b.dataset.id, x = P.trouver(o.prog, id).b; if (o.fixe && 'TS'.indexOf(x.t) >= 0) { o.dire(P.mots(x), true); return; } choisi = choisi === id ? null : id; E.dessiner(); if (choisi !== null) o.dire(P.mots(x), true); var n = document.querySelector('#prog [data-id="' + id + '"]'); if (n) n.focus({ preventScroll: true }); }
  });
  return E;
})();
