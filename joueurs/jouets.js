/* « Nos jouets » et « Quoi acheter ? » (espace des parents), et « Avec nos jouets » (la page des points de l'enfant). Les jouets eux-mêmes sont dans jouets-liste.js.
 * La liste cochée est celle de la maison, pour tous les enfants : « joueurs-jouets » = [codes]. Elle reste dans ce navigateur. « Quoi acheter ? » n'est jamais montré à l'enfant : ni marque, ni prix, ni lien de magasin, et d'abord ce qui est gratuit. */
(function () {
  'use strict';
  var T = window.Jouets, J = window.Joueurs, M = window.Missions, CLE = 'joueurs-jouets', $ = function (i) { return document.getElementById(i); }; if (!T || !J || !J.possible) return;
  function creer(t, x, c) { var e = document.createElement(t); if (x !== undefined && x !== '') e.textContent = x; if (c) e.className = c; return e; }
  function bouton(x, f, c) { var b = creer('button', x, c); b.type = 'button'; b.onclick = f; return b; }
  function image(t) { var s = creer('span', '', 'dessin'); s.innerHTML = T.dessin(t); return s; }
  function noms(d) { var n = window.LiensJeux && LiensJeux.noms[d], l = window.ILE_DES_JEUX ? window.ILE_DES_JEUX.jeux.filter(function (x) { return x.dossier === d; })[0] : null; return n || l && l.titre || d; }
  function nous() { var l = J.lire(CLE, []); return T.LISTE.filter(function (t) { return Array.isArray(l) && l.indexOf(t.i) >= 0; }).map(function (t) { return t.i; }); }
  function garder(l) { J.ecrire(CLE, l); }
  function a(i) { return nous().indexOf(i) >= 0; }

  /* ---------- l'enfant : trois essais avec les jouets de la maison ; ceux qu'il n'a jamais faits passent devant, et ils changent chaque jour ---------- */
  function code(t, e) { return 'labo/jouet/' + t.i + '/' + e[0]; }
  function proposer(id, combien, jour) {
    var ici = nous(), tours = T.LISTE.filter(function (t) { return ici.indexOf(t.i) >= 0; }).map(function (t, n) { return t.e.map(function (e, k) { var m = M.une(id, code(t, e)); return { t: t, e: e, i: code(t, e), attend: !!(m && m.attend), fois: m ? m.fois : 0, o: (n * 7 + k * 5 + jour * 11) % 97 }; }).sort(function (x, y) { return (y.attend - x.attend) || x.fois - y.fois || x.o - y.o; })[0]; });
    return tours.sort(function (x, y) { return (y.attend - x.attend) || x.fois - y.fois || x.o - y.o; }).slice(0, combien);      // un essai par jouet : jamais trois fois le même
  }
  function enfant(z, id, ouvrir) {
    var l = proposer(id, 3, Math.floor(Date.now() / 864e5)), g; z.textContent = ''; z.hidden = !l.length; if (!l.length) return; z.appendChild(creer('h2', 'Avec nos jouets')); g = creer('div', '', 'cartes');
    l.forEach(function (x) { var b = bouton('', function () { ouvrir(x); }, 'mission' + (x.attend ? ' attend' : '')); b.dataset.essai = x.i; b.appendChild(image(x.t)); b.appendChild(creer('span', x.e[1], 'nom')); b.appendChild(creer('b', x.fois ? '+5' : '+15', 'prix')); b.appendChild(creer('small', x.attend ? 'À montrer' : x.t.n)); g.appendChild(b); }); z.appendChild(g);
  }

  /* ---------- le parent ---------- */
  var choisi = '';
  function revoir(j) {      // les sujets où le cahier a vu des erreurs au dernier contrôle
    var su = (J.partieDe(j.id, 'cahier-ecole') || {}).su || {}, n = {}; (window.Cahiers || []).forEach(function (p) { p.parties.forEach(function (x) { var k = x.lignes.filter(function (l) { var v = su[p.id + '/' + l[0]]; return Array.isArray(v) && !v[1]; }).length; if (k) T.SUJETS.forEach(function (s) { if (s[2] && s[2].test(p.matiere + '/' + x.nom)) n[s[0]] = (n[s[0]] || 0) + k; }); }); }); return n;
  }
  function parent(j) {
    var z = $('jListe'), ici = nous(); z.textContent = ''; $('jCombien').textContent = ici.length ? ici.length + (ici.length > 1 ? ' genres de jouets cochés.' : ' genre de jouets coché.') + ' La page « Mes points » en propose chaque jour des essais.' : 'Rien de coché pour l’instant.';
    T.LISTE.forEach(function (t) { var b = bouton('', function () { var l = nous(), k = l.indexOf(t.i); if (k < 0) l.push(t.i); else l.splice(k, 1); garder(l); parent(j); var f = z.querySelector('[data-jouet="' + t.i + '"]'); if (f) f.focus({ preventScroll: true }); }); b.dataset.jouet = t.i; b.setAttribute('aria-pressed', String(ici.indexOf(t.i) >= 0)); b.appendChild(image(t)); b.appendChild(creer('span', t.n)); if (t.x) b.appendChild(creer('small', t.x)); z.appendChild(b); });
    acheter(j);
  }
  function liens(t, d) { var g = creer('div', '', 'rang'); t.jeux.forEach(function (k) { var l = creer('a', noms(k), 'bouton jeu'); l.href = '../' + k + '/'; g.appendChild(l); }); d.appendChild(g); }
  function acheter(j) {
    var n = revoir(j), s = $('aSujets'), z = $('aCorps'), l, dedans; if (!T.SUJETS.some(function (x) { return x[0] === choisi; })) choisi = T.SUJETS.slice().sort(function (x, y) { return (n[y[0]] || 0) - (n[x[0]] || 0); })[0][0];
    s.textContent = ''; T.SUJETS.forEach(function (x) { var b = bouton(x[1], function () { choisi = x[0]; acheter(j); }); b.dataset.sujet = x[0]; b.setAttribute('aria-pressed', String(x[0] === choisi)); if (n[x[0]]) b.appendChild(creer('small', 'à revoir')); s.appendChild(b); });
    z.textContent = ''; l = T.LISTE.filter(function (t) { return t.s.indexOf(choisi) >= 0; }).sort(function (x, y) { return x.s.indexOf(choisi) - y.s.indexOf(choisi); }); dedans = l.filter(function (t) { return a(t.i); });
    function fiche(t, chez) { var d = creer('div', '', 'notion jouet'), c = creer('div'); d.appendChild(image(t)); c.appendChild(creer('h4', t.n)); c.appendChild(creer('p', t.dit)); if (chez) c.appendChild(creer('p', 'À essayer : ' + t.e[0][2] + ' ' + t.e[0][3])); else { var q = creer('p'); q.appendChild(creer('b', 'Sans rien acheter : ')); q.appendChild(document.createTextNode(t.sans)); c.appendChild(q); } if (t.g) c.appendChild(creer('p', t.g, 'prudence')); liens(t, c); d.appendChild(c); return d; }
    if (dedans.length) { z.appendChild(creer('h3', 'Déjà chez vous')); dedans.forEach(function (t) { z.appendChild(fiche(t, true)); }); }
    l = l.filter(function (t) { return !a(t.i); }).slice(0, 3); if (l.length) { z.appendChild(creer('h3', dedans.length ? 'Pour varier, plus tard' : 'Ce qui peut aider')); if (dedans.length) z.appendChild(creer('p', 'Rien ne presse : ce que vous avez suffit pour ce sujet.', 'note')); l.forEach(function (t) { z.appendChild(fiche(t, false)); }); }
  }
  window.NosJouets = { nous: nous, proposer: proposer, enfant: enfant, parent: parent, code: code };
})();
