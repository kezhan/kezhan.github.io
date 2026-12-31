/* Le programme de la journée, côté parent (joueurs/parents.html) : ajouter, changer, retirer un cours, et l'écrire dans l'agenda du téléphone. Tout reste sur l'appareil ; règles et mémoire : agenda.js. */
(function () {
  'use strict';
  var A = window.Agenda, $ = function (i) { return document.getElementById(i); }, SEMAINE = [1, 2, 3, 4, 5, 6, 0], id = '', change = '';
  function el(n, t, c) { var e = document.createElement(n); if (t !== undefined) e.textContent = t; if (c) e.className = c; return e; }
  function bouton(t, f) { var b = el('button', t); b.type = 'button'; b.onclick = f; return b; }
  function jeux() { var I = window.ILE_DES_JEUX; return I ? I.jeux.filter(function (j) { return /^jeu-/.test(j.dossier); }).sort(function (a, b) { return a.titre.localeCompare(b.titre); }) : []; }
  SEMAINE.forEach(function (k) { var l = el('label', undefined, 'jour'), c = el('input'); c.type = 'checkbox'; c.value = k; l.appendChild(c); l.appendChild(el('span', A.JOURS[k])); $('aJours').appendChild(l); });
  $('aOu').appendChild(new Option('En vrai : on y va', '')); jeux().forEach(function (j) { $('aOu').appendChild(new Option(j.titre, j.dossier)); });
  function cases() { return [].slice.call($('aJours').querySelectorAll('input')); }
  function vider() { change = ''; $('aNom').value = $('aPrendre').value = ''; $('aHeure').value = ''; $('aAvant').value = '10'; $('aOu').value = ''; cases().forEach(function (c) { c.checked = false; }); $('aAjouter').textContent = 'Ajouter au programme'; $('aAnnuler').hidden = true; }
  function montrer() {
    var d = A.lire(id), z = $('aListe'); z.textContent = ''; if (!d.l.length) z.appendChild(el('p', 'Rien pour le moment. Le programme est une invitation : sans lui, tout marche comme avant.', 'note'));
    d.l.forEach(function (x) {
      var r = el('div', undefined, 'cours'), q = el('div'), n = el('b', x.n), s = el('small'), b = el('div', undefined, 'rang'); n.setAttribute('translate', 'no'); q.appendChild(n); s.appendChild(el('span', x.j.length === 7 ? 'tous les jours' : SEMAINE.filter(function (k) { return x.j.indexOf(k) >= 0; }).map(function (k) { return A.JOURS[k]; }).join(', '))); s.appendChild(document.createTextNode(', ')); s.appendChild(el('span', A.heure(x.h))); q.appendChild(s); r.appendChild(q);
      b.appendChild(bouton('Changer', function () { change = x.i; $('aNom').value = x.n; $('aHeure').value = x.h; $('aAvant').value = String(x.a); $('aPrendre').value = x.q; $('aOu').value = x.u; cases().forEach(function (c) { c.checked = x.j.indexOf(+c.value) >= 0; }); $('aAjouter').textContent = 'Garder ce changement'; $('aAnnuler').hidden = false; $('aNom').focus(); }));
      b.appendChild(bouton('Retirer', function () { var e = A.lire(id); e.l = e.l.filter(function (y) { return y.i !== x.i; }); A.ecrire(id, e); if (change === x.i) vider(); dire('C’est retiré.'); montrer(); })); r.appendChild(b); z.appendChild(r);
    });
    $('aFichier').hidden = !d.l.length; $('aVoix').checked = !d.muet;
  }
  function dire(t) { $('aDit').textContent = t; }
  $('aForme').onsubmit = function (e) {
    e.preventDefault(); var d = A.lire(id), j = cases().filter(function (c) { return c.checked; }).map(function (c) { return +c.value; });
    if (!$('aNom').value.trim()) { dire('Quel cours, ou quelle activité ?'); return $('aNom').focus(); } if (!j.length) return dire('Choisissez au moins un jour.'); if (!$('aHeure').value) { dire('À quelle heure ?'); return $('aHeure').focus(); }
    if (!change && d.l.length >= A.MAX) return dire('Le programme est plein : retirez un cours d’abord.');
    var x = A.propre({ i: change || 'a' + Date.now().toString(36), n: $('aNom').value, j: j, h: $('aHeure').value.slice(0, 5), a: $('aAvant').value, q: $('aPrendre').value, u: $('aOu').value }); if (!x) return dire('À quelle heure ?');
    if (change) { d.l = d.l.map(function (y) { return y.i === change ? x : y; }); Object.keys(d.vus).forEach(function (k) { delete d.vus[k][x.i]; }); } else d.l.push(x);
    if (!A.ecrire(id, d)) return dire('Ce navigateur refuse de garder le programme.'); vider(); montrer(); dire('C’est noté.');
  };
  $('aAnnuler').onclick = function () { vider(); dire(''); };
  $('aVoix').onchange = function () { var d = A.lire(id); d.muet = this.checked ? 0 : 1; A.ecrire(id, d); };
  $('aFichier').onclick = function () { var a = el('a'), u = URL.createObjectURL(new Blob([A.ics(A.lire(id), new Date())], { type: 'text/calendar;charset=utf-8' })); a.href = u; a.download = 'programme.ics'; document.body.appendChild(a); a.click(); a.remove(); setTimeout(function () { URL.revokeObjectURL(u); }, 5000); dire('Ouvrez le fichier : votre agenda propose d’ajouter les cours, avec leur alarme.'); };
  window.AgendaParents = { montrer: function (qui) { if (qui !== id) { id = qui; vider(); dire(''); } montrer(); } };
})();
