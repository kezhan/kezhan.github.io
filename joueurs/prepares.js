/* Préparer un contrôle de l'école : dans son espace, le parent coche ce que la maîtresse ou le maître a annoncé ; le cahier (jeu-programme) le propose à l'enfant, qui s'entraîne puis fait l'épreuve.
 * Gardé par enfant dans « cahier-ecole-prepares » : [{ x numéro, t préparé le, nom, p programme, l [identifiants des lignes], n questions, d 'AAAA-MM-JJ' ou '' }].
 * Les notes restent avec les autres contrôles, dans « cahier-ecole » : { i: -2, x numéro, nom, r [lignes ratées] }. Rien n'est jamais fermé, aucun point n'est perdu. */
(function () {
  'use strict';
  var CLE = 'cahier-ecole-prepares', J = window.Joueurs, MAX = 12;
  function jour(d) { var a = /^(\d{4})-(\d\d)-(\d\d)$/.exec(d || ''), x = a && new Date(+a[1], a[2] - 1, +a[3]); return x && x.getMonth() === a[2] - 1 ? x : null; }
  function propre(v) {
    return (Array.isArray(v) ? v : []).filter(function (c) { return c && typeof c === 'object' && +c.x > 0 && typeof c.p === 'string' && Array.isArray(c.l); }).map(function (c) {
      var p = (window.Cahiers || window.Programmes || []).filter(function (y) { return y.id === c.p; })[0], ids = {}, l; if (!p) return null; p.parties.forEach(function (pa) { pa.lignes.forEach(function (y) { ids[y[0]] = 1; }); });
      l = c.l.filter(function (y, i) { return ids[y] === 1 && c.l.indexOf(y) === i; }); return l.length ? { x: +c.x, t: +c.t || +c.x, nom: String(c.nom || 'Contrôle').slice(0, 40), p: c.p, l: l, n: [5, 10, 15, 20].indexOf(+c.n) < 0 ? 10 : +c.n, d: jour(c.d) ? c.d : '' } : null;
    }).filter(Boolean).slice(-MAX);
  }
  function liste(id) { try { return propre(id && J ? J.partieDe(id, CLE) : JSON.parse(localStorage.getItem(CLE))); } catch (e) { return []; } }
  function garder(id, l) { var a = J.actif(); J.ecrire(a && a.id === id ? CLE : 'joueurs-sac-' + id + ':' + CLE, l); }
  function minuit() { var n = new Date(); return new Date(n.getFullYear(), n.getMonth(), n.getDate()); }
  // dans combien de jours ; null sans date
  function dans(c) { var d = jour(c.d); return d ? Math.round((d - minuit()) / 864e5) : null; }
  // l'enfant le voit jusqu'au jour dit ; sans date, un mois
  function aVoir(id) { return liste(id).filter(function (c) { var n = dans(c); return n === null ? Date.now() - c.t < 30 * 864e5 : n >= 0; }).sort(function (a, b) { var x = dans(a), y = dans(b); return (x === null ? 99 : x) - (y === null ? 99 : y); }); }
  function quand(c) { var n = dans(c); return n === null ? '' : n === 0 ? 'c’est aujourd’hui' : n === 1 ? 'c’est demain' : (n < 0 ? 'c’était ' : 'c’est ') + jour(c.d).toLocaleDateString('fr-FR', { weekday: 'long', day: 'numeric', month: 'long' }); }
  // les questions : chaque ligne une fois, puis on revient d'abord à ce qui n'est pas encore su ; s'il y a trop de lignes, les moins sues passent devant
  function tirer(c, lignes, su, melanger) {
    var l = lignes.filter(function (y) { return c.l.indexOf(y.id) >= 0; }), sait = function (y) { return su[y.cle] && su[y.cle][1] ? 1 : 0; }, t = [], tour; if (!l.length) return t;
    while (t.length < c.n) { tour = melanger(l).sort(function (a, b) { return sait(a) - sait(b); }); t = t.concat(tour); } return melanger(t.slice(0, c.n));
  }
  window.Prepares = { liste: liste, aVoir: aVoir, quand: quand, dans: dans, tirer: tirer, propre: propre };

  /* ---------- l'espace des parents ---------- */
  function creer(t, x, c) { var e = document.createElement(t); if (x !== undefined && x !== '') e.textContent = x; if (c) e.className = c; return e; }
  function bouton(x, f, c) { var b = creer('button', x, c); b.type = 'button'; b.onclick = f; return b; }
  function champ(nom, e) { var l = creer('label', '', 'champ'); l.appendChild(creer('span', nom)); l.appendChild(e); return l; }
  function s(n, t) { return n + ' ' + t + (n > 1 ? 's' : ''); }
  // la page proposée : celle que l'enfant a ouverte dans son cahier, sinon la classe de l'âge de sa fiche
  function page(j, P) { var m = J.partieDe(j.id, 'cahier-ecole') || {}, vu = P.filter(function (p) { return p.id === m.classe; })[0]; if (vu) return vu; function ec(p) { var a = p.id.split('-'), k = 99; (window.PaysEcole || []).forEach(function (y) { if (y.id === a[0]) y.classes.forEach(function (z) { if (z[0] === a[1]) k = Math.abs(z[2] - j.age); }); }); return k; } return P.slice().sort(function (a, b) { return ec(a) - ec(b); })[0]; }
  window.Prepares.parent = function (j, z, dit) {
    var P = (window.Cahiers || []).filter(function (p) { return !p.oral; }), cours = liste(j.id), m = J.partieDe(j.id, 'cahier-ecole') || {}, notes = Array.isArray(m.controles) ? m.controles : [], ouvert = null; z.textContent = '';
    if (!P.length) return;
    z.appendChild(creer('p', 'Un contrôle est annoncé en classe ? Cochez ce qu’il contient. ' + j.nom + ' le trouvera dans son cahier, pourra s’entraîner, puis faire l’épreuve sans aide.', 'note'));
    cours.slice().reverse().forEach(function (c) {
      var p = P.filter(function (y) { return y.id === c.p; })[0], d = creer('div', '', 'notion prepare'), t = notes.filter(function (n) { return n && n.i === -2 && n.x === c.x; }), der = t[t.length - 1], r = creer('div', '', 'rang'), noms = {}; if (!p) return;
      p.parties.forEach(function (pa) { pa.lignes.forEach(function (y) { noms[y[0]] = y[1]; }); });
      d.appendChild(creer('h4', c.nom + (quand(c) ? ', ' + quand(c) : ''))); d.appendChild(creer('div', p.matiere + ', ' + p.classe + ' : ' + c.l.map(function (y) { return noms[y]; }).join(', ') + '.', 'note'));
      d.appendChild(creer('p', der ? 'Fait ' + t.length + ' fois. La dernière : ' + der.j + ' sur ' + der.n + '.' + (Array.isArray(der.r) && der.r.length ? ' À revoir : ' + der.r.map(function (y) { return noms[y]; }).filter(Boolean).join(', ') + '.' : '') : 'Pas encore fait.'));
      r.appendChild(bouton('Modifier', function () { formulaire(c); })); r.appendChild(bouton('Retirer', function () { garder(j.id, liste(j.id).filter(function (y) { return y.x !== c.x; })); window.Prepares.parent(j, z, dit); dit('« ' + c.nom + ' » est retiré. Ses notes restent.'); })); d.appendChild(r); z.appendChild(d);
    });
    var nouveau = bouton('Préparer un contrôle', function () { formulaire(null); }, 'fort'); nouveau.id = 'pNouveau'; z.appendChild(nouveau);
    function formulaire(c) {
      if (ouvert) ouvert.remove(); nouveau.hidden = true; var f = ouvert = creer('form', '', 'preparer'), p = c && P.filter(function (y) { return y.id === c.p; })[0] || page(j, P), nom = creer('input'), sel = creer('select'), date = creer('input'), nb = creer('select'), zone = creer('div', '', 'lignesPrepares'), note = creer('p', '', 'note'), ok = creer('button', c ? 'Enregistrer' : 'Donner à ' + j.nom, 'fort'), rang = creer('div', '', 'rang'), pris = {};
      if (c) c.l.forEach(function (y) { pris[y] = 1; }); nom.id = 'pNom'; nom.maxLength = 40; nom.placeholder = 'Par exemple : les multiplications'; nom.value = c ? c.nom : ''; sel.id = 'pPage'; P.forEach(function (y) { sel.appendChild(new Option(y.matiere + ', ' + y.classe, y.id)); }); sel.value = p.id; date.type = 'date'; date.id = 'pDate'; date.value = c ? c.d : ''; nb.id = 'pNb'; [5, 10, 15, 20].forEach(function (n) { nb.appendChild(new Option(n + ' questions', n)); }); nb.value = c ? c.n : 10; ok.type = 'submit'; ok.id = 'pDonner';
      function choisies() { var l = []; p.parties.forEach(function (pa) { pa.lignes.forEach(function (y) { if (pris[y[0]]) l.push(y[0]); }); }); return l; }
      function compter() { var n = choisies().length; note.textContent = !n ? 'Cochez au moins une ligne.' : s(n, 'ligne') + (n > 1 ? ' cochées' : ' cochée') + (n > nb.value ? ' pour ' + nb.value + ' questions : les moins sues passeront devant.' : '.'); ok.disabled = !n; }
      function peindre() {
        zone.textContent = ''; p.parties.forEach(function (pa) {
          var d = creer('details'), u = creer('summary'), b = creer('b'), w = creer('div', '', 'coches'), tout; function maj() { var k = pa.lignes.filter(function (y) { return pris[y[0]]; }).length; b.textContent = k ? ' ' + k : ''; tout.textContent = k === pa.lignes.length ? 'Tout décocher' : 'Tout cocher'; compter(); }
          u.appendChild(creer('span', pa.nom)); u.appendChild(b); d.appendChild(u); tout = bouton('', function () { var plein = pa.lignes.every(function (y) { return pris[y[0]]; }); pa.lignes.forEach(function (y) { if (plein) delete pris[y[0]]; else pris[y[0]] = 1; }); w.querySelectorAll('input').forEach(function (i) { i.checked = !plein; }); maj(); }); w.appendChild(tout);
          pa.lignes.forEach(function (y) { var l = creer('label'), i = creer('input'); i.type = 'checkbox'; i.value = y[0]; i.checked = !!pris[y[0]]; i.onchange = function () { if (i.checked) pris[y[0]] = 1; else delete pris[y[0]]; maj(); }; l.appendChild(i); l.appendChild(creer('span', y[1])); w.appendChild(l); });
          d.appendChild(w); maj(); d.open = pa.lignes.some(function (y) { return pris[y[0]]; }); zone.appendChild(d);
        }); compter();
      }
      sel.onchange = function () { p = P.filter(function (y) { return y.id === sel.value; })[0]; pris = {}; peindre(); }; nb.onchange = compter;
      f.appendChild(champ('La classe et la matière', sel)); f.appendChild(zone); f.appendChild(note); f.appendChild(champ('Son nom (facultatif)', nom)); f.appendChild(champ('Le jour du contrôle (facultatif)', date)); f.appendChild(champ('Sa longueur', nb)); rang.appendChild(ok); rang.appendChild(bouton('Annuler', function () { f.remove(); ouvert = null; nouveau.hidden = false; })); f.appendChild(rang);
      f.onsubmit = function (e) {
        e.preventDefault(); var l = choisies(), t = liste(j.id), v; if (!l.length) return; if (!nom.value.trim()) { v = p.parties.filter(function (pa) { return pa.lignes.some(function (y) { return pris[y[0]]; }); }); nom.value = v.length === 1 ? v[0].nom : p.matiere; }
        v = { x: c ? c.x : Date.now(), t: Date.now(), nom: nom.value.trim(), p: p.id, l: l, n: +nb.value, d: date.value }; if (c) t = t.map(function (y) { return y.x === c.x ? v : y; }); else t.push(v); garder(j.id, propre(t)); window.Prepares.parent(j, z, dit); dit('« ' + v.nom.slice(0, 40) + ' » attend ' + j.nom + ' dans son cahier.');
      };
      z.appendChild(f); peindre(); f.scrollIntoView({ block: 'nearest' });
    }
  };
})();
