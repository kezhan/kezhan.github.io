/* Ce que le cahier couvre, et ce qu'il ne couvre pas encore : pour les grands, en bas du cahier et dans l'espace des parents.
 * Tout est calculé d'après liste.js : une classe ajoutée apparaît seule. Couverture.poser(zone, avecAges) ; l'âge n'est écrit que dans l'espace des parents, jamais sur la page de l'enfant. */
(function () {
  'use strict';
  var PAYS = window.PaysEcole || [], PROGS = (window.Programmes || []).slice(), MATIERES = ['Mathématiques', 'Français', 'Sciences', 'Histoire-géographie'];
  function esc(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
  function LG(p) { return p.id === 'fr' ? ' lang="fr"' : ''; }      // les classes de France gardent leur nom dans toutes les langues
  function de(p) { return PROGS.filter(function (x) { return x.id.split('-')[0] === p.id; }); }
  function compte(x) { var n = 0, e = 0; x.parties.forEach(function (pa) { n += pa.lignes.length; if (pa.extrait) e += pa.lignes.length; }); return { n: n, extraits: e }; }
  function colonnes(p) { var m = MATIERES.slice(); de(p).forEach(function (x) { if (m.indexOf(x.matiere) < 0) m.push(x.matiere); }); return m; }
  function cellule(p, c, m) {
    var x = de(p).filter(function (q) { return q.id.split('-')[1] === c[0] && q.matiere === m; })[0], k; if (!x) return '<td class="pasencore">pas encore</td>';
    k = compte(x); return '<td class="couvert"><b>✓ ' + k.n + ' lignes</b><small>' + (!k.extraits ? 'relues dans le texte officiel' : k.extraits === k.n ? 'lues par extraits, à relire' : k.extraits + ' lues par extraits, à relire') + '</small></td>';
  }
  function html(ages) {
    var faits = PAYS.filter(function (p) { return de(p).length; }), non = PAYS.filter(function (p) { return !de(p).length; }), rangs = [];
    PAYS.forEach(function (p) { p.classes.forEach(function (c) { if (rangs.indexOf(c[2]) < 0) rangs.push(c[2]); }); }); rangs.sort(function (a, b) { return a - b; });
    return faits.map(function (p) {
      var m = colonnes(p), cl = p.classes.filter(function (c) { return c[2] < 11 || de(p).some(function (x) { return x.id.split('-')[1] === c[0]; }); });
      return '<h4><i class="drapeau">' + p.drapeau + '</i>' + esc(p.nom) + '</h4><div class="defile"><table class="couverture"><thead><tr><th>Classe</th>' + m.map(function (x) { return '<th>' + esc(x) + '</th>'; }).join('') + '</tr></thead><tbody>' + cl.map(function (c) { return '<tr><th scope="row"' + LG(p) + '>' + esc(c[1]) + '</th>' + m.map(function (x) { return cellule(p, c, x); }).join('') + '</tr>'; }).join('') + '</tbody></table></div>';
    }).join('') + '<p>Les autres matières ne sont pas encore dans le cahier.' + (non.length ? ' Les programmes de ces pays non plus : ' + non.map(function (p) { return esc(p.nom); }).join(', ') + '.' : '') + '</p>'
      + '<details class="equivalences"><summary>Les classes d’un pays à l’autre</summary><p>Sur une même ligne, des enfants à peu près du même âge. Ce qu’on y apprend n’est pas toujours pareil.</p><div class="defile"><table class="couverture"><thead><tr>' + (ages ? '<th>Âge à la rentrée</th>' : '') + PAYS.map(function (p) { return '<th><i class="drapeau">' + p.drapeau + '</i>' + esc(p.nom) + '</th>'; }).join('') + '</tr></thead><tbody>'
      + rangs.map(function (a) { return '<tr>' + (ages ? '<th scope="row">' + a + ' ans</th>' : '') + PAYS.map(function (p) { var c = p.classes.filter(function (x) { return x[2] === a; })[0]; return '<td' + LG(p) + '>' + (c ? esc(c[1]) : '') + '</td>'; }).join('') + '</tr>'; }).join('') + '</tbody></table></div>'
      + (ages ? '<ul>' + PAYS.map(function (p) { return '<li><b>' + esc(p.nom) + '.</b> ' + esc(p.regle) + ' <a class="lien-officiel" href="' + esc(p.source.url) + '" target="_blank" rel="noopener">' + esc(p.source.titre) + '</a></li>'; }).join('') + '</ul>' : '<p>Les âges et les sources sont dans l’<a href="../joueurs/parents.html">espace des parents</a>.</p>') + '</details>';
  }
  window.Couverture = { html: html, compte: compte, poser: function (z, ages) { z.innerHTML = html(ages); } };
})();
