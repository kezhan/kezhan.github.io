/* Les gestes du CE1 : des façons de répondre où l'on manipule. jeu.js les ajoute aux siennes (T) et leur passe la question q et ses outils g.
 *   fraction  bon [numérateur, dénominateur], coupe (l'enfant partage lui-même), forme bande ou disque : partager, puis colorier
 *   cases     lignes de cases { t texte, b chiffre attendu, r retenue facultative } : opération posée, tableau à remplir ; un : un seul chiffre par case */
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
    var C = [], ici = 0, H = '<table class="cases' + (q.un ? ' posee' : '') + '">' + q.lignes.map(function (l) {
      return '<tr' + (l.trait ? ' class="total"' : '') + '>' + l.map(function (c) { if (!c || typeof c !== 'object') return '<td>' + (c === undefined || c === null ? '' : c) + '</td>'; C.push({ b: c.b, r: c.r, v: '', nom: c.nom }); return '<td><button type="button" class="case' + (c.r ? ' retenue' : '') + '" data-k="' + (C.length - 1) + '"></button></td>'; }).join('') + '</tr>';
    }).join('') + '</table><div class="touches">' + [1, 2, 3, 4, 5, 6, 7, 8, 9, 'e', 0].map(function (t) { return '<button type="button" data-t="' + t + '"' + (t === 'e' ? ' aria-label="Effacer">⌫' : '>' + t) + '</button>'; }).join('') + '<button type="button" id="ok" class="valide" aria-label="Vérifier">✓</button></div>';
    z.innerHTML = H; var ordre = C.map(function (c, i) { return i; }).filter(function (i) { return !C[i].r; }); if (q.un) ordre.reverse(); ici = ordre[0];
    var ok = z.querySelector('#ok'), m = function () { [].forEach.call(z.querySelectorAll('.case'), function (b, i) { b.textContent = C[i].v; b.classList.toggle('ici', i === ici); b.setAttribute('aria-label', (C[i].nom || (C[i].r ? 'retenue' : 'case ' + (i + 1))) + (C[i].v ? ' : ' + C[i].v : ', vide')); }); ok.disabled = ordre.some(function (i) { return C[i].v === ''; }); };
    var suivante = function () { var j = ordre.indexOf(ici); for (var i = 1; i <= ordre.length; i++) { var c = ordre[(j + i) % ordre.length]; if (C[c].v === '') { ici = c; return; } } };
    g.toucher(z, function (k) { ici = +k; g.tic(); m(); });
    z.querySelector('.touches').addEventListener('click', function (ev) {
      var b = ev.target.closest('button'); if (!b || !g.actif()) return;
      if (b === ok) { var faux = ordre.filter(function (i) { return C[i].v !== String(C[i].b); }); g.juger(!faux.length, function () { C.forEach(function (c) { if (!c.r) c.v = String(c.b); }); ici = -1; m(); }, function () { faux.forEach(function (i) { C[i].v = ''; }); ici = faux[0]; m(); }); if (faux.length) g.conseil('Regarde encore : ' + (faux.length > 1 ? faux.length + ' cases sont à refaire.' : 'une case est à refaire.') + (q.piste ? ' ' + q.piste : '')); return; }
      var c = C[ici], t = b.dataset.t; if (!c) return; if (t === 'e') c.v = c.v.slice(0, -1); else if (q.un) { c.v = t; if (!c.r) suivante(); else ici = ordre.filter(function (i) { return C[i].v === ''; })[0]; if (ici === undefined) ici = ordre[ordre.length - 1]; } else if (c.v.length < 3) c.v = c.v === '0' ? t : c.v + t; g.tic(); m();
    }); m();
  };
})(typeof window === 'undefined' ? global : window);
