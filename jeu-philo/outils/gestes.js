// Ce qu'il faut faire à chaque étape d'action, avec les seuls gestes et boutons que la fiche donne. Sert au vérificateur (sans écran) et à la planche ; le robot (jouer.js) fait les mêmes avec de vrais touchers.
'use strict';
// une liste de gestes par question, dans l'ordre des étapes d'action : 't:x' touche x dans le dessin, 'b:nom' presse un bouton, 'r:k=v' règle un curseur
const P = i => 't:p' + i, Z = i => 't:z' + i, fois = (k, g) => Array(k).fill(g), GESTES = {
  bateau: [[P(0)], [1, 2, 3, 4, 5].map(P), ['b:Remonter']], reve: [[Z(0), Z(1), Z(2)], ['t:dormeur', 't:dormeur']], sable: [fois(3, 't:sable'), ['b:La marée'], ['b:Chanter']], caverne: [['r:a=90'], ['b:Lever']],
  elephant: [[0, 1, 2, 3].map(Z), ['b:Allumer']], soleil: [e => fois(e.der - 1, 'b:Tirer'), ['b:Tirer']], verifier: [['r:v=100'], ['b:Poser']],
  revient: [fois(4, 'b:Tourner'), [0, 1, 2].map(Z), ['b:Un peu', 'b:Carte', 'b:Tout pareil', 'b:Carte', 'b:Un peu']], crue: [['r:v=100'], [0, 1, 2, 3].map(Z), ['b:L’eau monte'], ['b:Monter', 'b:Creuser', 'b:L’eau revient']], histoire: [['b:Le cercle', 'b:La spirale', 'b:Autre', 'b:La flèche', 'b:Autre', 'b:Le cercle', 'b:Autre', 'b:La spirale']],
  mime: [[Z(0), Z(1), Z(3)], [Z(2), 'b:C’est mimé'], ['b:Un zouplou'], ['b:Mimer', 'b:Dire']], bleus: [e => [0, 1, 2, 3, 4, 5, 6].map(v => Z(e.ordre.indexOf(v))), ['r:k=42', 'b:Le trait'], ['r:k=36', 'b:Le trait']], decoupe: [[0, 1, 2].map(Z), e => e.cote.map(Z)],
  puits: [['t:petit'], fois(3, 'b:Arroser'), fois(3, 'b:Chauffer')], mentir: [fois(5, 'b:Un menteur'), ['b:Dire la vérité', 'b:Refuser']], eau: [['b:Remuer', ...fois(3, 'b:Attendre')], ['b:Dire bonjour', 'b:Servir', 'b:Dire merci']], nombre: [['b:Le jeu', 'b:Chacun', 'b:La fanfare']],
  gateau: [['r:c=30', 'b:Tirer'], ['r:c=50', 'b:Tirer']], flute: [[0, 1, 2].map(Z)], ecole: [fois(3, 'b:Arroser'), ['b:Changer', ...fois(3, 'b:Arroser')]],
  heureux: [[0, 1, 2].map(Z).concat('b:Partir', 'b:Je garde'), [0, 1, 2, 3].map(Z)], ubuntu: [[0, 1, 2, 3].map(Z), ['b:Bleu']], libre: [['b:Le bois', 'b:Le pont', 'b:La rivière'], [0, 1, 2].map(Z)]
};
function liste(x, e, i) { const rang = x.etapes.slice(0, i).filter(q => q.si).length, g = GESTES[x.id][rang]; return typeof g === 'function' ? g(e) : g; }
module.exports = function (x, e, i, Zed) {
  for (const g of liste(x, e, i)) { const [t, v] = [g[0], g.slice(2)]; if (t === 't') x.toucher[v](e, Zed); else if (t === 'b') { const o = x.outils(e).find(o => o.nom && o.nom.startsWith(v)); if (!o || !o.f) throw new Error(x.id + ' : pas de bouton « ' + v + ' »'); o.f(e, Zed); } else { const [k, n] = v.split('='), o = x.outils(e).find(o => o.k === k); if (!o || +n < o.min || +n > o.max) throw new Error(x.id + ' : pas de curseur ' + k); e[k] = +n; if (x.change) x.change(e); } }
};
module.exports.liste = liste; module.exports.GESTES = GESTES;
