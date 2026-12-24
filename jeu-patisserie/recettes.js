// La petite pâtisserie : les recettes et les règles, sans rien d'écran.
// Le jeu (jeu.js) et le vérificateur (node verifier.js) lisent ce même fichier : ce qui est jugé juste ici l'est dans le jeu.
(function (racine) {
  'use strict';

  /* ───────── les mots ───────── */
  var DE = { farine: 'de farine', sucre: 'de sucre', beurre: 'de beurre', chocolat: 'de chocolat', lait: 'de lait', huile: 'd’huile', creme: 'de crème', miel: 'de miel', eau: 'd’eau' };
  var LE = { oeuf: 'un œuf', farine: 'la farine', sucre: 'le sucre', lait: 'le lait', beurre: 'le beurre', yaourt: 'le yaourt', chocolat: 'le chocolat', fraise: 'les fraises',
    citron: 'le citron', myrtille: 'les myrtilles', pomme: 'la pomme', miel: 'le miel', huile: 'l’huile', creme: 'la crème' };
  var DES = { oeuf: 'œufs', pomme: 'pommes', biscuit: 'biscuits', fraise: 'fraises', muffin: 'muffins', madeleine: 'madeleines', cupcake: 'cupcakes', crepe: 'crêpes', macaron: 'macarons', bonbon: 'bonbons', myrtille: 'myrtilles' };
  var FRACTION = { '1/2': 'la moitié', '1/3': 'un tiers', '2/3': 'les deux tiers', '1/4': 'un quart', '3/4': 'les trois quarts',
    '1/6': 'un sixième', '3/6': 'trois sixièmes', '5/6': 'cinq sixièmes', '1/8': 'un huitième', '3/8': 'trois huitièmes', '5/8': 'cinq huitièmes', '7/8': 'sept huitièmes', '1/5': 'un cinquième', '1/10': 'un dixième' };
  var FORME = { rond: 'le gâteau', barre: 'le brownie', cake: 'le quatre-quarts', tarte: 'la tarte', crepe: 'la crêpe' };
  var AMIS = ['lapin', 'ours', 'chat', 'renard'];

  /* ───────── les recettes ─────────
     Une étape = un geste à faire. Types : suite, pile, bocal, partage, couper (4 ans) ; verser, peser, unites, couper, partage (7 ans).
     base + fois : la quantité de la fiche (base) est à doubler (fois 2) ou à réduire de moitié (fois 0.5).
     ou : d'autres nombres de même difficulté pour la même étape (voir variantes) : on ne refait pas deux fois la même partie. */
  var R4 = [
    { id: 'sables', nom: 'Les sablés', dessin: 'sables', etapes: [
      { type: 'suite', ordre: ['farine', 'beurre', 'sucre'], etal: ['farine', 'beurre', 'sucre'] },
      { type: 'pile', quoi: 'biscuit', modele: 2, rel: 'egal', max: 5 },
      { type: 'partage', quoi: 'biscuit', n: 4, amis: ['lapin', 'ours'] } ] },
    { id: 'crepes', nom: 'Les crêpes', dessin: 'crepes', etapes: [
      { type: 'suite', ordre: ['farine', 'oeuf', 'lait'], etal: ['lait', 'fraise', 'farine', 'oeuf'] },
      { type: 'pile', quoi: 'crepe', modele: 3, rel: 'egal', max: 6 },
      { type: 'bocal', quoi: 'fraise', a: 6, b: 2, veut: 'plus' } ] },
    { id: 'yaourt', nom: 'Le gâteau au yaourt', dessin: 'yaourt', etapes: [
      { type: 'suite', ordre: ['yaourt', 'sucre', 'oeuf', 'farine'], etal: ['farine', 'oeuf', 'citron', 'yaourt', 'sucre'] },
      { type: 'bocal', quoi: 'biscuit', a: 2, b: 5, veut: 'moins' },
      { type: 'couper', forme: 'rond', pourTous: true, amis: ['chat', 'lapin'], partsMax: 6 } ] },
    { id: 'muffins', nom: 'Les muffins aux myrtilles', dessin: 'muffins', etapes: [
      { type: 'suite', ordre: ['farine', 'sucre', 'oeuf', 'lait', 'myrtille'], etal: ['myrtille', 'lait', 'chocolat', 'oeuf', 'farine', 'sucre'] },
      { type: 'pile', quoi: 'biscuit', modele: 2, rel: 'plus', max: 6 },
      { type: 'partage', quoi: 'muffin', n: 6, amis: ['ours', 'renard'] } ] },
    { id: 'tartefraise', nom: 'La tarte aux fraises', dessin: 'tartefraise', etapes: [
      { type: 'suite', ordre: ['farine', 'beurre', 'oeuf', 'creme', 'fraise'], etal: ['creme', 'fraise', 'farine', 'pomme', 'beurre', 'oeuf'] },
      { type: 'bocal', quoi: 'fraise', a: 4, b: 6, veut: 'plus' },
      { type: 'partage', quoi: 'fraise', n: 6, amis: ['lapin', 'chat', 'ours'] } ] },
    { id: 'chocolat', nom: 'Le gâteau au chocolat', dessin: 'chocolat', etapes: [
      { type: 'suite', ordre: ['chocolat', 'beurre', 'sucre', 'oeuf', 'oeuf', 'farine'], etal: ['oeuf', 'sucre', 'citron', 'farine', 'chocolat', 'beurre'] },
      { type: 'pile', quoi: 'macaron', modele: 4, rel: 'moins', max: 6 },
      { type: 'couper', forme: 'rond', pourTous: true, amis: ['renard', 'ours', 'lapin'], partsMax: 6 } ] },
    { id: 'madeleines', nom: 'Les madeleines', dessin: 'madeleines', etapes: [
      { type: 'suite', ordre: ['oeuf', 'oeuf', 'sucre', 'farine', 'beurre', 'citron'], etal: ['beurre', 'citron', 'lait', 'oeuf', 'farine', 'sucre'] },
      { type: 'pile', quoi: 'crepe', modele: 5, rel: 'egal', max: 7 },
      { type: 'partage', quoi: 'madeleine', n: 8, amis: ['chat', 'lapin', 'renard', 'ours'] } ] },
    { id: 'tartecitron', nom: 'La tarte au citron', dessin: 'tartecitron', etapes: [
      { type: 'suite', ordre: ['farine', 'beurre', 'sucre', 'citron', 'oeuf', 'oeuf'], etal: ['citron', 'oeuf', 'yaourt', 'sucre', 'farine', 'fraise', 'beurre'] },
      { type: 'bocal', quoi: 'bonbon', a: 6, b: 5, veut: 'moins' },
      { type: 'couper', forme: 'tarte', pourTous: true, amis: ['lapin', 'ours', 'chat', 'renard'], partsMax: 6 } ] },
    { id: 'cupcakes', nom: 'Les cupcakes', dessin: 'cupcakes', etapes: [
      { type: 'suite', ordre: ['beurre', 'sucre', 'oeuf', 'farine', 'lait', 'fraise'], etal: ['lait', 'miel', 'fraise', 'oeuf', 'pomme', 'beurre', 'sucre', 'farine'] },
      { type: 'pile', quoi: 'macaron', modele: 4, rel: 'plus', max: 7 },
      { type: 'partage', quoi: 'cupcake', n: 9, amis: ['renard', 'chat', 'ours'] } ] },
    { id: 'anniversaire', nom: 'Le gâteau d’anniversaire', dessin: 'anniversaire', etapes: [
      { type: 'suite', ordre: ['oeuf', 'oeuf', 'sucre', 'farine', 'beurre', 'creme', 'fraise'], etal: ['fraise', 'creme', 'citron', 'oeuf', 'chocolat', 'sucre', 'beurre', 'farine'] },
      { type: 'bocal', quoi: 'bonbon', a: 7, b: 8, veut: 'plus' },
      { type: 'couper', forme: 'rond', pourTous: true, amis: ['lapin', 'ours', 'chat', 'renard'], partsMax: 6 },
      { type: 'partage', quoi: 'fraise', n: 8, amis: ['lapin', 'ours', 'chat', 'renard'] } ] }
  ];

  var R7 = [
    { id: 'cookies', nom: 'Les cookies', dessin: 'sables', etapes: [
      { type: 'verser', quoi: 'lait', cible: 100, pas: 50, max: 300, repere: 100, affiche: true },
      { type: 'peser', quoi: 'farine', cible: 300, ou: [400], cuilleres: [100], max: 500, affiche: true },
      { type: 'couper', forme: 'rond', num: 1, den: 2, partsMax: 8 } ] },
    { id: 'crepes7', nom: 'Les crêpes', dessin: 'crepes', etapes: [
      { type: 'verser', quoi: 'lait', cible: 350, ou: [400], pas: 50, max: 500, repere: 100, affiche: true },
      { type: 'peser', quoi: 'farine', cible: 150, ou: [200], cuilleres: [100, 50], max: 500, affiche: true },
      { type: 'couper', forme: 'crepe', num: 1, den: 4, partsMax: 8 } ] },
    { id: 'yaourt7', nom: 'Le gâteau au yaourt', dessin: 'yaourt', etapes: [
      { type: 'peser', quoi: 'sucre', cible: 250, ou: [150, 200], cuilleres: [100, 50], max: 500 },
      { type: 'verser', quoi: 'huile', cible: 150, ou: [100], pas: 50, max: 500, repere: 100 },
      { type: 'couper', forme: 'rond', num: 1, den: 3, partsMax: 8 } ] },
    { id: 'brownie', nom: 'Le brownie', dessin: 'brownie', etapes: [
      { type: 'peser', quoi: 'chocolat', cible: 200, ou: [150, 250], cuilleres: [100, 50], max: 500 },
      { type: 'unites', quoi: 'oeuf', cible: 3, ou: [2, 4], max: 6 },
      { type: 'verser', quoi: 'creme', cible: 100, ou: [150, 200], pas: 25, max: 250, repere: 50 },
      { type: 'couper', forme: 'barre', num: 3, den: 4, partsMax: 8 } ] },
    { id: 'tartepommes', nom: 'La tarte aux pommes', dessin: 'tartepommes', etapes: [
      { type: 'peser', quoi: 'farine', cible: 350, ou: [450], cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'eau', cible: 125, ou: [75], pas: 25, max: 250, repere: 50 },
      { type: 'unites', quoi: 'pomme', cible: 4, ou: [3, 5], max: 6 },
      { type: 'couper', forme: 'tarte', num: 2, den: 3, partsMax: 8 } ] },
    { id: 'madeleines7', nom: 'Les madeleines', dessin: 'madeleines', etapes: [
      { type: 'peser', quoi: 'beurre', cible: 120, ou: [130, 140], cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'miel', cible: 75, ou: [25, 50], pas: 25, max: 250, repere: 50 },
      { type: 'partage', quoi: 'madeleine', n: 12, amis: ['lapin', 'ours', 'chat', 'renard'] },
      { type: 'couper', forme: 'rond', fixe: 8, num: 1, den: 2 } ] },
    { id: 'pancakes', nom: 'Les pancakes, en double', dessin: 'pancakes', pour: 2, fois: 2, etapes: [
      { type: 'unites', quoi: 'oeuf', base: 1, ou: [2], fois: 2, max: 6 },
      { type: 'peser', quoi: 'farine', base: 100, ou: [150], fois: 2, cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'lait', base: 150, ou: [200], fois: 2, pas: 50, max: 500, repere: 100 } ] },
    { id: 'fondant', nom: 'Le fondant, en petit', dessin: 'fondant', pour: 8, fois: 0.5, etapes: [
      { type: 'unites', quoi: 'oeuf', base: 4, ou: [6], fois: 0.5, max: 6 },
      { type: 'peser', quoi: 'chocolat', base: 200, ou: [300], fois: 0.5, cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'creme', base: 100, ou: [200], fois: 0.5, pas: 25, max: 250, repere: 50 } ] },
    { id: 'quatrequarts', nom: 'Le quatre-quarts, en double', dessin: 'quatrequarts', pour: 4, fois: 2, etapes: [
      { type: 'unites', quoi: 'oeuf', base: 3, fois: 2, max: 8 },
      { type: 'peser', quoi: 'farine', base: 150, fois: 2, cuilleres: [100, 50, 10], max: 500 },      // quatre-quarts : le même poids de chaque
      { type: 'peser', quoi: 'beurre', base: 150, fois: 2, cuilleres: [100, 50, 10], max: 500 },
      { type: 'couper', forme: 'cake', fixe: 6, num: 1, den: 3 } ] },
    { id: 'anniversaire7', nom: 'Le gâteau d’anniversaire', dessin: 'anniversaire', pour: 12, fois: 0.5, etapes: [
      { type: 'unites', quoi: 'oeuf', base: 6, ou: [4, 8], fois: 0.5, max: 8 },
      { type: 'peser', quoi: 'farine', base: 500, ou: [300], fois: 0.5, cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'lait', base: 300, ou: [200, 400], fois: 0.5, pas: 25, max: 250, repere: 50 },
      { type: 'couper', forme: 'rond', fixe: 8, num: 3, den: 4 } ] }
  ];

  /* ───────── les grandes recettes, de 9 à 12 ans ─────────
     Mêmes gestes, mais la quantité se cherche. k dit comment on la trouve à partir de celle de la fiche (base) :
     pers : la fiche est pour « pour » personnes, on cuisine pour « nous » ; frac : num/den de la quantité ;
     unite : la fiche est en kg, L, dL ou cL (u) ; pct : p % de plus (p > 0) ou de moins (p < 0).
     Pour le gâteau à couper : somme, des fractions à ajouter ; reste, la fraction que l'on garde. num/den est alors le total. */
  function pers(type, quoi, pour, nous, bases, plus) { return copie({ type: type, quoi: quoi, k: 'pers', pour: pour, nous: nous, base: bases[0], ou: bases.slice(1) }, plus); }
  function frac(type, quoi, num, den, bases, plus) { return copie({ type: type, quoi: quoi, k: 'frac', num: num, den: den, base: bases[0], ou: bases.slice(1) }, plus); }
  function unit(type, quoi, u, bases, plus) { return copie({ type: type, quoi: quoi, k: 'unite', u: u, base: bases[0], ou: bases.slice(1) }, plus); }
  function pct(type, quoi, p, bases, plus) { return copie({ type: type, quoi: quoi, k: 'pct', p: p, base: bases[0], ou: bases.slice(1) }, plus); }
  var KG = { cuilleres: [100, 50, 10], max: 500 }, GRAND = { pas: 50, max: 500, repere: 100 }, PETIT = { pas: 25, max: 250, repere: 50 }, OEUF = { max: 8 };
  var GRANDES = [
    { id: 'gaufres', nom: 'Les gaufres de la fête', dessin: 'gaufres', etapes: [
      pers('unites', 'oeuf', 4, 12, [1, 2], OEUF), pers('peser', 'farine', 4, 12, [100, 150], KG), pers('verser', 'lait', 4, 12, [100, 150], GRAND) ] },
    { id: 'charlotte', nom: 'La charlotte aux fraises', dessin: 'charlotte', etapes: [
      frac('peser', 'sucre', 3, 4, [200, 120, 160], KG), frac('verser', 'creme', 2, 3, [300, 150], GRAND), { type: 'couper', forme: 'rond', num: 3, den: 8, partsMax: 8 } ] },
    { id: 'tartecitrongrande', nom: 'La grande tarte au citron', dessin: 'tartecitron', etapes: [
      unit('peser', 'farine', 'kg', [0.3, 0.25, 0.35], KG), unit('verser', 'creme', 'dL', [2, 3, 1.5], GRAND), unit('peser', 'sucre', 'kg', [0.12, 0.15, 0.2], KG), { type: 'couper', forme: 'tarte', num: 5, den: 6, partsMax: 8 } ] },
    { id: 'muffinsgrands', nom: 'Les muffins pour six', dessin: 'muffins', etapes: [
      pers('unites', 'oeuf', 4, 6, [2, 4], OEUF), pers('peser', 'farine', 4, 6, [200, 240, 300], KG), pers('verser', 'lait', 4, 6, [100, 200], GRAND) ] },
    { id: 'eclairs', nom: 'Deux éclairs seulement', dessin: 'eclairs', etapes: [
      pers('unites', 'oeuf', 8, 2, [8, 4], OEUF), pers('peser', 'farine', 8, 2, [400, 360], KG), pers('verser', 'eau', 8, 2, [600, 500], PETIT) ] },
    { id: 'chocolatgrand', nom: 'Le gâteau moins sucré', dessin: 'chocolat', etapes: [
      pct('peser', 'sucre', -25, [200, 120, 160], KG), pct('peser', 'chocolat', 10, [200, 300, 400], KG), pct('verser', 'lait', -20, [250, 125], PETIT) ] },
    { id: 'cupcakesgrands', nom: 'Les cupcakes pour quatre', dessin: 'cupcakes', etapes: [
      pers('unites', 'oeuf', 6, 4, [3, 6], OEUF), pers('peser', 'farine', 6, 4, [300, 240, 270], KG), pers('peser', 'beurre', 6, 4, [150, 180, 210], KG), pers('verser', 'lait', 6, 4, [150, 300], GRAND) ] },
    { id: 'tartefraisegrande', nom: 'La tarte à partager', dessin: 'tartefraise', etapes: [
      { type: 'couper', forme: 'tarte', somme: [[1, 2], [1, 4]], num: 3, den: 4, partsMax: 8 }, { type: 'couper', forme: 'rond', reste: [3, 8], num: 5, den: 8, partsMax: 8 }, { type: 'couper', forme: 'crepe', somme: [[1, 3], [1, 6]], num: 3, den: 6, partsMax: 8 } ] },
    { id: 'macarons', nom: 'Les macarons pour sept', dessin: 'macarons', etapes: [
      pers('unites', 'oeuf', 5, 7, [5], OEUF), pers('peser', 'sucre', 5, 7, [250, 200, 300], KG), pers('verser', 'creme', 5, 7, [125], PETIT), { type: 'couper', forme: 'rond', somme: [[1, 2], [3, 8]], num: 7, den: 8, partsMax: 8 } ] },
    { id: 'piecemontee', nom: 'La pièce montée', dessin: 'piecemontee', etapes: [
      pers('peser', 'farine', 10, 25, [200, 160, 180], KG), pct('peser', 'sucre', -15, [200, 400], KG), unit('verser', 'lait', 'cL', [35, 45, 25], GRAND), frac('verser', 'creme', 5, 8, [200, 400], PETIT), { type: 'couper', forme: 'barre', somme: [[1, 4], [3, 8]], num: 5, den: 8, partsMax: 8 } ] }
  ];
  var FACTEUR = { kg: 1000, L: 1000, dL: 100, cL: 10 };
  function calculee(e) {
    var c = e.k === 'pers' ? e.base * e.nous / e.pour : e.k === 'frac' ? e.base * e.num / e.den : e.k === 'unite' ? e.base * FACTEUR[e.u] : e.base * (100 + e.p) / 100;
    return Math.round(c * 1e6) / 1e6;
  }
  // l'âge habituel de chaque recette : choisit le départ d'un joueur dans la vitrine
  var AGES = { 4: [3, 3.4, 3.8, 4.2, 4.5, 4.8, 5.1, 5.4, 5.7, 6], 7: [6.2, 6.6, 6.9, 7.1, 7.3, 7.5, 7.7, 7.85, 8, 8.4, 9.2, 9.5, 9.8, 10, 10.2, 10.5, 10.8, 11.1, 11.4, 11.7] };
  // recette(r, cran) → la recette telle qu'on la joue ; à trois ans, trois étapes, trois ingrédients et de petits nombres
  function petite(e) {
    if (e.type === 'suite') { var o = e.ordre.filter(function (g, i, t) { return t.indexOf(g) === i; }).slice(0, 3); return copie(e, { ordre: o, etal: o.slice() }); }
    if (e.type === 'pile') return copie(e, { rel: 'egal', modele: Math.min(e.modele, 3), max: 5, ou: null, petite: true });
    if (e.type === 'bocal') return copie(e, { a: e.a > e.b ? 6 : 2, b: e.a > e.b ? 2 : 6, veut: 'plus' });
    if (e.type === 'partage') return copie(e, { n: 4, amis: e.amis.slice(0, 2) });
    return copie(e, { amis: e.amis.slice(0, 2), partsMax: 4 });
  }
  function recette(r, cran) { return cran && cran < 4 && R4.indexOf(r) >= 0 ? copie(r, { etapes: r.etapes.slice(0, 3).map(petite) }) : r; }

  /* ───────── les règles ───────── */
  function cible(e) { return e.k ? calculee(e) : e.base != null ? e.base * e.fois : e.cible; }
  function pasDe(e) { return e.type === 'verser' ? [e.pas] : e.type === 'peser' ? e.cuilleres : [1]; }
  function zeros(n) { var t = []; while (t.length < n) t.push(0); return t; }
  function tousPareils(t) { return t.every(function (x) { return x === t[0]; }); }
  function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }

  function depart(e) {
    switch (e.type) {
      case 'suite': return { fait: 0 };
      case 'bocal': return { choix: null };
      case 'partage': return { a: zeros(e.amis.length), reste: e.n };
      case 'couper': return { parts: e.fixe || 1, a: zeros(e.pourTous ? e.amis.length : 1) };
      default: return { v: 0 };            // pile, unites, verser, peser
    }
  }

  // juge(étape, état) → { ok, indice } ; l'indice dit ce qui cloche, pour l'aide visuelle.
  function juge(e, s) {
    var c, r;
    switch (e.type) {
      case 'suite': return { ok: s.fait === e.ordre.length, indice: 'suite' };
      case 'bocal':
        c = (e.a > e.b) === (e.veut === 'plus') ? 'a' : 'b';
        return { ok: s.choix === c, indice: 'compare' };
      case 'partage':
        if (s.reste > 0) return { ok: false, indice: 'reste' };
        return { ok: tousPareils(s.a), indice: 'inegal' };
      case 'couper':
        r = s.parts - somme(s.a);
        if (e.pourTous) {
          if (s.parts < s.a.length) return { ok: false, indice: 'peu-de-parts' };
          if (s.parts % s.a.length) return { ok: false, indice: 'parts' };
          if (r > 0) return { ok: false, indice: 'reste' };
          return { ok: tousPareils(s.a), indice: 'inegal' };
        }
        if ((s.parts * e.num) % e.den) return { ok: false, indice: 'parts' };
        c = s.parts * e.num / e.den;
        return { ok: s.a[0] === c, indice: s.a[0] > c ? 'trop' : 'pas-assez' };
      case 'pile':
        if (e.rel === 'egal') return { ok: s.v === e.modele, indice: s.v > e.modele ? 'trop' : 'pas-assez' };
        if (e.rel === 'plus') return { ok: s.v > e.modele, indice: 'pas-assez' };
        return { ok: s.v >= 1 && s.v < e.modele, indice: s.v < 1 ? 'pas-assez' : 'trop' };
      default:
        c = cible(e);
        return { ok: s.v === c, indice: s.v > c ? 'trop' : 'pas-assez' };
    }
  }

  // coups(étape, état) → les états voisins : tout ce qu'un geste de l'enfant peut produire. Sert au vérificateur.
  function coups(e, s) {
    var v = [], i, t;
    function avec(a, reste) { return { a: a, reste: reste }; }
    switch (e.type) {
      case 'suite':
        e.etal.forEach(function (g) { if (g === e.ordre[s.fait]) v.push({ fait: s.fait + 1 }); });
        break;
      case 'bocal': v.push({ choix: 'a' }, { choix: 'b' }); break;
      case 'partage':
        for (i = 0; i < s.a.length; i++) {
          if (s.reste > 0) { t = s.a.slice(); t[i]++; v.push(avec(t, s.reste - 1)); }
          if (s.a[i] > 0) { t = s.a.slice(); t[i]--; v.push(avec(t, s.reste + 1)); }
        }
        break;
      case 'couper':
        t = somme(s.a);
        if (!e.fixe && t === 0) {
          if (s.parts < e.partsMax) v.push({ parts: s.parts + 1, a: s.a.slice() });
          if (s.parts > 1) v.push({ parts: s.parts - 1, a: s.a.slice() });
        }
        for (i = 0; i < s.a.length; i++) {
          if (t < s.parts) { var p = s.a.slice(); p[i]++; v.push({ parts: s.parts, a: p }); }
          if (s.a[i] > 0) { var q = s.a.slice(); q[i]--; v.push({ parts: s.parts, a: q }); }
        }
        break;
      default:
        pasDe(e).forEach(function (p) {
          if (s.v + p <= e.max) v.push({ v: s.v + p });
          if (s.v - p >= 0) v.push({ v: s.v - p });
        });
    }
    return v;
  }

  /* ───────── varier ───────── */
  function copie(e, plus) { var c = {}, k; for (k in e) c[k] = e[k]; for (k in plus) c[k] = plus[k]; return c; }
  // variantes(étape) → la même étape avec d'autres nombres de même difficulté (elle-même en premier). Le vérificateur les essaie toutes.
  function variantes(e) {
    var v = [e], k;
    if (e.ou) e.ou.forEach(function (x) { v.push(copie(e, e.k || e.base != null ? { base: x } : { cible: x })); });
    if (e.type === 'pile') [e.modele - 1, e.modele + 1].forEach(function (m) { if (m >= (e.rel === 'moins' ? 3 : 2) && m < (e.petite ? 4 : e.max)) v.push(copie(e, { modele: m })); });
    if (e.type === 'bocal') {            // le même écart, un peu plus ou un peu moins dans les bocaux, à gauche ou à droite
      for (k = -1; k <= 1; k++) if (Math.min(e.a, e.b) + k >= 1 && Math.max(e.a, e.b) + k <= 9) { if (k) v.push(copie(e, { a: e.a + k, b: e.b + k })); v.push(copie(e, { a: e.b + k, b: e.a + k })); }
    }
    return v;
  }
  // varier(étape, hasard) → une variante tirée au sort ; l'étal et les amis sont mélangés (la recette, elle, ne change pas)
  function varier(e, hasard, sauf) {
    hasard = hasard || Math.random;
    function melange(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(hasard() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
    var v = variantes(e), c;
    if (sauf && v.length > 1) v = v.filter(function (x) { return !(x.a === sauf.a && x.b === sauf.b); });   // sauf : pas deux fois les mêmes bocaux
    c = copie(v[Math.floor(hasard() * v.length)]);
    if (c.etal) c.etal = melange(c.etal);
    if (c.amis) c.amis = melange(AMIS).slice(0, c.amis.length);
    return c;
  }

  /* ───────── ce que dit la souris ───────── */
  function nomFraction(e) { return FRACTION[e.num + '/' + e.den]; }
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function parts(n) { return n === 1 ? 'une part' : n + ' parts'; }
  function nb(n) { return String(n).replace('.', ',').replace(/(\d)(\d{3})$/, '$1\u202f$2'); }
  function unite(e) { if (e.u) return e.u; return e.type === 'verser' ? 'mL' : e.type === 'peser' ? 'g' : ''; }
  function quantite(e, n) { return e.type === 'unites' ? n + ' ' + (n > 1 ? DES[e.quoi] : DES[e.quoi].replace(/s$/, '')) : n + ' ' + unite(e) + ' ' + DE[e.quoi]; }
  // les mots des grandes recettes
  function liste(t) { return t.map(function (f) { return FRACTION[f[0] + '/' + f[1]]; }); }
  function deQuoi(e) { return e.type === 'unites' ? '' : ' ' + DE[e.quoi]; }
  function mesure(e, n) { return e.type === 'unites' ? quantite(e, n) : nb(n) + '\u00a0' + (e.type === 'verser' ? 'mL' : 'g'); }
  function fiche(e) { return e.type === 'unites' ? quantite(e, e.base) : nb(e.base) + '\u00a0' + unite(e) + deQuoi(e); }
  function pgcd(a, b) { return b ? pgcd(b, a % b) : a; }
  function gens(n) { return n + (n > 1 ? ' personnes' : ' personne'); }
  function consigneGrande(e) {
    if (e.somme) return 'Coupe ' + FORME[e.forme] + ' en parts égales, puis donne-m’en <b>' + liste(e.somme).join(', et encore ') + '</b>.';
    if (e.reste) return 'Coupe ' + FORME[e.forme] + ' en parts égales. Le lapin en garde <b>' + liste([e.reste])[0] + '</b>. Donne-moi <b>tout le reste</b>.';
    if (e.k === 'pers') return 'Pour ' + gens(e.pour) + ', il faut <b>' + fiche(e) + '</b>. ' + VERBE[e.type] + ' ce qu’il faut pour <b>' + gens(e.nous) + '</b>.';
    if (e.k === 'frac') return 'La recette dit <b>' + fiche(e) + '</b>. ' + VERBE[e.type] + '-en seulement <b>' + nomFraction(e) + '</b>.';
    if (e.k === 'unite') return 'La recette dit <b>' + fiche(e) + '</b>. ' + VERBE[e.type] + ' la même quantité.';
    return 'La recette dit <b>' + fiche(e) + '</b>. ' + VERBE[e.type] + '-en <b>' + Math.abs(e.p) + '\u00a0% de ' + (e.p < 0 ? 'moins' : 'plus') + '</b>.';
  }
  function aideGrande(e, indice, niveau, s) {
    var c = cible(e), g, un, q, geste = indice === 'trop' ? ' Enlèves-en.' : ' Ajoutes-en.';
    if (e.somme || e.reste) {
      if (indice === 'parts') return niveau > 1 ? 'Suis les pointillés\u00a0: il faut ' + e.den + ' parts égales.' : 'Avec ce nombre de parts, on ne peut pas tout compter. Pense à ' + e.den + ' parts égales.';
      q = s && s.parts && !(s.parts * e.num % e.den) ? s.parts : e.den; g = q * e.num / e.den;
      if (niveau > 1) return maj(FORME[e.forme]) + ' a ' + q + ' parts. ' + (e.reste ? 'Le lapin en garde ' + (q - g) + '\u00a0: ' : e.somme.map(function (f) { return q * f[0] % f[1] ? '' : q * f[0] / f[1]; }).filter(String).join(' et encore ') + '\u00a0: ') + 'il m’en faut ' + g + '.';
      return (indice === 'trop' ? 'C’est trop. ' : 'Ce n’est pas assez. ') + (e.reste ? 'Compte d’abord les parts du lapin\u00a0: le reste est pour moi.' : 'Compte les parts de chaque morceau, puis ajoute-les.');
    }
    if (niveau > 1) return 'Il faut ' + mesure(e, c) + '.' + geste;
    if (e.k === 'unite') return '1\u00a0' + e.u + ', c’est ' + nb(FACTEUR[e.u]) + '\u00a0' + (e.type === 'verser' ? 'mL' : 'g') + '.';
    if (e.k === 'pers') {
      if (e.nous % e.pour === 0) return gens(e.nous) + ', c’est ' + e.nous / e.pour + ' fois plus que ' + e.pour + '.';
      if (e.pour % e.nous === 0) return gens(e.nous) + ', c’est ' + e.pour / e.nous + ' fois moins que ' + e.pour + '.';
      g = pgcd(e.pour, e.nous);
      return 'Cherche d’abord pour ' + gens(g) + '\u00a0: ' + mesure(e, e.base * g / e.pour) + '. Puis compte ' + e.nous / g + ' fois cette quantité.';
    }
    if (e.k === 'frac') { un = e.base / e.den; return maj(FRACTION['1/' + e.den]) + ' de ' + e.base + ', c’est ' + nb(un) + '. Prends-le ' + e.num + ' fois.'; }
    q = Math.abs(e.p); un = e.p < 0 ? ' Enlève-les.' : ' Ajoute-les.';
    if (q === 15) return '10\u00a0% de ' + e.base + ', c’est ' + e.base / 10 + ', et 5\u00a0%, c’est la moitié de 10\u00a0%.' + un;
    return q + '\u00a0%, c’est ' + FRACTION[{ 25: '1/4', 20: '1/5', 10: '1/10' }[q]] + '. ' + maj(FRACTION[{ 25: '1/4', 20: '1/5', 10: '1/10' }[q]]) + ' de ' + e.base + ', c’est ' + e.base * q / 100 + '.' + un;
  }
  var VERBE = { verser: 'Verse', peser: 'Pèse', unites: 'Mets' };

  // consigne(étape) → texte court, avec <b> sur ce qui compte. Lu à voix haute ; affiché pour les 7 ans.
  // Devant « : », « ! » et « ? », une espace insécable (\u00a0) : la ponctuation ne part jamais seule à la ligne.
  function consigne(e) {
    if (e.k || e.somme || e.reste) return consigneGrande(e);
    switch (e.type) {
      case 'suite': return 'Suis la recette\u00a0: mets les ingrédients dans le saladier, dans l’ordre des images.';
      case 'pile':
        return e.rel === 'egal' ? 'Fais une pile <b>aussi haute</b> que la mienne.'
          : e.rel === 'plus' ? 'Fais une pile <b>plus haute</b> que la mienne.' : 'Fais une pile <b>plus petite</b> que la mienne.';
      case 'bocal': return 'Donne-moi le bocal où il y a <b>le ' + e.veut + '</b> de ' + DES[e.quoi] + '.';
      case 'partage':
        return e.n > 9 ? 'Partage les <b>' + e.n + ' ' + DES[e.quoi] + '</b> entre les ' + e.amis.length + ' amis\u00a0: chacun doit en avoir <b>autant</b>.'
          : 'Partage les ' + DES[e.quoi] + '\u00a0: chacun doit en avoir <b>autant</b>.';
      case 'couper':
        if (e.pourTous) return 'Coupe ' + FORME[e.forme] + ' et partage tout\u00a0: chacun doit en avoir <b>autant</b>.';
        if (e.fixe) return maj(FORME[e.forme]) + ' est coupé' + (/^la /.test(FORME[e.forme]) ? 'e' : '') + ' en ' + e.fixe + ' parts égales. Donne-m’en <b>' + nomFraction(e) + '</b>.';
        return 'Coupe ' + FORME[e.forme] + ' en parts égales, puis donne-m’en <b>' + nomFraction(e) + '</b>.';
      default:
        if (e.base != null) return 'La recette dit <b>' + quantite(e, e.base) + '</b>. ' + VERBE[e.type] + (e.fois === 2 ? ' <b>le double</b>.' : ' <b>la moitié</b>.');
        return VERBE[e.type] + ' <b>' + quantite(e, e.cible) + '</b>' + (e.type === 'unites' ? ' dans le saladier.' : '.');
    }
  }

  // aide(étape, indice, niveau, état) → la phrase d'aide. Niveau 1 : une piste. Niveau 2 : on montre.
  // L'état (facultatif) sert à parler du nombre de parts que l'enfant a vraiment coupées.
  function aide(e, indice, niveau, s) {
    if (e.k || e.somme || e.reste) return aideGrande(e, indice, niveau, s);
    var c = cible(e), n, il;
    switch (e.type) {
      case 'suite': return 'Regarde l’image qui brille sur la recette\u00a0: c’est celle-là qu’il faut.';
      case 'bocal': return 'Comparons\u00a0: on les met en rang, deux par deux. Où y en a-t-il le ' + e.veut + '\u00a0?';
      case 'pile':
        if (e.rel === 'egal') return indice === 'trop' ? 'Ta pile dépasse la mienne. Enlèves-en.' : 'Ta pile est plus petite que la mienne. Ajoutes-en.';
        if (e.rel === 'plus') return 'Ta pile doit dépasser la mienne. Ajoutes-en encore.';
        return indice === 'trop' ? 'Ta pile doit rester plus petite que la mienne. Enlèves-en.' : 'Ta pile est vide\u00a0: il en faut au moins un.';
      case 'partage':
        if (indice === 'reste') return 'Il en reste\u00a0: donne tout.';
        return niveau > 1 ? 'Comptons ensemble. Reprends à celui qui en a le plus.' : 'Regarde bien\u00a0: quelqu’un en a plus. Chacun doit en avoir autant.';
      case 'couper':
        if (e.pourTous) {
          if (indice === 'peu-de-parts') return 'Il n’y a pas assez de parts pour tout le monde. Coupe encore.';
          if (indice === 'parts') return niveau > 1 ? 'Suis les pointillés\u00a0: une part pour chacun, cela fait ' + e.amis.length + ' parts.'
            : 'Avec ce nombre de parts, on ne peut pas en donner autant à chacun. Change le nombre de parts.';
          if (indice === 'reste') return 'Il en reste\u00a0: partage tout.';
          return 'Regarde bien\u00a0: quelqu’un en a plus. Chacun doit en avoir autant.';
        }
        if (indice === 'parts') return niveau > 1 ? 'Suis les pointillés\u00a0: il faut ' + e.den + ' parts égales.'
          : maj(nomFraction(e)) + '\u00a0: pense à couper en ' + e.den + ' parts égales.';
        n = e.fixe || (s && s.parts) || e.den;                       // le nombre de parts sur la planche
        il = n * e.num / e.den;                                      // … et ce qu'il en faut
        if (niveau > 1) return (n === e.den ? maj(nomFraction(e)) : 'Regarde les couleurs\u00a0: ' + nomFraction(e)) + ' de ' + n + ' parts, cela fait ' + parts(il) + '.';
        return (indice === 'trop' ? 'C’est trop. ' : 'Ce n’est pas assez. ') + (n === e.den ? 'Il me faut ' + parts(e.num) + ' sur ' + e.den + '.'
          : 'Fais ' + e.den + ' paquets égaux avec les ' + n + ' parts\u00a0: il m’en faut ' + (e.num === 1 ? 'un paquet.' : e.num + ' paquets.'));
      default:
        if (e.base != null && niveau === 1) {
          return e.fois === 2 ? 'Le double, c’est deux fois la même chose\u00a0: ' + e.base + ' et encore ' + e.base + '.'
            : 'La moitié\u00a0: on partage ' + e.base + ' en deux parts égales.';
        }
        if (e.base != null) return (e.fois === 2 ? 'Le double de ' : 'La moitié de ') + e.base + ', c’est ' + c + '. ' + (indice === 'trop' ? 'Enlèves-en.' : 'Ajoutes-en.');
        if (niveau > 1) return e.type === 'unites' ? 'Comptons ensemble\u00a0: il en faut ' + c + '.' : 'Regarde le repère rose\u00a0: c’est là qu’il faut arriver.';
        return indice === 'trop' ? 'C’est un peu trop. Enlèves-en.' : 'Il en manque encore.';
    }
  }

  // la prudence, dite et écrite pendant la cuisson : une phrase par recette. {feu} change selon que l'on cuit au four ou à la poêle.
  var FEU = { four: 'Le four est très chaud\u00a0: c’est un adulte qui l’ouvre.', poele: 'La poêle est très chaude\u00a0: c’est un adulte qui la tient.' };
  var PRUDENCE = [
    'Avant de cuisiner, on se lave les mains avec du savon.',
    'Un vrai couteau, on s’en sert toujours avec un adulte.',
    'Quand on a touché un œuf cru, on se lave les mains.',
    'On ne goûte pas la pâte crue\u00a0: elle peut donner mal au ventre.',
    'Avant de partager un gâteau, on demande si quelqu’un a une allergie.'];
  function cuisson(r) { return r.dessin === 'crepes' || r.dessin === 'pancakes' ? 'poele' : 'four'; }
  // conseil(recette, rang) → une fois sur deux le four ou la poêle (toujours la première fois), sinon un autre geste prudent
  function conseil(r, i) { return cuisson(r) === 'poele' || i % 2 === 0 ? FEU[cuisson(r)] : PRUDENCE[(i - 1) / 2 % PRUDENCE.length]; }

  var P = { cuisson: cuisson, conseil: conseil, PRUDENCE: PRUDENCE, R4: R4, R7: R7, GRANDES: GRANDES, AGES: AGES, recette: recette, FRACTION: FRACTION, fiche: fiche, LE: LE, DE: DE, DES: DES, AMIS: AMIS, FORME: FORME, variantes: variantes, varier: varier, cible: cible, pasDe: pasDe, depart: depart, juge: juge, coups: coups, consigne: consigne, aide: aide, nomFraction: nomFraction, somme: somme };
  if (typeof module !== 'undefined' && module.exports) module.exports = P; else racine.Patisserie = P;
})(typeof window !== 'undefined' ? window : this);
