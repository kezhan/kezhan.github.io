// La petite pâtisserie : les recettes et les règles, sans rien d'écran.
// Le jeu (jeu.js) et le vérificateur (node verifier.js) lisent ce même fichier : ce qui est jugé juste ici l'est dans le jeu.
(function (racine) {
  'use strict';

  /* ───────── les mots ───────── */
  var DE = { farine: 'de farine', sucre: 'de sucre', beurre: 'de beurre', chocolat: 'de chocolat', lait: 'de lait', huile: 'd’huile', creme: 'de crème', miel: 'de miel', eau: 'd’eau' };
  var LE = { oeuf: 'un œuf', farine: 'la farine', sucre: 'le sucre', lait: 'le lait', beurre: 'le beurre', yaourt: 'le yaourt', chocolat: 'le chocolat', fraise: 'les fraises',
    citron: 'le citron', myrtille: 'les myrtilles', pomme: 'la pomme', miel: 'le miel', huile: 'l’huile', creme: 'la crème' };
  var DES = { oeuf: 'œufs', pomme: 'pommes', biscuit: 'biscuits', fraise: 'fraises', muffin: 'muffins', madeleine: 'madeleines', cupcake: 'cupcakes', crepe: 'crêpes', macaron: 'macarons', bonbon: 'bonbons', myrtille: 'myrtilles' };
  var FRACTION = { '1/2': 'la moitié', '1/3': 'un tiers', '2/3': 'deux tiers', '1/4': 'un quart', '3/4': 'trois quarts' };
  var FORME = { rond: 'le gâteau', barre: 'le brownie', tarte: 'la tarte', crepe: 'la crêpe' };

  /* ───────── les recettes ─────────
     Une étape = un geste à faire. Types : suite, pile, bocal, partage, couper (4 ans) ; verser, peser, unites, couper, partage (7 ans).
     base + fois : la quantité de la fiche (base) est à doubler (fois 2) ou à réduire de moitié (fois 0.5). */
  var R4 = [
    { id: 'sables', nom: 'Les sablés', dessin: 'sables', etapes: [
      { type: 'suite', ordre: ['farine', 'beurre', 'oeuf'], etal: ['farine', 'beurre', 'oeuf'] },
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
      { type: 'suite', ordre: ['farine', 'oeuf', 'oeuf', 'lait', 'myrtille'], etal: ['myrtille', 'lait', 'chocolat', 'oeuf', 'farine'] },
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
      { type: 'peser', quoi: 'farine', cible: 200, cuilleres: [100], max: 500, affiche: true },
      { type: 'couper', forme: 'rond', num: 1, den: 2, partsMax: 8 } ] },
    { id: 'crepes7', nom: 'Les crêpes', dessin: 'crepes', etapes: [
      { type: 'verser', quoi: 'lait', cible: 250, pas: 50, max: 500, repere: 100, affiche: true },
      { type: 'peser', quoi: 'farine', cible: 150, cuilleres: [100, 50], max: 500, affiche: true },
      { type: 'couper', forme: 'crepe', num: 1, den: 4, partsMax: 8 } ] },
    { id: 'yaourt7', nom: 'Le gâteau au yaourt', dessin: 'yaourt', etapes: [
      { type: 'peser', quoi: 'sucre', cible: 250, cuilleres: [100, 50], max: 500 },
      { type: 'verser', quoi: 'huile', cible: 150, pas: 50, max: 500, repere: 100 },
      { type: 'couper', forme: 'rond', num: 1, den: 3, partsMax: 8 } ] },
    { id: 'brownie', nom: 'Le brownie', dessin: 'brownie', etapes: [
      { type: 'peser', quoi: 'chocolat', cible: 200, cuilleres: [100, 50], max: 500 },
      { type: 'unites', quoi: 'oeuf', cible: 3, max: 6 },
      { type: 'verser', quoi: 'creme', cible: 100, pas: 25, max: 250, repere: 50 },
      { type: 'couper', forme: 'barre', num: 3, den: 4, partsMax: 8 } ] },
    { id: 'tartepommes', nom: 'La tarte aux pommes', dessin: 'tartepommes', etapes: [
      { type: 'peser', quoi: 'farine', cible: 350, cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'eau', cible: 125, pas: 25, max: 250, repere: 50 },
      { type: 'unites', quoi: 'pomme', cible: 4, max: 6 },
      { type: 'couper', forme: 'tarte', num: 2, den: 3, partsMax: 8 } ] },
    { id: 'madeleines7', nom: 'Les madeleines', dessin: 'madeleines', etapes: [
      { type: 'peser', quoi: 'beurre', cible: 120, cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'miel', cible: 75, pas: 25, max: 250, repere: 50 },
      { type: 'partage', quoi: 'madeleine', n: 12, amis: ['lapin', 'ours', 'chat', 'renard'] },
      { type: 'couper', forme: 'rond', fixe: 8, num: 1, den: 2 } ] },
    { id: 'pancakes', nom: 'Les pancakes, en double', dessin: 'pancakes', pour: 2, fois: 2, etapes: [
      { type: 'unites', quoi: 'oeuf', base: 1, fois: 2, max: 6 },
      { type: 'peser', quoi: 'farine', base: 100, fois: 2, cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'lait', base: 150, fois: 2, pas: 50, max: 500, repere: 100 } ] },
    { id: 'fondant', nom: 'Le fondant, en petit', dessin: 'fondant', pour: 8, fois: 0.5, etapes: [
      { type: 'unites', quoi: 'oeuf', base: 4, fois: 0.5, max: 6 },
      { type: 'peser', quoi: 'chocolat', base: 200, fois: 0.5, cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'creme', base: 100, fois: 0.5, pas: 25, max: 250, repere: 50 } ] },
    { id: 'quatrequarts', nom: 'Le quatre-quarts, en double', dessin: 'quatrequarts', pour: 4, fois: 2, etapes: [
      { type: 'unites', quoi: 'oeuf', base: 3, fois: 2, max: 8 },
      { type: 'peser', quoi: 'farine', base: 150, fois: 2, cuilleres: [100, 50, 10], max: 500 },
      { type: 'peser', quoi: 'beurre', base: 125, fois: 2, cuilleres: [100, 50, 10], max: 500 },
      { type: 'couper', forme: 'barre', fixe: 6, num: 1, den: 3 } ] },
    { id: 'anniversaire7', nom: 'Le gâteau d’anniversaire', dessin: 'anniversaire', pour: 12, fois: 0.5, etapes: [
      { type: 'unites', quoi: 'oeuf', base: 6, fois: 0.5, max: 8 },
      { type: 'peser', quoi: 'farine', base: 500, fois: 0.5, cuilleres: [100, 50, 10], max: 500 },
      { type: 'verser', quoi: 'lait', base: 300, fois: 0.5, pas: 25, max: 250, repere: 50 },
      { type: 'couper', forme: 'rond', fixe: 8, num: 3, den: 4 } ] }
  ];

  /* ───────── les règles ───────── */
  function cible(e) { return e.base != null ? e.base * e.fois : e.cible; }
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

  /* ───────── ce que dit la souris ───────── */
  function nomFraction(e) { return FRACTION[e.num + '/' + e.den]; }
  function unite(e) { return e.type === 'verser' ? 'mL' : e.type === 'peser' ? 'g' : ''; }
  function quantite(e, n) { return e.type === 'unites' ? n + ' ' + (n > 1 ? DES[e.quoi] : DES[e.quoi].replace(/s$/, '')) : n + ' ' + unite(e) + ' ' + DE[e.quoi]; }
  var VERBE = { verser: 'Verse', peser: 'Pèse', unites: 'Mets' };

  // consigne(étape) → texte court, avec <b> sur ce qui compte. Lu à voix haute ; affiché pour les 7 ans.
  function consigne(e) {
    var amis;
    switch (e.type) {
      case 'suite': return 'Suis la recette : mets les ingrédients dans le saladier, dans l’ordre des images.';
      case 'pile':
        return e.rel === 'egal' ? 'Fais une pile <b>pareille</b> que la mienne.'
          : e.rel === 'plus' ? 'Fais une pile <b>plus haute</b> que la mienne.' : 'Fais une pile <b>plus petite</b> que la mienne.';
      case 'bocal': return 'Donne-moi le bocal où il y a <b>le ' + e.veut + '</b> de ' + DES[e.quoi] + '.';
      case 'partage':
        amis = e.amis.length;
        return e.n > 9 ? 'Partage les <b>' + e.n + ' ' + DES[e.quoi] + '</b> entre les ' + amis + ' amis : chacun pareil.'
          : 'Partage les ' + DES[e.quoi] + ' : chacun doit en avoir <b>pareil</b>.';
      case 'couper':
        if (e.pourTous) return 'Coupe ' + FORME[e.forme] + ' et partage tout : chacun doit avoir <b>pareil</b>.';
        if (e.fixe) return FORME[e.forme].replace(/^l/, 'L') + ' est coupé en ' + e.fixe + ' parts égales. Donne-m’en <b>' + nomFraction(e) + '</b>.';
        return 'Coupe ' + FORME[e.forme] + ' en parts égales, puis donne-m’en <b>' + nomFraction(e) + '</b>.';
      default:
        if (e.base != null) return 'La recette dit <b>' + quantite(e, e.base) + '</b>. ' + VERBE[e.type] + (e.fois === 2 ? ' <b>le double</b>.' : ' <b>la moitié</b>.');
        return VERBE[e.type] + ' <b>' + quantite(e, e.cible) + '</b>' + (e.type === 'unites' ? ' dans le saladier.' : '.');
    }
  }

  // aide(étape, indice, niveau) → la phrase d'aide. Niveau 1 : une piste. Niveau 2 : on montre.
  function aide(e, indice, niveau) {
    var c = cible(e);
    switch (e.type) {
      case 'suite': return 'Regarde l’image qui brille sur la recette : c’est celle-là qu’il faut.';
      case 'bocal': return 'Comparons : on les met en rang, deux par deux. Où y en a-t-il le ' + e.veut + ' ?';
      case 'pile':
        if (e.rel === 'egal') return indice === 'trop' ? 'Ta pile dépasse la mienne. Enlèves-en.' : 'Ta pile est plus petite que la mienne. Ajoutes-en.';
        if (e.rel === 'plus') return 'Ta pile doit dépasser la mienne. Ajoutes-en encore.';
        return indice === 'trop' ? 'Ta pile doit rester sous la mienne. Enlèves-en.' : 'Il en faut au moins un.';
      case 'partage':
        if (indice === 'reste') return 'Il en reste : donne-les tous.';
        return niveau > 1 ? 'Comptons ensemble. Reprends à celui qui en a le plus.' : 'Regarde bien : quelqu’un en a plus. Chacun doit avoir pareil.';
      case 'couper':
        if (e.pourTous) {
          if (indice === 'peu-de-parts') return 'Il n’y a pas assez de parts pour tout le monde. Coupe encore.';
          if (indice === 'parts') return 'Avec ce nombre de parts, on ne peut pas donner pareil à chacun. Change le nombre de parts.';
          if (indice === 'reste') return 'Il reste du gâteau : partage tout.';
          return 'Regarde bien : quelqu’un a plus de gâteau. Chacun doit avoir pareil.';
        }
        if (indice === 'parts') return niveau > 1 ? 'Suis les pointillés : il faut ' + e.den + ' parts égales.'
          : nomFraction(e).replace(/^./, function (x) { return x.toUpperCase(); }) + ' : pense à couper en ' + e.den + ' parts égales.';
        if (e.fixe && niveau > 1) return 'Regarde les couleurs : ' + nomFraction(e) + ' de ' + e.fixe + ' parts, cela fait ' + (e.fixe * e.num / e.den) + ' parts.';
        return (indice === 'trop' ? 'C’est trop. ' : 'Ce n’est pas assez. ') + (e.fixe ? 'Imagine ' + e.den + ' paquets égaux de parts : il m’en faut ' + e.num + '.'
          : 'Il me faut ' + e.num + ' part' + (e.num > 1 ? 's' : '') + ' sur ' + e.den + '.');
      default:
        if (e.base != null && niveau === 1) {
          return e.fois === 2 ? 'Le double, c’est deux fois la même chose : ' + e.base + ' et encore ' + e.base + '.'
            : 'La moitié : on partage ' + e.base + ' en deux parts égales.';
        }
        if (e.base != null) return (e.fois === 2 ? 'Le double de ' : 'La moitié de ') + e.base + ', c’est ' + c + '. ' + (indice === 'trop' ? 'Enlèves-en.' : 'Ajoutes-en.');
        if (niveau > 1) return e.type === 'unites' ? 'Comptons ensemble : il en faut ' + c + '.' : 'Regarde le repère rose : c’est là qu’il faut arriver.';
        return indice === 'trop' ? 'C’est un peu trop. Enlèves-en.' : 'Il en manque encore.';
    }
  }

  var P = { R4: R4, R7: R7, LE: LE, DE: DE, DES: DES, cible: cible, pasDe: pasDe, depart: depart, juge: juge, coups: coups, consigne: consigne, aide: aide, nomFraction: nomFraction, somme: somme };
  if (typeof module !== 'undefined' && module.exports) module.exports = P; else racine.Patisserie = P;
})(typeof window !== 'undefined' ? window : this);
