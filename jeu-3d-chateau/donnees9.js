// Le château fort — la série difficile : plans à l'échelle, mesures, réserves, causes et conséquences.
// Mêmes étapes que donnees.js, plus deux :
//   regle  : régler une mesure au curseur, puis « Vérifier » (min, max, pas, val, bon ; dit(v), moins(v), plus(v), bouge(v, T))
//   chaine : remettre une suite de causes dans l'ordre (cartes affichées dans le désordre ; rang = place dans l'histoire)
// dessine(T) trace les mesures dans la scène, resout(T) complète le dessin après la bonne réponse. T : trait, boite, etq, vide (jeu.js).
// Le château du jeu est à l'échelle 1 : une unité = un mètre. Réponses recalculées par verifier.js ; sources : outils/LISEZMOI.md.

const fr = n => String(Math.round(n * 10) / 10).replace('.', ',').replace(/\B(?=(\d{3})+$)/g, '\u00a0');
const ROUGE = 0xe0402c, OR = 0xffc928, BLEU = 0x2f7fe0, VERT = 0x3f9a62;
const ciel = { az: 0, el: 1.5, dist: 152, cible: [0, 0, 4], debout: { dist: 110, cible: [0, 0, 2] } };
const cielPres = { az: 0, el: 1.5, dist: 104, cible: [0, 0, 3], debout: { dist: 72, cible: [0, 0, 2] } };
const muraille = { az: .72, el: .24, dist: 62, cible: [27, 3, 0], debout: { az: .6, el: .3, dist: 40, cible: [27, 2, 0] } };
const parterre = { az: 0, el: .95, dist: 52, cible: [0, 0, 0], debout: { dist: 40, cible: [0, 0, 0] } };
const murOuest = { az: -.95, el: .3, dist: 74, cible: [-21, 4, 0], debout: { az: -1.15, el: .34, dist: 46, cible: [-21, 3, 0] } };
const reserve = { az: .06, el: 1.12, dist: 44, cible: [0, 1, 6], debout: { dist: 30, cible: [0, 1, 5] } };
const tir = { az: -.62, el: .36, dist: 124, cible: [18, 9, 16], debout: { az: -.62, el: .5, dist: 124, cible: [17, 6, 16] } };

// le triangle de la corde : l'angle droit en bas à gauche, `u` mètres par part
function corde(T, a, b, c, u, noeuds = true) {
  const x0 = -a * u / 2, z0 = b * u / 2, A = [x0, .4, z0], B = [x0 + a * u, .4, z0], C = [x0, .4, z0 - b * u], L = Math.hypot(a, b);
  const bout = [B[0] + (C[0] - B[0]) * c / L, .4, B[2] + (C[2] - B[2]) * c / L];
  T.trait(A, B, BLEU); T.trait(A, C, BLEU); T.trait(B, bout, Math.abs(c - L) < .01 ? VERT : ROUGE);
  if (noeuds) { const pt = (p, q, n) => { for (let i = 0; i <= n; i++) { const k = n ? i / n : 0; T.point([p[0] + (q[0] - p[0]) * k, .4, p[2] + (q[2] - p[2]) * k]); } }; pt(A, B, a); pt(A, C, b); pt(B, bout, c); }
  T.etq(fr(a), [(A[0] + B[0]) / 2, .4, z0 + 1.4]); T.etq(fr(b), [x0 - 1.3, .4, z0 - b * u / 2]);
}
// l'échelle : posée sur la berge, à 12 m du mur, vers le haut du mur à 9 m
function echelle(T, L, bas = 9) {
  const p = [33.2, 0, 0], k = L / 15;
  T.trait(p, [21.2, 0, 0], BLEU); T.trait([21.2, 0, 0], [21.2, bas, 0], BLEU);
  T.etq('12 m', [27.2, -1.4, 0]); T.etq(bas + ' m', [21.2, 5, -3]);
  if (L) T.trait(p, [33.2 - 12 * k, 9 * k, 0], L === 15 ? VERT : OR, .3);
}

export const M9 = [
  {
    titre: 'Le plan vu du ciel', retiens: 'Sur un plan à l’échelle 1 cm pour 10 m, on multiplie par 10 pour passer du plan au terrain, et on divise par 10 pour passer du terrain au plan.', image: ['cour', 'donjon', 'logis'], decor: { vue: ciel },
    etapes: [
      { t: 'choix', dis: 'Vu du ciel, le château ressemble à un plan. Échelle : 1 cm pour 10 m. Entre les centres de deux tours, je mesure 4 cm. Quelle est la vraie distance ?',
        dessine(T) { T.trait([-20, 20, 20], [20, 20, 20], ROUGE, .45); T.etq('4 cm sur le plan', [0, 20, 20]); }, resout(T) { T.trait([-20, 20, 20], [20, 20, 20], VERT, .45); T.etq('40 m', [0, 20, 20]); },
        options: [{ txt: '4 m', aide: 'Non : 1 cm représente déjà 10 m.' }, { txt: '14 m', aide: 'On ne fait pas 10 + 4. Chaque centimètre compte pour 10 m : 10, 20…' }, { txt: '40 m', ok: 1 }, { txt: '400 m', aide: 'C’est dix fois trop. 1 cm vaut 10 m ; compte pour 4 cm.' }], fait: '4 × 10 = 40 : il y a 40 m d’une tour à l’autre.' },
      { t: 'regle', dis: 'D’un bord des douves à l’autre, il y a 68 m. Quelle longueur faut-il tracer sur le plan ?', nom: 'Sur le plan', min: 0, max: 10, pas: .1, val: 2, bon: 6.8, dit: v => fr(v) + ' cm',
        bouge(v, T) { T.trait([-34, 12, 0], [-34 + 10 * v, 12, 0], Math.abs(v - 6.8) < .01 ? VERT : ROUGE, .55); T.trait([-34, 12, -4], [-34, 12, 4], BLEU, .45); T.trait([34, 12, -4], [34, 12, 4], BLEU, .45); },
        moins: v => `Avec ${fr(v)} cm, on ne va qu’à ${fr(v * 10)} m. Il faut 68 m.`, plus: v => `Avec ${fr(v)} cm, on irait jusqu’à ${fr(v * 10)} m. Il faut 68 m.`, fait: '68 ÷ 10 = 6,8 : on trace un trait de 6,8 cm.' },
      { t: 'touche', zone: 'donjon', dis: 'Sur le plan, je vois un bâtiment carré de 1 cm de côté. Touche-le.', aide: '1 cm sur le plan, c’est 10 m en vrai. Cherche un carré quatre fois plus petit que l’écart entre deux tours.', fait: 'Le donjon : un carré de 10 m de côté.' },
      { t: 'choix', dis: 'Un autre maçon dessine le même château à l’échelle 1 cm pour 5 m. Sur son plan, combien mesurent les 40 m entre deux tours ?',
        options: [{ txt: '2 cm', aide: 'Attention, 1 cm ne vaut plus que 5 m : son dessin est plus grand que le premier.' }, { txt: '8 cm', ok: 1 }, { txt: '20 cm', aide: 'Combien de fois 5 m dans 40 m ?' }, { txt: '200 cm', aide: 'Tu as multiplié. Pour passer du terrain au plan, il faut diviser.' }], fait: '40 ÷ 5 = 8 cm : deux fois plus que sur le premier plan. Un plan à 1 cm pour 5 m montre donc plus de détails.' },
      { t: 'choix', dis: 'Les architectes écrivent souvent l’échelle « 1/1 000 » : 1 cm sur le plan vaut 1 000 cm en vrai. Combien de mètres est-ce ?',
        options: [{ txt: '1 m', aide: 'Dans 1 m, il y a seulement 100 cm.' }, { txt: '10 m', ok: 1 }, { txt: '100 m', aide: '100 m font 10 000 cm : c’est trop.' }, { txt: '1 000 m', aide: 'Il s’agit de 1 000 centimètres, pas de 1 000 mètres.' }], fait: '1 000 cm = 10 m. L’échelle 1/1 000, c’est exactement notre plan à 1 cm pour 10 m !' }
    ]
  },
  {
    titre: 'Le tour et la surface', retiens: 'Quand on double le côté d’un carré, son tour est multiplié par 2, mais sa surface est multipliée par 4.', image: ['rempart', 'tour_so', 'toit_so'], decor: { vue: cielPres },
    etapes: [
      { t: 'choix', dis: 'Le guetteur fait le tour complet par le chemin de ronde : un carré de 40 m de côté. Quelle distance parcourt-il ?',
        dessine(T) { const q = [[-20, 15, 20], [20, 15, 20], [20, 15, -20], [-20, 15, -20]]; q.forEach((p, i) => T.trait(p, q[(i + 1) % 4], ROUGE)); T.etq('40 m', [0, 15, 20]); },
        options: [{ txt: '80 m', aide: 'Cela ne fait que deux côtés. Un carré en a quatre.' }, { txt: '160 m', ok: 1 }, { txt: '400 m', aide: 'Additionne les quatre côtés : 40 + 40 + 40 + 40.' }, { txt: '1 600 m', aide: '40 × 40 donne la surface, pas le tour.' }], fait: '4 × 40 = 160 m : c’est le périmètre.' },
      { t: 'choix', dis: 'Il marche à 1 m par seconde. Combien de temps dure son tour de 160 m ?',
        options: [{ txt: '1 min 60 s', aide: '60 secondes font déjà une minute de plus.' }, { txt: '2 min 40 s', ok: 1 }, { txt: '16 min', aide: '160 secondes, c’est moins de 3 minutes.' }, { txt: '1 min 40 s', aide: '1 min 40 s font 100 secondes. Il en faut 160.' }], fait: '160 s = 120 s + 40 s = 2 min 40 s.' },
      { t: 'regle', dis: 'Le donjon occupe un carré de 10 m de côté. Combien de carrés comme lui faut-il pour couvrir tout le grand carré de 40 m ?', nom: 'Carrés', min: 1, max: 20, pas: 1, val: 1, bon: 16, dit: v => String(v),
        bouge(v, T) { const q = [[-20, 15, 20], [20, 15, 20], [20, 15, -20], [-20, 15, -20]]; q.forEach((p, i) => T.trait(p, q[(i + 1) % 4], ROUGE)); T.etq('40 m', [0, 15, 20]); for (let i = 0; i < Math.min(4, v); i++) T.boite([-19.7 + 10 * i, 14, 10.3], [-10.3 + 10 * i, 14.4, 19.7], OR, .6); },
        moins: v => v === 4 ? '4 carrés remplissent seulement une rangée. Combien faut-il de rangées ?' : `${v}, ce n’est pas assez. Une rangée contient 4 carrés : combien faut-il de rangées ?`, plus: v => `${v}, c’est trop. 4 carrés par rangée, et 4 rangées.`,
        resout(T) { for (let i = 0; i < 16; i++) { const x = -20 + 10 * (i % 4), z = 10 - 10 * Math.floor(i / 4); T.boite([x + .3, 14, z + .3], [x + 9.7, 14.4, z + 9.7], i % 2 ^ Math.floor(i / 4) % 2 ? OR : VERT, .6); } }, fait: '4 rangées de 4 : 16 carrés.' },
      { t: 'choix', dis: 'Le donjon couvre 10 × 10 = 100 m². Quelle surface couvre le grand carré de 40 m de côté ?',
        options: [{ txt: '160 m²', aide: '160, c’est la longueur du tour, en mètres.' }, { txt: '400 m²', aide: 'Il y a 16 carrés de 100 m², pas 4.' }, { txt: '1 600 m²', ok: 1 }, { txt: '16 000 m²', aide: '16 × 100 : compte bien les zéros.' }], fait: '16 × 100 = 1 600 m². On retrouve 40 × 40.' },
      { t: 'choix', dis: 'Le seigneur rêve d’un carré deux fois plus long : 80 m de côté. Par combien la surface est-elle multipliée ?',
        options: [{ txt: 'Par 2', aide: 'C’est le tour qui est multiplié par 2. Dessine le grand carré : combien de petits carrés y entrent ?' }, { txt: 'Par 4', ok: 1 }, { txt: 'Par 8', aide: 'Deux fois plus long et deux fois plus large : 2 × 2.' }, { txt: 'Elle ne change pas', aide: 'Un carré plus grand couvre plus de terrain.' }], fait: '80 × 80 = 6 400 m², soit 4 × 1 600. Le mur, lui, est seulement deux fois plus long : une grande enceinte protège beaucoup plus de place pour chaque mètre de mur.' }
    ]
  },
  {
    titre: 'La corde à treize nœuds', retiens: 'Un triangle dont les côtés mesurent 3, 4 et 5 a toujours un angle droit : 3 × 3 + 4 × 4 = 5 × 5.', image: ['fondations'], decor: { vue: parterre, chantier: true },
    etapes: [
      { t: 'choix', dis: 'Pour tracer les coins du château, le maître d’œuvre a une corde à 13 nœuds, tous à la même distance. Combien de parts égales y a-t-il entre le premier et le dernier nœud ?',
        dessine(T) { T.trait([-12, .4, 0], [12, .4, 0], OR); for (let i = 0; i < 13; i++) T.point([-12 + 2 * i, .4, 0]); },
        options: [{ txt: '11', aide: 'Touche du doigt et compte les espaces entre les nœuds.' }, { txt: '12', ok: 1 }, { txt: '13', aide: 'Ce sont les nœuds. Entre 2 nœuds, il n’y a qu’une part.' }, { txt: '14', aide: 'Il y a toujours une part de moins que de nœuds.' }], fait: '13 nœuds, donc 12 parts.' },
      { t: 'regle', dis: 'On tend 3 parts d’un côté et 4 parts de l’autre. Combien de parts pour refermer le triangle ?', nom: 'Troisième côté', min: 1, max: 8, pas: 1, val: 2, bon: 5, dit: v => v + (v > 1 ? ' parts' : ' part'),
        bouge(v, T) { corde(T, 4, 3, v, 3.6); }, moins: v => `Avec ${v} part${v > 1 ? 's' : ''}, la corde n’arrive pas jusqu’au bout.`, plus: () => 'La corde dépasse. Rappelle-toi : elle a 12 parts en tout.', fait: '3 + 4 + 5 = 12 : toute la corde est utilisée, et le triangle est fermé.' },
      { t: 'choix', dis: 'Regarde l’angle entre le côté de 3 parts et le côté de 4 parts. Comment est-il ?',
        dessine(T) { corde(T, 4, 3, 5, 3.6); T.trait([-7.2 + 1.2, .4, 5.4], [-7.2 + 1.2, .4, 4.2], OR); T.trait([-7.2, .4, 4.2], [-7.2 + 1.2, .4, 4.2], OR); },
        options: [{ txt: 'Droit', ok: 1 }, { txt: 'Aigu : plus fermé qu’un coin de feuille', aide: 'Imagine un coin de feuille posé dessus : il s’y place exactement.' }, { txt: 'Obtus : plus ouvert qu’un coin de feuille', aide: 'Imagine un coin de feuille posé dessus : il s’y place exactement.' }], fait: 'C’est un angle droit. Sur le chantier de Guédelon, où l’on bâtit un château comme au XIIIe siècle, on trace les angles droits avec une corde à nœuds.' },
      { t: 'regle', dis: 'Pour un grand mur, on double tout : 6 parts d’un côté, 8 de l’autre. Combien faut-il pour le troisième côté ?', nom: 'Troisième côté', min: 1, max: 16, pas: 1, val: 5, bon: 10, dit: v => v + (v > 1 ? ' parts' : ' part'),
        bouge(v, T) { corde(T, 8, 6, v, 1.8); }, moins: v => `${v}, c’est trop court. Tout a doublé : le côté de 5 aussi.`, plus: v => `${v}, c’est trop long. Tout a doublé : le côté de 5 aussi.`, fait: '6, 8 et 10 : le même triangle, deux fois plus grand. Et 6 × 6 + 8 × 8 = 100 = 10 × 10.' },
      { t: 'choix', dis: 'Le secret : on multiplie chaque petit côté par lui-même, on additionne, et on doit trouver le grand côté multiplié par lui-même. Quel triangle a un angle droit ?',
        options: [{ txt: '4, 5 et 6', aide: '4 × 4 + 5 × 5 = 41, mais 6 × 6 = 36.' }, { txt: '5, 12 et 13', ok: 1 }, { txt: '5, 5 et 5', aide: 'Ses trois angles sont égaux, et plus petits qu’un angle droit.' }, { txt: '6, 7 et 8', aide: '6 × 6 + 7 × 7 = 85, mais 8 × 8 = 64.' }], fait: '5 × 5 + 12 × 12 = 25 + 144 = 169, et 13 × 13 = 169. Cette règle s’appelle le théorème de Pythagore.' }
    ]
  },
  {
    titre: 'L’échelle d’assaut', retiens: 'Le fossé éloigne le pied de l’échelle : elle doit être plus longue, donc plus lourde et plus facile à renverser.', image: ['tour_ne', 'toit_ne', 'rempart'], decor: { vue: muraille },
    etapes: [
      { t: 'regle', dis: 'Le chemin de ronde est à 9 m de haut. À cause des douves, l’échelle est posée à 12 m du mur. Quelle longueur lui faut-il ?', nom: 'Échelle', min: 5, max: 21, pas: 1, val: 9, bon: 15, dit: v => v + ' m',
        bouge(v, T) { echelle(T, v); }, moins: v => v <= 12 ? `${v} m, c’est trop court : l’échelle penchée est plus longue que 12 m.` : `${v} m, c’est trop court. Calcule 9 × 9 + 12 × 12, puis cherche le nombre qui, multiplié par lui-même, donne ce total.`, plus: v => `${v} m, c’est trop long. Calcule 9 × 9 + 12 × 12, puis cherche le nombre qui, multiplié par lui-même, donne ce total.`,
        fait: '9 × 9 + 12 × 12 = 81 + 144 = 225 = 15 × 15 : il faut 15 m. C’est le triangle 3, 4, 5, trois fois plus grand !' },
      { t: 'choix', dis: 'Sur cette échelle de 15 m, les barreaux sont espacés de 30 cm. Combien d’espaces entre les barreaux ?', dessine(T) { echelle(T, 15); T.etq('15 m', [29, 5.5, 0]); },
        options: [{ txt: '5', aide: '5 barreaux pour 15 m ? Il faudrait faire des pas de 3 m !' }, { txt: '45', aide: 'Mets tout en centimètres : 15 m = 1 500 cm, puis divise par 30.' }, { txt: '50', ok: 1 }, { txt: '450', aide: 'Mets tout en centimètres, puis divise : combien de fois 30 dans 1 500 ?' }], fait: '1 500 ÷ 30 = 50. Cinquante pas à grimper, sous les flèches des défenseurs !' },
      { t: 'choix', dis: 'Pour gêner encore plus l’ennemi, on rehausse le mur jusqu’à 16 m. Le pied reste à 12 m. Quelle longueur d’échelle faut-il maintenant ?', dessine(T) { echelle(T, 0, 16); T.trait([33.2, 0, 0], [21.2, 16, 0], ROUGE, .3); },
        options: [{ txt: '16 m', aide: 'Penchée, l’échelle est plus longue que le mur n’est haut.' }, { txt: '20 m', ok: 1 }, { txt: '22 m', aide: 'Sept mètres de mur en plus ne font pas sept mètres d’échelle en plus. 16 × 16 = 256 et 12 × 12 = 144.' }, { txt: '28 m', aide: 'On n’additionne pas 16 et 12 : l’échelle coupe au plus court.' }], fait: '256 + 144 = 400 = 20 × 20 : 20 m.' },
      { t: 'touche', zone: 'douves', vue: 'douves', dis: 'Qu’est-ce qui oblige l’ennemi à poser son échelle si loin du mur ? Touche-le.', aide: 'C’est tout autour du château, au pied des murs.', fait: 'Les douves, ou un fossé sec : beaucoup de châteaux n’avaient pas d’eau dans leur fossé.' },
      { t: 'chaine', dis: 'Remets dans l’ordre ce qui arrive : chaque fait est la cause du suivant.',
        cartes: [{ rang: 2, txt: 'L’échelle doit être plus longue' }, { rang: 0, txt: 'On creuse un large fossé' }, { rang: 3, txt: 'Elle devient lourde et facile à repousser' }, { rang: 1, txt: 'Le pied de l’échelle s’éloigne du mur' }],
        aides: ['Commence par ce que font les bâtisseurs, avant la bataille.', 'Le fossé est creusé. Où l’ennemi peut-il poser son échelle ?', 'Le pied est plus loin : qu’est-ce que cela change pour l’échelle ?', 'Il reste la conséquence d’une très longue échelle.'], fait: 'Un simple fossé change toute l’attaque. Voilà pourquoi on creusait d’abord !' }
    ]
  },
  {
    titre: 'Le chantier en chiffres', retiens: 'Volume = longueur × largeur × hauteur. Un seul mur de château, ce sont plus de mille tonnes de pierre.', image: ['donjon'], decor: { vue: murOuest },
    etapes: [
      { t: 'choix', dis: 'On bâtit un mur de 30 m de long et 2 m d’épaisseur. Quel volume de pierre faut-il pour chaque mètre de hauteur ?',
        dessine(T) { T.boite([-22, 0, -15], [-20, 1, 15], OR, .75); T.etq('30 m', [-22, 1, 0]); T.etq('2 m', [-21, 1, 12.5]); },
        options: [{ txt: '32 m³', aide: 'On n’additionne pas : on range 30 cubes en long, sur 2 rangs.' }, { txt: '60 m³', ok: 1 }, { txt: '90 m³', aide: 'La hauteur, ici, est de 1 m : 30 × 2 × 1.' }, { txt: '15 m³', aide: 'Deux rangs, c’est plus qu’un seul : multiplie.' }], fait: '30 × 2 × 1 = 60 m³ : soixante cubes de 1 m de côté.' },
      { t: 'regle', dis: 'Le mur doit monter à 9 m de haut. Quel volume de pierre faut-il en tout ?', nom: 'Volume', min: 60, max: 720, pas: 60, val: 60, bon: 540, dit: v => fr(v) + ' m³',
        bouge(v, T) { T.boite([-22, 0, -15], [-20, v / 60, 15], v === 540 ? VERT : OR, .75); T.trait([-22, 9, -15], [-22, 9, 15], ROUGE); T.etq('9 m', [-22, 9, 0]); }, moins: v => `Avec ${fr(v)} m³, le mur ne monte qu’à ${v / 60} m.`, plus: v => `Avec ${fr(v)} m³, le mur monterait à ${v / 60} m : c’est trop.`, fait: '30 × 2 × 9 = 540 m³.' },
      { t: 'choix', dis: 'Un mètre cube de cette pierre pèse environ 2,5 tonnes. Combien pèse tout le mur, avec ses 540 m³ ?',
        options: [{ txt: '216 t', aide: 'Tu as divisé. Chaque mètre cube pèse 2,5 t : le total est plus grand que 540.' }, { txt: '1 080 t', aide: 'Cela fait 2 t par mètre cube. Il manque encore la moitié d’une tonne à chaque fois.' }, { txt: '1 350 t', ok: 1 }, { txt: '13 500 t', aide: 'C’est dix fois trop : 540 × 2 = 1 080, puis ajoute la moitié de 540.' }], fait: '540 × 2 = 1 080, plus 270 : 1 350 tonnes, le poids d’environ mille voitures. Et ce n’est qu’un seul mur !' },
      { t: 'choix', dis: '6 maçons bâtissent ce mur en 90 jours. En combien de jours 18 maçons, aussi rapides, y arriveraient-ils ?',
        options: [{ txt: '270 jours', aide: 'Avec plus de maçons, le chantier va plus vite !' }, { txt: '78 jours', aide: '12 maçons de plus ne font pas 12 jours de moins. Ils sont combien de fois plus nombreux ?' }, { txt: '45 jours', aide: 'Ce serait vrai pour 12 maçons : deux fois plus.' }, { txt: '30 jours', ok: 1 }], fait: 'Trois fois plus de maçons, trois fois moins de temps : 90 ÷ 3 = 30 jours. En vrai, il faut aussi laisser sécher le mortier, et s’arrêter quand il gèle.' }
    ]
  },
  {
    titre: 'Tenir un siège', retiens: 'Trois fois plus de bouches à nourrir, et les réserves durent trois fois moins longtemps.', image: ['puits'], decor: { vue: 'alerte', siege: true },
    etapes: [
      { t: 'choix', dis: 'Du donjon, à 25 m de haut, un guetteur voit loin. Pour trouver à combien de kilomètres : cherche le nombre qui, multiplié par lui-même, donne 25, puis multiplie-le par 3,6.', vue: 'donjon',
        options: [{ txt: '9 km', aide: 'Tu as multiplié 3,6 par 2,5. Quel nombre, multiplié par lui-même, donne 25 ?' }, { txt: '18 km', ok: 1 }, { txt: '45 km', aide: '12,5 × 12,5, c’est bien plus que 25. Essaie de petits nombres : 4 × 4, 5 × 5…' }, { txt: '90 km', aide: 'Tu as multiplié 25 par 3,6. Il faut d’abord trouver le nombre qui, multiplié par lui-même, donne 25.' }], fait: '5 × 5 = 25, et 5 × 3,6 = 18 km. Au-delà, la Terre est ronde : elle cache le bas du paysage.' },
      { t: 'choix', dis: 'L’armée ennemie est à 18 km et marche à 4 km par heure. Combien de temps reste-t-il pour se préparer ?', vue: 'alerte',
        options: [{ txt: '4 h 30 min', ok: 1 }, { txt: '4 h 50 min', aide: '4,5 heures, ce n’est pas 4 h 50 : une demi-heure dure 30 minutes.' }, { txt: '14 h', aide: 'On ne soustrait pas : combien de fois 4 km dans 18 km ?' }, { txt: '3 h', aide: 'En 3 h, l’armée ne fait que 12 km.' }], fait: '18 ÷ 4 = 4,5 heures, donc 4 h 30 min. Vite, on ferme !' },
      { t: 'choix', dis: 'Il y a 5 400 kg de farine. Les 60 habitants du château en mangent 1 kg chacun par jour. Combien de jours peuvent-ils tenir ?', vue: reserve, dessine(T) { sacs(T, 5400); },
        options: [{ txt: '54 jours', aide: 'Pour 54 jours, il suffit de 54 × 60 = 3 240 kg. Il en reste !' }, { txt: '90 jours', ok: 1 }, { txt: '900 jours', aide: 'Vérifie les zéros : 900 × 60 = 54 000.' }, { txt: '324 jours', aide: 'En un jour, ils mangent 60 kg. Combien de fois 60 dans 5 400 ?' }], fait: '5 400 ÷ 60 = 90 jours : trois mois.' },
      { t: 'regle', dis: 'Mais 120 villageois se réfugient au château ! Avec les 60 habitants, combien de jours les 5 400 kg vont-ils durer ?', nom: 'Durée', min: 5, max: 100, pas: 5, val: 10, bon: 30, dit: v => v + ' jours',
        bouge(v, T) { sacs(T, 5400 - 180 * v); }, moins: v => `Après ${v} jours, il reste encore ${fr(5400 - 180 * v)} kg.`, plus: v => `En ${v} jours, il faudrait ${fr(180 * v)} kg de farine. Combien de personnes sont là, maintenant ?`, fait: '60 + 120 = 180 personnes, trois fois plus. 90 ÷ 3 = 30 jours.' },
      { t: 'choix', dis: 'La citerne contient 36 000 litres d’eau. Les 180 personnes utilisent 4 litres chacune par jour. Qu’est-ce qui manquera en premier ?', vue: 'cour',
        options: [{ txt: 'L’eau', aide: '180 × 4 = 720 litres par jour. 36 000 ÷ 720 = 50 jours. Compare avec la farine.' }, { txt: 'La farine', ok: 1 }, { txt: 'Les deux le même jour', aide: 'Calcule la durée de l’eau : 180 × 4 = 720 litres par jour.' }], fait: 'L’eau dure 36 000 ÷ 720 = 50 jours, la farine seulement 30. Et si le puits du château donne toujours, l’eau ne manquera pas.' },
      { t: 'chaine', vue: 'alerte', dis: 'Comment un siège se termine-t-il sans bataille ? Remets les causes dans l’ordre.',
        cartes: [{ rang: 3, txt: 'Affamé, le seigneur se rend' }, { rang: 1, txt: 'Plus aucune nourriture n’entre' }, { rang: 0, txt: 'L’ennemi encercle le château' }, { rang: 2, txt: 'Les réserves se vident' }],
        aides: ['Au début, les greniers sont pleins et les routes sont libres. Qui change cela ?', 'Le château est encerclé : que devient le chemin du village ?', 'Rien n’entre, et 180 personnes mangent chaque jour…', 'Il reste la fin du siège.'], fait: 'En 1203 et 1204, le roi Philippe Auguste a assiégé Château-Gaillard, en Normandie, pendant plus de six mois avant de le prendre.' }
    ]
  },
  {
    titre: 'Le trébuchet', retiens: 'Un trébuchet lance avec un contrepoids : deux fois plus lourd, il peut lancer à peu près deux fois plus loin.', image: ['siege'], decor: { vue: 'siege', siege: true },
    etapes: [
      { t: 'chaine', dis: 'Comment un trébuchet lance-t-il une pierre ? Remets le tir dans l’ordre.',
        cartes: [{ rang: 1, txt: 'Le lourd contrepoids tombe' }, { rang: 3, txt: 'La fronde s’ouvre et la pierre s’envole' }, { rang: 0, txt: 'On libère le crochet qui retient le bras' }, { rang: 2, txt: 'Le long bras se relève à toute vitesse' }],
        aides: ['Avant le tir, tout est bloqué. Que fait-on d’abord ?', 'Plus rien ne retient le bras. Qu’est-ce qui l’entraîne ?', 'Le contrepoids descend d’un côté. Et de l’autre côté ?', 'Il reste le moment où la pierre part.'], fait: 'Le contrepoids est au bout du bras court, la pierre au bout du bras long : quand l’un descend un peu, l’autre monte beaucoup, et très vite.' },
      { t: 'regle', vue: tir, dis: 'Avec un contrepoids de 2 t, ce petit trébuchet lance à 40 m. Le donjon est à 70 m. Quel contrepoids faut-il, si la distance grandit en proportion ?', nom: 'Contrepoids', min: 1, max: 6, pas: .5, val: 2, bon: 3.5, dit: v => fr(v) + ' t',
        bouge(v, T) { arc(T, 20 * v, v === 3.5); }, moins: v => `Avec ${fr(v)} t, la pierre tombe à ${fr(20 * v)} m. Combien de mètres pour 1 t ?`, plus: v => `Avec ${fr(v)} t, la pierre part à ${fr(20 * v)} m : trop loin. Combien de mètres pour 1 t ?`, fait: '2 t pour 40 m, donc 1 t pour 20 m. 70 ÷ 20 = 3,5 t.' },
      { t: 'choix', dis: 'Les plus grands trébuchets portaient un contrepoids de 10 t et lançaient une pierre de 100 kg. Combien de fois le contrepoids est-il plus lourd que la pierre ?', vue: 'siege',
        options: [{ txt: '10 fois', aide: '10 fois 100 kg, cela ne fait que 1 t.' }, { txt: '100 fois', ok: 1 }, { txt: '1 000 fois', aide: '1 000 fois 100 kg font 100 t. 10 t, c’est 10 000 kg.' }], fait: '10 t = 10 000 kg, et 10 000 ÷ 100 = 100. Ces géants lançaient à environ 200 m.' },
      { t: 'choix', dis: 'Un grand trébuchet tire 2 fois par heure, 10 heures par jour. Chaque pierre pèse 100 kg. Quelle masse de pierres faut-il pour un jour ?',
        options: [{ txt: '200 kg', aide: 'C’est pour une seule heure.' }, { txt: '1 t', aide: 'Il tire 2 fois par heure : 20 pierres dans la journée.' }, { txt: '2 t', ok: 1 }, { txt: '20 t', aide: '20 pierres de 100 kg font 2 000 kg.' }], fait: '2 × 10 = 20 pierres, et 20 × 100 = 2 000 kg, donc 2 t. Il fallait des tailleurs de pierre et des charrettes derrière chaque machine.' },
      { t: 'choix', dis: 'Les archers du château tirent jusqu’à 150 m. Où installer un trébuchet qui porte à 200 m ?',
        options: [{ txt: 'À 100 m du mur', aide: 'Les archers du château pourraient l’atteindre.' }, { txt: 'À 180 m du mur', ok: 1 }, { txt: 'À 250 m du mur', aide: 'Il serait à l’abri, mais ses pierres n’arriveraient pas au mur.' }], fait: 'Plus de 150 m pour être à l’abri des flèches, moins de 200 m pour toucher le mur : 180 m convient.' }
    ]
  },
  {
    titre: 'Pourquoi les châteaux changent', retiens: 'Chaque nouvelle attaque fait inventer une nouvelle défense, et chaque défense une nouvelle attaque.', image: ['%motte'], decor: { vue: 'tours' },
    etapes: [
      { t: 'touche', zones: ['donjon'], vue: 'cour', dis: 'Une partie de ce château a gardé l’ancienne forme carrée, avec quatre angles fragiles. Touche-la.', aide: 'Cherche une haute tour qui n’est pas ronde.', fait: 'Le donjon carré. À partir des années 1200, on préfère souvent les tours rondes.' },
      { t: 'chaine', vue: 'tours', dis: 'Du bois à la tour ronde : remets les causes et les conséquences dans l’ordre.',
        cartes: [{ rang: 2, txt: 'L’ennemi creuse sous les angles, et ils s’écroulent' }, { rang: 0, txt: 'Les tours de bois brûlent' }, { rang: 3, txt: 'On bâtit des tours rondes, sans angle' }, { rang: 1, txt: 'On bâtit des donjons de pierre carrés' }],
        aides: ['Les premiers châteaux étaient en bois. Quel était leur point faible ?', 'Contre le feu, on change de matériau.', 'Le feu ne marche plus. Que fait l’ennemi contre une tour carrée ?', 'Il reste la réponse des bâtisseurs.'], fait: 'Creuser sous un mur pour le faire tomber, cela s’appelle la sape.' },
      { t: 'choix', dis: 'Philippe Auguste prend Château-Gaillard en 1204. Dans quel siècle est-ce ?',
        options: [{ txt: 'Le XIe siècle', aide: 'Le XIe siècle va de 1001 à 1100.' }, { txt: 'Le XIIe siècle', aide: 'Le XIIe siècle va de 1101 à 1200. 1204, c’est juste après.' }, { txt: 'Le XIIIe siècle', ok: 1 }, { txt: 'Le XIVe siècle', aide: 'Le XIVe siècle va de 1301 à 1400.' }], fait: 'Le XIIIe siècle va de 1201 à 1300 : 1204 en fait partie.' },
      { t: 'choix', dis: 'On place souvent le Moyen Âge entre 476 et 1492. Combien d’années dure-t-il ?',
        options: [{ txt: '16 ans', aide: 'De 476 à 492, il y a 16 ans. Il en manque mille !' }, { txt: '916 ans', aide: 'De 476 à 1476, il y a déjà 1 000 ans.' }, { txt: '1 016 ans', ok: 1 }, { txt: '1 968 ans', aide: 'Tu as additionné. Pour une durée, on soustrait.' }], fait: '1492 − 476 = 1 016 : environ mille ans. Les châteaux forts en pierre n’occupent que la seconde moitié.' },
      { t: 'chaine', vue: 'general', dis: 'Et la fin des châteaux forts ? Remets l’histoire dans l’ordre.',
        cartes: [{ rang: 1, txt: 'Les boulets brisent les hauts murs' }, { rang: 3, txt: 'Les nobles habitent des châteaux à grandes fenêtres' }, { rang: 0, txt: 'Les armées ont des canons puissants' }, { rang: 2, txt: 'On se défend dans des forteresses basses et épaisses' }],
        aides: ['Tout commence par une nouvelle arme.', 'Que font ces canons aux murs du château ?', 'Les hauts murs ne protègent plus. Comment les soldats se défendent-ils ?', 'Le château ne sert plus à la guerre. Que devient-il ?'], fait: 'Au XVe siècle, les canons deviennent assez puissants pour abattre les murs. La guerre se fait alors dans des forteresses, et le château devient une belle maison, comme ceux de la Loire.' }
    ]
  }
];
// les sacs de farine, 300 kg chacun, dans la cour
function sacs(T, kg) { const n = Math.max(0, Math.ceil(kg / 300)); for (let i = 0; i < n; i++) { const x = -5.4 + 1.9 * (i % 6), z = 9 - 1.9 * Math.floor(i / 6); T.boite([x, 0, z], [x + 1.4, 1.7, z + 1.4], 0xe9d3a0, 1); } }
// le vol de la pierre : du trébuchet vers le donjon, qui est à 70 m (à 68 près dans la scène)
function arc(T, d, juste) {
  const a = [40, 9, 40], dir = [-47.5 / 67.9, -48.5 / 67.9], D = d * 67.9 / 70, h = d * .3; let p = a;
  for (let i = 1; i <= 14; i++) { const k = i / 14, q = [a[0] + dir[0] * D * k, 9 * (1 - k) + 4 * h * k * (1 - k) + (juste ? 14 * k : 0), a[2] + dir[1] * D * k]; T.trait(p, q, juste ? VERT : ROUGE, .35); p = q; }
  T.point(p, .9); T.etq(fr(d) + ' m', p);
}
