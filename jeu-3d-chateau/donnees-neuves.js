// Le château fort — les missions ajoutées pour que chaque marche ait de quoi faire (voir marches.js).
// Mêmes étapes que donnees.js et donnees9.js, et trois choses de plus :
//   mot   : un mot à lire soi-même, affiché en grand et jamais dit (avec « touche »)
//   libre : une question sans bonne ni mauvaise réponse ; chaque option a son « fait »
//   numero (apresChacun) : un numéro au-dessus de chaque personnage touché, pour compter du doigt
// Réponses recalculées par verifier.js ; sources : outils-jeux/sources.md.
const P4 = (id, modele, x, z, rot = 0) => ({ id, modele, x, z, rot });
const ROUGE = 0xe0402c, OR = 0xffc928, BLEU = 0x2f7fe0, VERT = 0x3f9a62, SABLE = 0xf3dfae, BRUN = 0x9c6a35, PALE = 0xcfc7b6, GRIS = 0x8d8576;
// le pré devant la porte : rien n'y cache ce que l'on compte
const cour = { az: .04, el: .92, dist: 31, cible: [0, 0, 38.8], debout: { dist: 23, cible: [0, 0, 43] } };
const mur = { az: -.95, el: .3, dist: 60, cible: [-21, 4, 0], debout: { az: -1.15, el: .34, dist: 42, cible: [-21, 3, 0] } };
const tourSO = { az: -.75, el: .26, dist: 52, cible: [-20, 10, 20], debout: { dist: 40 } };
const s = (n, mot, pl = mot + 's') => n + ' ' + (n > 1 ? pl : mot);

// des sacs, par rangées de cinq : ceux qui étaient là, puis les nouveaux (dorés) ; `places` : le contour à remplir
function sacs(T, deja, plus = 0, places = 0, largeur = 5) {
  const ou = i => [-4.6 + 2 * (i % largeur), 42.3 - 3.2 * Math.floor(i / largeur)];
  for (let i = 0; i < deja + plus; i++) { const [x, z] = ou(i); T.boite([x, 0, z], [x + 1.4, 1.2, z + 1.4], i < deja ? BRUN : 0xd99a10, .999); T.boite([x + .15, 1.2, z + .15], [x + 1.25, 1.5, z + 1.25], i < deja ? SABLE : OR, .999); }
  for (let i = 0; i < places; i++) { const [x, z] = ou(i), a = [x - .2, .1, z - .2], b = [x + 1.6, .1, z - .2], c = [x + 1.6, .1, z + 1.6], d = [x - .2, .1, z + 1.6]; for (const [p, q] of [[a, b], [b, c], [c, d], [d, a]]) T.trait(p, q, ROUGE, .1); }
}
// des flèches posées dans la cour : chaque paquet serré en contient dix
function fleches(T, paquets, seules = 0) {
  for (let p = 0; p < paquets; p++) for (let i = 0; i < 10; i++) { const x = -7 + 3.4 * (p % 5) + .22 * i, z = 38.5 + 4.6 * Math.floor(p / 5); T.trait([x, .4, z], [x, .4, z + 4], BLEU, .07); }
  for (let i = 0; i < seules; i++) { const x = -7 + 3.4 * paquets + .6 * i; T.trait([x, .4, 38.5], [x, .4, 42.5], ROUGE, .1); }
}
const parts = (T, n, v) => { for (let a = 0; a < n; a++) for (let i = 0; i < v; i++) { const x = -7 + 4 * a + .36 * i; T.trait([x, .4, 39], [x, .4, 43], a % 2 ? BLEU : ROUGE, .1); } };
// un mur qui monte, rang par rang ; une couleur par jour
function rangs(T, v, but, parJour = 2, deja = 0) {
  for (let i = 0; i < v; i++) T.boite([-22, i * .9, -8], [-20, i * .9 + .8, 8], i < deja ? (i % 2 ? PALE : GRIS) : Math.floor((i - deja) / parJour) % 2 ? OR : BLEU, .85);
  if (but) T.trait([-20, but * .9, -9], [-20, but * .9, 9], ROUGE, .2);
}
// les tables du repas, huit places chacune
function tables(T, n) {
  for (let i = 0; i < n; i++) { const x = -7.2 + 5.4 * (i % 3), z = 38 + 4.8 * Math.floor(i / 3); T.boite([x, .6, z], [x + 3.8, .9, z + 1.6], 0xb07a45, .9); for (let k = 0; k < 8; k++) T.point([x + .4 + (k % 4), .8, z + (k < 4 ? -.7 : 2.3)], .36); }
}
const pains = (T, v) => { for (let i = 0; i < v; i++) { const x = -6.4 + 2.6 * (i % 6), z = 38.5 + 2.6 * Math.floor(i / 6); T.boite([x, .2, z], [x + 1.6, 1, z + 1.1], OR, .9); } };

export const NEUVES = {
  // ------------------------------------------------------------------ rien à lire, aucun nombre
  avant: {
    titre: 'Avant, après', retiens: 'D’abord on creuse. Ensuite on monte les murs. À la fin, on pose le toit.', image: ['tour_so'], decor: { vue: tourSO, sans: ['toit_so'] },
    etapes: [
      { t: 'choix', dis: 'La tour n’a pas de toit. Qu’est-ce qui vient avant ?', options: [{ img: ['tour_so', 'toit_so'], alt: 'la tour avec son toit', aide: 'Le toit vient à la fin.' }, { img: ['tour_so'], alt: 'la tour sans toit', ok: 1 }], apresOk: 'pose:toit_so', fait: 'Oui ! D’abord la tour, ensuite le toit.' },
      { t: 'choix', vue: 'donjon', dis: 'Qu’est-ce qui vient avant ?', options: [{ img: ['fondations'], alt: 'le trou et les premières pierres', ok: 1 }, { img: ['donjon', 'toit_donjon'], alt: 'le donjon fini', aide: 'Le donjon fini, c’est à la fin.' }], fait: 'Oui ! D’abord on creuse, ensuite on monte les murs.' },
      { t: 'choix', vue: 'general', dis: 'Les premiers châteaux étaient en bois. Lequel vient avant ?', options: [{ img: ['%vieux_donjon'], alt: 'le château de pierre', aide: 'Celui-là est en pierre. Cherche le bois.' }, { img: ['%motte'], alt: 'le château de bois', ok: 1 }], fait: 'Oui ! D’abord en bois, ensuite en pierre.' }
    ]
  },

  // ------------------------------------------------------------------ compter, petits nombres, un mot à lire
  garde: {
    titre: 'Compte les chevaliers', retiens: 'Pour compter sans se tromper, on touche chaque personne une seule fois.', image: ['@chevalier'],
    decor: { vue: 'gens', persos: [P4('c1', 'chevalier', -6, 41.6), P4('p1', 'paysan', -3.6, 41), P4('c2', 'chevalier', -1.2, 41.4), P4('c3', 'chevalier', 1.2, 41), P4('p2', 'paysanne', 3.6, 41.4), P4('c4', 'chevalier', 6, 41.6)] },
    etapes: [
      { t: 'perso', qui: ['c1', 'c2', 'c3', 'c4'], tous: true, dis: 'Compte les chevaliers. Touche-les un par un !', aide: 'Un chevalier porte un casque et une épée.', apresChacun: 'numero' },
      { t: 'choix', dis: 'Combien y a-t-il de chevaliers ?', options: [{ txt: '3', aide: 'Il en manque un. Compte encore !' }, { txt: '4', ok: 1 }, { txt: '6', aide: 'Tu as compté tout le monde. Compte seulement les casques !' }], fait: 'Oui ! Il y a 4 chevaliers.', apres: 'rentrent:c1:c4' },
      { t: 'choix', dis: 'Il y avait 4 chevaliers. 2 sont rentrés. Combien en reste-t-il dehors ?', options: [{ txt: '2', ok: 1 }, { txt: '4', aide: 'Deux chevaliers sont partis. Il en reste moins que 4.' }, { txt: '6', aide: 'Ils sont partis : on enlève, on n’ajoute pas.' }], fait: 'Oui ! 4 moins 2, il reste 2.' },
      { t: 'choix', dis: 'Il faut 5 gardes devant la porte. Il y en a 2. Combien en manque-t-il ?', options: [{ txt: '7', aide: '2 et 7, cela fait 9. C’est trop !' }, { txt: '5', aide: 'Il y en a déjà 2. Compte après 2 : 3, 4, 5.' }, { txt: '3', ok: 1 }], fait: 'Oui ! 2 et 3, cela fait 5.' }
    ]
  },
  farine: {
    titre: 'La réserve de farine', retiens: 'Dix, c’est deux rangées de cinq. Cela aide à compter vite !', image: ['cour', 'logis'], decor: { vue: cour },
    etapes: [
      { t: 'regle', dis: 'On apporte 5 sacs, puis encore 3 sacs. Combien de sacs en tout ?', nom: 'En tout', min: 1, max: 12, pas: 1, val: 1, bon: 8, dit: v => s(v, 'sac'), bouge(v, T) { sacs(T, Math.min(5, v), Math.max(0, v - 5)); }, moins: v => v < 5 ? 'Une rangée, c’est déjà 5 sacs. Ajoute-en !' : 'Après 5, compte encore 3 : 6, 7, 8.', plus: () => 'C’est trop ! Après 5, compte encore 3 : 6, 7, 8.', fait: 'Oui ! 5 et 3, cela fait 8.' },
      { t: 'regle', dis: 'Il y a 10 places. 6 sacs sont rangés. Combien de sacs faut-il encore ?', nom: 'Encore', min: 0, max: 9, pas: 1, val: 0, bon: 4, dit: v => s(v, 'sac'), bouge(v, T) { sacs(T, 6, v, 10); }, moins: () => 'Il reste des places vides.', plus: () => 'C’est trop ! Des sacs dépassent.', fait: 'Oui ! 6 et 4, cela fait 10.' },
      { t: 'choix', dis: 'Il y avait 10 sacs. On en mange 3. Combien en reste-t-il ?', dessine(T) { sacs(T, 7, 0, 10); }, options: [{ txt: '3', aide: '3, ce sont les sacs mangés.' }, { txt: '7', ok: 1 }, { txt: '13', aide: 'On mange des sacs : il en reste moins que 10.' }], fait: 'Oui ! 10 moins 3, il reste 7.' },
      { t: 'regle', dis: 'Range 12 sacs en 2 rangées pareilles. Combien de sacs par rangée ?', nom: 'Par rangée', min: 1, max: 9, pas: 1, val: 2, bon: 6, dit: v => s(v, 'sac'), bouge(v, T) { sacs(T, 2 * v, 0, 0, v); }, moins: v => `2 rangées de ${v}, cela fait ${2 * v}. Il en faut 12.`, plus: v => `2 rangées de ${v}, cela fait ${2 * v}. C’est plus que 12 !`, fait: 'Oui ! 6 et 6, cela fait 12.' }
    ]
  },
  mots: {
    titre: 'Lis et touche', retiens: 'Le guetteur lit un mot, regarde, et trouve. Comme toi !', image: ['puits'], decor: { vue: 'cour' },
    etapes: [['puits', 'puits', 'cour', 'Oui ! C’est le puits.'], ['forge', 'forge', 'cour', 'Oui ! C’est la forge.'], ['donjon', 'donjon', 'cour', 'Oui ! C’est le donjon.'], ['pont', 'pont', 'entree', 'Oui ! C’est le pont.'], ['tour', 'tour', 'general', 'Oui ! C’est une tour.'], ['village', 'village', 'alerte', 'Oui ! C’est le village.']]
      .map(([mot, zone, vue, fait]) => ({ t: 'touche', mot, zone, vue, dis: 'Lis le mot. Puis touche ce que c’est !', aide: 'Regarde la première lettre du mot.', fait }))
  },
  haut: {
    titre: 'Le mur qui monte', retiens: 'On monte un mur rang par rang. Deux par deux, on compte plus vite : 2, 4, 6, 8…', image: ['rempart'], decor: { vue: 'general' },
    etapes: [
      { t: 'chaine', vue: 'alerte', dis: 'Regarde bien. Range du plus petit au plus grand !', cartes: [{ rang: 2, txt: 'Le donjon' }, { rang: 0, txt: 'Une maison du village' }, { rang: 1, txt: 'Le rempart' }], aides: ['Regarde les petites maisons, devant le château.', 'Le donjon dépasse le mur. Qu’est-ce qui vient avant lui ?', 'Il reste le plus haut de tous !'], fait: 'Oui ! La maison, le rempart, puis le donjon.' },
      { t: 'regle', vue: mur, dis: 'Les maçons posent 2 rangs de pierres par jour. Combien de rangs en 4 jours ?', nom: 'En 4 jours', min: 1, max: 12, pas: 1, val: 2, bon: 8, dit: v => s(v, 'rang'), bouge(v, T) { rangs(T, v); }, moins: () => 'Chaque couleur, c’est un jour. Il faut 4 jours !', plus: () => 'C’est trop ! Compte 4 fois 2 : 2, 4, 6, 8.', fait: 'Oui ! 2, 4, 6, 8 : en 4 jours, 8 rangs.' },
      { t: 'regle', vue: mur, dis: 'Il y a 8 rangs. Le mur doit arriver au trait rouge, à 12 rangs. Combien en manque-t-il ?', nom: 'Encore', min: 0, max: 8, pas: 1, val: 0, bon: 4, dit: v => s(v, 'rang'), bouge(v, T) { rangs(T, 8 + v, 12, 2, 8); }, moins: () => 'Le mur n’arrive pas au trait rouge.', plus: () => 'Le mur dépasse le trait rouge !', fait: 'Oui ! 8 et 4, cela fait 12.' }
    ]
  },

  // ------------------------------------------------------------------ les dizaines, un partage
  fleches: {
    titre: 'Les flèches des archers', retiens: 'Dix flèches font un paquet : on compte d’abord les paquets, puis les flèches seules.', image: ['tour_no', 'toit_no'], decor: { vue: cour },
    etapes: [
      { t: 'choix', dis: 'Un paquet contient 10 flèches. Voici 3 paquets et 4 flèches seules. Combien de flèches en tout ?', dessine(T) { fleches(T, 3, 4); }, options: [{ txt: '7', aide: 'Tu as compté 3 paquets comme 3 flèches. Un paquet, c’est 10.' }, { txt: '34', ok: 1 }, { txt: '43', aide: 'Il y a 3 paquets et 4 flèches seules, pas le contraire.' }], fait: '10, 20, 30, puis 4 : cela fait 34 flèches.' },
      { t: 'regle', dis: 'Les archers ont besoin de 50 flèches. Combien de paquets de 10 faut-il ?', nom: 'Paquets', min: 1, max: 9, pas: 1, val: 1, bon: 5, dit: v => s(v, 'paquet'), bouge(v, T) { fleches(T, v); }, moins: v => `${s(v, 'paquet')}, cela fait ${10 * v} flèches. Il en faut 50.`, plus: v => `${s(v, 'paquet')}, cela fait ${10 * v} flèches. C’est plus que 50 !`, fait: '10, 20, 30, 40, 50 : il faut 5 paquets.' },
      { t: 'choix', dis: 'Il y a 34 flèches. Les archers en tirent 20. Combien en reste-t-il ?', dessine(T) { fleches(T, 3, 4); }, options: [{ txt: '14', ok: 1 }, { txt: '32', aide: '20, ce sont 2 paquets, pas 2 flèches.' }, { txt: '54', aide: 'Les flèches sont parties : il en reste moins que 34.' }], fait: 'On enlève 2 paquets : il reste 1 paquet et 4 flèches, donc 14.' },
      { t: 'regle', dis: '4 archers se partagent 20 flèches. Chacun reçoit pareil. Combien de flèches chacun ?', nom: 'Chacun', min: 1, max: 9, pas: 1, val: 1, bon: 5, dit: v => s(v, 'flèche'), bouge(v, T) { parts(T, 4, v); }, moins: v => `4 fois ${v}, cela fait ${4 * v}. Il reste des flèches à donner.`, plus: v => `4 fois ${v}, cela fait ${4 * v}. Il n’y a que 20 flèches !`, fait: '4 fois 5, cela fait 20 : chacun reçoit 5 flèches.' }
    ]
  },
  // ------------------------------------------------------------------ une multiplication, une division, une date, des causes
  repas: {
    titre: 'Un repas pour tous', retiens: 'Pour nourrir un château, il faut des champs, un moulin, un four… et savoir compter.', image: ['logis'], decor: { vue: cour },
    etapes: [
      { t: 'choix', dis: 'Le seigneur invite. Il y a 6 tables, avec 8 personnes à chaque table. Combien de personnes en tout ?', dessine(T) { tables(T, 6); }, options: [{ txt: '14', aide: 'Tu as additionné 6 et 8. Il y a 8 personnes à chaque table.' }, { txt: '42', aide: '6 × 7 = 42. Il manque une personne par table.' }, { txt: '48', ok: 1 }], fait: '6 × 8 = 48 : il y a 48 personnes.' },
      { t: 'regle', dis: 'Un grand pain suffit pour 4 personnes. Combien de pains pour 48 personnes ?', nom: 'Pains', min: 2, max: 20, pas: 1, val: 4, bon: 12, dit: v => s(v, 'pain'), bouge(v, T) { pains(T, v); }, moins: v => `${v} pains nourrissent ${4 * v} personnes. Il y en a 48.`, plus: v => `${v} pains nourrissent ${4 * v} personnes : c’est trop.`, fait: '48 ÷ 4 = 12 : il faut 12 pains.' },
      { t: 'choix', vue: 'general', dis: 'Les maçons ont commencé ce château en 1196. Ils ont travaillé 12 ans. En quelle année ont-ils fini ?', options: [{ txt: '1184', aide: 'Tu es remonté dans le temps. La fin vient après le début !' }, { txt: '1208', ok: 1 }, { txt: '1218', aide: 'De 1196 à 1200, il y a 4 ans. Combien en reste-t-il ?' }], fait: '1196 et 4 font 1200, puis encore 8 : 1208. Ce château est inventé, mais beaucoup de vrais datent de cette époque.' },
      { t: 'chaine', vue: 'village', dis: 'Du champ à la table : remets les travaux dans l’ordre.', cartes: [{ rang: 2, txt: 'On mélange la farine et l’eau' }, { rang: 0, txt: 'Les paysans coupent le blé' }, { rang: 3, txt: 'Le pain cuit dans le four' }, { rang: 1, txt: 'Le moulin écrase les grains' }], aides: ['Tout commence dans les champs.', 'On a des grains. Comment en faire de la farine ?', 'On a de la farine. Que faut-il pour faire une pâte ?', 'La pâte est prête. Il reste à la cuire !'], fait: 'Sans paysans, pas de pain : voilà pourquoi le seigneur a besoin d’eux, et eux de ses murs.' }
    ]
  },

  // ------------------------------------------------------------------ une question ouverte, deux avis
  avis: {
    titre: 'Faut-il relever une ruine ?', retiens: 'Relever une ruine ou la laisser : des gens sérieux ne sont pas d’accord. On écoute les raisons, puis chacun se fait son avis.', image: ['tourjeu_0', 'tourjeu_1'],
    decor: { vue: 'general', ruine: true },
    etapes: [
      { t: 'info', dis: 'En 1820, le château de Vianden, au Luxembourg, est vendu. L’acheteur revend les tuiles, les portes et les fenêtres : le château tombe en ruine. Plus tard, on l’a relevé. Fallait-il le faire ? Tout le monde n’est pas d’accord.', bouton: 'J’écoute les deux avis' },
      { t: 'choix', dis: '« Avec un toit et des murs solides, tout le monde peut visiter le château et comprendre la vie d’autrefois. » Quel avis cette raison défend-elle ?', options: [{ txt: 'Relever la ruine', ok: 1 }, { txt: 'Laisser la ruine', aide: 'Une ruine a-t-elle un toit ? Relis la raison.' }], fait: 'Oui. À Vianden, les travaux se sont terminés en 1990. Aujourd’hui, on visite les salles et la chapelle.' },
      { t: 'choix', dis: '« Les vieilles pierres sont vraies. Des murs neufs ne sont qu’une copie. » Quel avis cette raison défend-elle ?', options: [{ txt: 'Relever la ruine', aide: 'Relever, c’est bâtir des murs neufs. Celui qui parle n’en veut pas.' }, { txt: 'Laisser la ruine', ok: 1 }], fait: 'Oui. L’écrivain anglais John Ruskin pensait ainsi, au XIXe siècle. Pour lui, restaurer un monument, c’était le détruire.' },
      { t: 'choix', dis: 'À Pierrefonds, en France, l’architecte Viollet-le-Duc relève une ruine à partir de 1857. À l’intérieur, il invente une partie du décor. Quel problème cela pose-t-il ?', options: [{ txt: 'Un décor inventé fait tomber les murs', aide: 'Le château est toujours debout. Pense plutôt à ce que croit le visiteur.' }, { txt: 'Le visiteur peut croire que tout est ancien', ok: 1 }, { txt: 'On ne peut plus visiter le château', aide: 'Au contraire : il est réparé et on le visite.' }], fait: 'Oui. En revanche, à l’extérieur, il a montré qu’il connaissait très bien les châteaux du XIVe siècle.' },
      { t: 'choix', dis: 'Un fait se vérifie. Un avis se discute. Laquelle de ces phrases est un fait ?', options: [{ txt: 'Une ruine est plus belle qu’un château réparé', aide: 'Peut-on le mesurer ou le prouver ? Non : c’est un goût, donc un avis.' }, { txt: 'Il faut réparer tous les vieux châteaux', aide: '« Il faut », ici, cela se discute : c’est un avis.' }, { txt: 'Le château de Vianden a été vendu en 1820', ok: 1 }], fait: 'Oui ! On peut le vérifier dans des documents de l’époque.' },
      { t: 'libre', vue: 'tours', dis: 'Voici un château en ruine. Que fais-tu ? Il n’y a pas de mauvaise réponse.', options: [
        { txt: 'Je le relève en entier', effet: 'releve', fait: 'C’est ton avis. Tu devras dire aux visiteurs ce qui est ancien et ce qui est neuf.' },
        { txt: 'Je le laisse comme il est', fait: 'C’est ton avis. Tu devras surveiller les murs : la pluie et le gel les abîment.' },
        { txt: 'Je consolide seulement les murs', fait: 'C’est ton avis. Les murs tiennent, et le visiteur imagine le reste.' }] },
      { t: 'choix', dis: 'Une personne veut relever la ruine. Une autre veut la laisser. Sur quoi peuvent-elles tomber d’accord ?', options: [{ txt: 'Construire une tour de plus, pour faire joli', aide: 'Celle qui aime les vieilles pierres dirait non.' }, { txt: 'Empêcher les vieux murs de s’écrouler', ok: 1 }, { txt: 'Enlever les pierres pour bâtir des maisons', aide: 'Il ne resterait plus rien : aucune des deux ne le veut.' }], fait: 'Oui ! Ruskin lui-même demandait de bien entretenir les monuments : ainsi, ils n’ont pas besoin d’être refaits.' }
    ]
  }
};
