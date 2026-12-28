// Ce que le musée sait de ses animaux, et les missions des deux âges.
// Faits vérifiés (ordres de grandeur admis par les musées d'histoire naturelle) :
//   tyrannosaure  ~12 m, Crétacé supérieur (68 à 66 millions d'années), carnivore, Amérique du Nord
//   tricératops   8 à 9 m, Crétacé supérieur (68 à 66 Ma), herbivore, bec + batteries de dents
//   diplodocus    ~26 m, Jurassique supérieur (~150 Ma), herbivore, dents en crayons à l'avant
//   stégosaure    ~7 m (jusqu'à 9), Jurassique supérieur (~150 Ma), herbivore, 17 plaques, 4 piques
//   ptéranodon    ~6 m d'envergure, Crétacé supérieur (~85 Ma), mangeur de poissons, sans dents ;
//                 c'est un ptérosaure (reptile volant), PAS un dinosaure
//   platéosaure   5 à 10 m, Trias supérieur (~210 Ma), herbivore, Europe
//   Trias 252–201 Ma, Jurassique 201–145 Ma, Crétacé 145–66 Ma.
//   Repères : enfant de 7 ans ~1,20 m ; bus de ville 12 m ; maison à étage ~7 m de haut, 8 m de large.
// Les couleurs des modèles sont imaginées : le jeu le dit à chaque animal.

export const ANIMAUX = {
  triceratops: {
    nom: 'Tricératops', le: 'le tricératops', periode: 'cretace', jambe: 1.9, pas: .3,
    indice: 'Le tricératops a trois cornes et une grande collerette derrière la tête.',
    vie4: 'Le tricératops reprend vie ! Il a trois cornes, et il mange des plantes.',
    vie7: 'Le tricératops reprend vie ! Son nom veut dire : visage à trois cornes.',
    faits4: [['🌿', 'Il mange des plantes'], ['🦏', 'Il a 3 cornes']],
    faits7: [['📏', '8 à 9 m de long'], ['⏳', 'Crétacé : il y a 68 à 66 millions d’années'], ['🌿', 'Herbivore : un bec pour couper les plantes'], ['💡', 'Son nom veut dire « visage à trois cornes »']],
    dents: 'Un bec pour couper, et des dents serrées au fond pour hacher : il mangeait des plantes.',
    quand: 'Le tricératops vivait à la fin du Crétacé, il y a 68 à 66 millions d’années.',
    peau4: 'Sa peau avait des écailles.', peau: 'Sa peau : des empreintes montrent des écailles.'
  },
  trex: {
    nom: 'Tyrannosaure', le: 'le tyrannosaure', periode: 'cretace', jambe: 3.4, pas: .42,
    indice: 'Le tyrannosaure marche sur deux pattes. Il a une grosse tête et de tout petits bras.',
    vie4: 'Le tyrannosaure reprend vie ! Il marche sur deux pattes, et il mange de la viande.',
    vie7: 'Le tyrannosaure reprend vie ! Il était long comme un bus, avec de tout petits bras.',
    faits4: [['🥩', 'Il mange de la viande'], ['🦷', 'De grandes dents pointues']],
    faits7: [['📏', '12 m de long : comme un bus'], ['⏳', 'Crétacé : il y a 68 à 66 millions d’années'], ['🥩', 'Carnivore : il mangeait de la viande'], ['💡', 'De tout petits bras, mais une mâchoire très puissante']],
    dents: 'De grandes dents pointues, pour mordre : il mangeait de la viande.',
    quand: 'Le tyrannosaure vivait à la fin du Crétacé, il y a 68 à 66 millions d’années.',
    peau4: 'Des empreintes de sa peau montrent des écailles.', peau: 'Sa peau : des empreintes montrent des écailles. Avait-il des plumes ailleurs ? Les savants en discutent encore.'
  },
  diplodocus: {
    nom: 'Diplodocus', le: 'le diplodocus', periode: 'jurassique', jambe: 3.2, pas: .26,
    indice: 'Le diplodocus a un très long cou et une très longue queue.',
    vie4: 'Le diplodocus reprend vie ! Il a un très long cou, et il mange des plantes.',
    vie7: 'Le diplodocus reprend vie ! Il mesurait environ 26 mètres : plus de deux bus à la file.',
    faits4: [['🌿', 'Il mange des plantes'], ['📏', 'Un très long cou']],
    faits7: [['📏', 'Environ 26 m : plus de 2 bus'], ['⏳', 'Jurassique : il y a environ 150 millions d’années'], ['🌿', 'Herbivore : il ratissait les feuilles'], ['💡', 'Sa queue était fine comme un fouet']],
    dents: 'De petites dents fines comme des crayons, seulement à l’avant, pour ratisser les feuilles : il mangeait des plantes.',
    quand: 'Le diplodocus vivait au Jurassique, il y a environ 150 millions d’années.',
    peau4: 'Sa peau avait des écailles.', peau: 'Sa peau : des empreintes montrent des écailles de plusieurs formes.'
  },
  stegosaure: {
    nom: 'Stégosaure', le: 'le stégosaure', periode: 'jurassique', jambe: 1.8, pas: .28,
    indice: 'Le stégosaure a de grandes plaques sur le dos et des piques au bout de la queue.',
    vie4: 'Le stégosaure reprend vie ! Il a des plaques sur le dos, et il mange des plantes.',
    vie7: 'Le stégosaure reprend vie ! Il portait dix-sept plaques sur le dos et quatre piques sur la queue.',
    faits4: [['🌿', 'Il mange des plantes'], ['🔶', 'Des plaques sur le dos']],
    faits7: [['📏', 'Jusqu’à 9 m de long'], ['⏳', 'Jurassique : il y a environ 150 millions d’années'], ['🌿', 'Herbivore : il broutait les plantes basses'], ['💡', '17 plaques sur le dos, 4 piques sur la queue']],
    dents: 'Un petit bec et de toutes petites dents : il mangeait des plantes basses.',
    quand: 'Le stégosaure vivait au Jurassique, il y a environ 150 millions d’années.',
    peau4: 'Ses cousins avaient des écailles.', peau: 'Sa peau : un proche cousin a laissé des empreintes d’écailles.'
  },
  pteranodon: {
    nom: 'Ptéranodon', le: 'le ptéranodon', periode: 'cretace', vol: true,
    indice: 'Le ptéranodon vole : il a de grandes ailes et un long bec.',
    vie4: 'Le ptéranodon s’envole ! Attention : ce n’est pas un dinosaure. C’est un reptile volant, un cousin des dinosaures.',
    vie7: 'Le ptéranodon s’envole ! Ce n’est pas un dinosaure : c’est un ptérosaure, un reptile volant, cousin des dinosaures.',
    faits4: [['🪽', 'Il vole'], ['🐟', 'Il pêche des poissons'], ['❗', 'Ce n’est pas un dinosaure']],
    faits7: [['📏', 'Environ 6 m, les ailes ouvertes'], ['⏳', 'Crétacé : il y a environ 85 millions d’années'], ['🐟', 'Il pêchait des poissons, sans aucune dent'], ['❗', 'Pas un dinosaure : un ptérosaure, reptile volant']],
    dents: 'Un long bec sans aucune dent : il attrapait des poissons.',
    quand: 'Le ptéranodon vivait au Crétacé, il y a environ 85 millions d’années.',
    peau4: 'Ses cousins avaient un duvet sur le corps.', peau: 'Son corps : des cousins portaient un duvet de fins filaments. Lui aussi, peut-être.'
  },
  plateosaure: {
    nom: 'Platéosaure', le: 'le platéosaure', periode: 'trias', jambe: 1.75, pas: .36,
    indice: 'Le platéosaure marche sur deux pattes et a un long cou.',
    quand: 'Le platéosaure vivait au Trias, il y a environ 210 millions d’années : c’est l’un des premiers grands dinosaures.'
  }
};

export const PERIODES = [
  { cle: 'trias', nom: 'Trias', dates: 'il y a 252 à 201 millions d’années' },
  { cle: 'jurassique', nom: 'Jurassique', dates: 'il y a 201 à 145 millions d’années' },
  { cle: 'cretace', nom: 'Crétacé', dates: 'il y a 145 à 66 millions d’années' }
];

const NOMS = { crane: 'le crâne', cou: 'le cou', dos: 'les côtes', bassin: 'le bassin', queue: 'la queue', plaques: 'les plaques',
  av_G: 'une patte avant', av_D: 'une patte avant', ar_G: 'une patte arrière', ar_D: 'une patte arrière' };

/** Les pièces à poser : à 4 ans, quelques gros morceaux ; à 7 ans, chaque os du montage. */
export function groupes(id, age) {
  const vol = id === 'pteranodon', rex = id === 'trex', plaques = id === 'stegosaure' ? ['plaques'] : [];
  if (age === 4) {
    if (vol) return [
      { nom: 'la tête', membres: ['crane', 'cou'] }, { nom: 'le corps', membres: ['dos', 'bassin', 'queue', 'ar_G', 'ar_D'] },
      { nom: 'une aile', membres: ['av_G'] }, { nom: 'une aile', membres: ['av_D'] }];
    return [
      { nom: 'la tête', membres: ['crane', 'cou'] }, { nom: 'le corps', membres: ['dos', 'bassin', ...plaques] },
      { nom: 'la queue', membres: ['queue'] }, { nom: 'les pattes', membres: ['av_G', 'av_D', 'ar_G', 'ar_D'] }];
  }
  if (vol) return [
    { nom: 'le crâne', membres: ['crane'] }, { nom: 'le cou', membres: ['cou'] }, { nom: 'les côtes', membres: ['dos'] },
    { nom: 'le bassin et la queue', membres: ['bassin', 'queue'] }, { nom: 'une aile', membres: ['av_G'] }, { nom: 'une aile', membres: ['av_D'] },
    { nom: 'les pattes', membres: ['ar_G', 'ar_D'] }];
  return ['crane', 'cou', 'dos', 'bassin', 'queue', ...plaques, 'av_G', 'av_D', 'ar_G', 'ar_D'].map(p => (
    { nom: rex && p.startsWith('av') ? 'un petit bras' : NOMS[p], membres: [p] }));
}

const O = (t, ico, ok, non) => ({ t, ico, ok: !!ok, non });
const PLANTES = (ok, non) => O('Des plantes', '🌿', ok, non), VIANDE = (ok, non) => O('De la viande', '🥩', ok, non), POISSON = (ok, non) => O('Des poissons', '🐟', ok, non);
const regime = (a, bon, a7) => ({
  scene: { t: 'crane', a }, q: a === 'pteranodon' ? 'Regarde bien son long bec. Que mange-t-il ?' : 'Regarde bien ses dents. Que mange-t-il ?', img: ['🦷', '❓'],
  options: (a7 ? [PLANTES, VIANDE, POISSON] : [PLANTES, VIANDE]).map((f, i) => f(i === bon, 'Regarde encore : ' + ANIMAUX[a].dents.split(':')[0].trim().replace(/^./, c => c.toLowerCase()) + '.')),
  bravo: 'Oui ! C’est le crâne ' + { triceratops: 'du tricératops', trex: 'du tyrannosaure', diplodocus: 'du diplodocus', stegosaure: 'du stégosaure', pteranodon: 'du ptéranodon' }[a] + '. ' + ANIMAUX[a].dents
});
const touche = (animaux, cible, q, bravo, echelle) => ({ animaux, cible, q, bravo, echelle: echelle || 'egale' });

export const SALLES = {
  4: [{ nom: 'La galerie des géants', quoi: 'Des squelettes à remonter' }, { nom: 'La salle des dents et des ailes', quoi: 'Qui mange quoi ? Qui vole ?' }],
  7: [{ nom: 'Le chantier et la galerie', quoi: 'Fouiller, remonter, mesurer' }, { nom: 'La salle du temps', quoi: 'Trias, Jurassique, Crétacé' }]
};

export const MISSIONS = {
  4: [
    { ico: '🦴', etapes: [{ t: 'monte', a: 'triceratops' }] },
    { ico: '👆', etapes: [{ t: 'touche', img: ['👂', '👆'], manches: [
      touche(['triceratops', 'diplodocus', 'trex'], 'diplodocus', 'Touche le diplodocus.', 'Oui ! C’est le diplodocus, avec son très long cou.'),
      touche(['trex', 'triceratops', 'stegosaure'], 'trex', 'Touche le tyrannosaure.', 'Oui ! C’est le tyrannosaure : une grosse tête et de petits bras.'),
      touche(['stegosaure', 'trex', 'triceratops'], 'triceratops', 'Touche le tricératops.', 'Oui ! C’est le tricératops, avec ses trois cornes.'),
      touche(['diplodocus', 'stegosaure', 'triceratops'], 'stegosaure', 'Touche le stégosaure.', 'Oui ! C’est le stégosaure, avec ses plaques sur le dos.')] }] },
    { ico: '🦴', etapes: [{ t: 'monte', a: 'diplodocus' }] },
    { ico: '📏', etapes: [{ t: 'touche', img: ['📏', '👆'], manches: [
      touche(['stegosaure', 'diplodocus'], 'diplodocus', 'Touche le plus grand.', 'Oui ! Le diplodocus est le plus grand : il est très, très long.', 'vraie'),
      touche(['trex', 'pteranodon'], 'pteranodon', 'Touche le plus petit.', 'Oui ! Le ptéranodon est le plus petit des deux.', 'vraie'),
      touche(['triceratops', 'diplodocus'], 'triceratops', 'Touche le plus petit.', 'Oui ! Le tricératops est plus petit que le diplodocus.', 'vraie'),
      touche(['trex', 'stegosaure'], 'trex', 'Touche le plus grand.', 'Oui ! Le tyrannosaure est plus grand que le stégosaure.', 'vraie')] }] },
    { ico: '🦴', etapes: [{ t: 'monte', a: 'trex' }] },
    { ico: '🦷', etapes: [{ t: 'choix', manches: [regime('trex', 1), regime('triceratops', 0), regime('diplodocus', 0)] }] },
    { ico: '🦴', etapes: [{ t: 'monte', a: 'stegosaure' }] },
    { ico: '🪽', etapes: [{ t: 'monte', a: 'pteranodon' }, { t: 'touche', img: ['🪽', '👆'], manches: [
      touche(['triceratops', 'pteranodon', 'stegosaure'], 'pteranodon', 'Touche celui qui vole.', 'Oui ! Le ptéranodon vole. Ce n’est pas un dinosaure : c’est un reptile volant.')] }] }
  ],
  7: [
    { ico: '🖌️', etapes: [{ t: 'fouille', a: 'triceratops', q: 'À qui est ce crâne ?', options: ['stegosaure', 'triceratops', 'trex'],
      non: 'Regarde : trois cornes et une grande collerette.', bravo: 'Oui ! Trois cornes et une collerette : c’est un crâne de tricératops. Les paléontologues dégagent ainsi les fossiles, tout doucement, au pinceau.' }] },
    { ico: '🦴', etapes: [{ t: 'monte', a: 'triceratops' }] },
    { ico: '📏', etapes: [{ t: 'choix', manches: [
      { scene: { t: 'taille', a: 'trex', avec: [{ quoi: 'bus' }, { quoi: 'enfant', cote: 'tete' }] }, img: ['📏', '🚌'], q: 'Le tyrannosaure et le bus : lequel est le plus long ?',
        options: [O('Le tyrannosaure', '🦖', 0, 'Compare bien le bout de la queue et le bout du museau avec le bus.'), O('Pareil', '=', 1), O('Le bus', '🚌', 0, 'Compare bien le bout de la queue et le bout du museau avec le bus.')],
        bravo: 'Oui ! Le tyrannosaure mesurait environ 12 mètres : comme un bus de ville.' },
      { scene: { t: 'taille', a: 'diplodocus', avec: [{ quoi: 'bus' }, { quoi: 'enfant', cote: 'tete' }], apres: [{ quoi: 'bus', rang: 1 }] }, img: ['📏', '🚌'], q: 'Combien de bus à la file font à peu près la longueur du diplodocus ?',
        options: [O('1 bus', '1', 0, 'Un seul bus est bien trop court. Regarde jusqu’où va le cou.'), O('2 bus', '2', 1), O('5 bus', '5', 0, 'Cinq bus, ce serait trop long.')],
        bravo: 'Oui ! Environ 26 mètres : un peu plus de deux bus de 12 mètres à la file.' },
      { scene: { t: 'taille', a: 'triceratops', avec: [{ quoi: 'enfant', cote: 'tete' }, { quoi: 'maison', cote: 'derriere' }] }, img: ['📏', '🏠'], q: 'Qui est le plus haut ?',
        options: [O('L’enfant', '🧒', 0, 'L’enfant mesure 1 mètre 20 : il est bien plus petit que le tricératops.'), O('Le tricératops', '🦏', 0, 'Le dos du tricératops est à 3 mètres. Regarde le toit de la maison.'), O('La maison', '🏠', 1)],
        bravo: 'Oui ! La maison fait 7 mètres de haut, le tricératops environ 3 mètres, l’enfant 1 mètre 20.' },
      { scene: { t: 'taille', a: 'pteranodon', avec: [{ quoi: 'enfant', cote: 'dessous' }, { quoi: 'maison', cote: 'derriere' }] }, img: ['📏', '🪽'], q: 'Ses ailes ouvertes sont-elles plus larges que la maison ?',
        options: [O('Plus larges', '↔️', 0, 'Regarde le bout des ailes : dépassent-ils les murs de la maison ?'), O('Moins larges', '🏠', 1)],
        bravo: 'Oui ! Ses ailes ouvertes font environ 6 mètres, la maison 8 mètres. C’est quand même cinq enfants bras écartés !' }] }] },
    { ico: '🦴', etapes: [{ t: 'monte', a: 'diplodocus' }] },
    { ico: '⏳', etapes: [{ t: 'frise', animaux: ['diplodocus', 'trex', 'plateosaure', 'stegosaure', 'pteranodon', 'triceratops'] }] },
    { ico: '🪽', etapes: [{ t: 'monte', a: 'pteranodon' }, { t: 'choix', manches: [
      { scene: { t: 'animal', a: 'pteranodon' }, img: ['🪽', '❓'], q: 'Le ptéranodon est-il un dinosaure ?',
        options: [O('Oui', '✔️', 0, 'Il vivait au temps des dinosaures, mais il fait partie d’une autre famille : les ptérosaures.'), O('Non', '✖️', 1)],
        bravo: 'Bravo ! C’est un ptérosaure : un reptile volant, cousin des dinosaures, mais pas un dinosaure. Les oiseaux, eux, descendent de petits dinosaures à plumes !' }] }] },
    { ico: '🦷', etapes: [{ t: 'choix', manches: [regime('trex', 1, 1), regime('diplodocus', 0, 1), regime('pteranodon', 2, 1), regime('triceratops', 0, 1), regime('stegosaure', 0, 1)] }] },
    { ico: '🖌️', etapes: [{ t: 'fouille', a: 'trex', q: 'À qui est ce crâne ?', options: ['trex', 'diplodocus', 'pteranodon'],
      non: 'Regarde ces grandes dents pointues.', bravo: 'Oui ! De grandes dents pointues : c’est un crâne de tyrannosaure.' }, { t: 'monte', a: 'trex' }] }
  ]
};
