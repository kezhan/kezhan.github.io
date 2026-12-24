/* La grande plongée : ce que le jeu raconte. Les profondeurs, les animaux, les missions.
 *
 * Tout ce qui est affirmé ici est du savoir bien établi, dit simplement :
 *   - zone de la lumière 0-200 m, zone du crépuscule 200-1000 m, zone de minuit sous 1000 m
 *     (plus aucune lumière du soleil), abysses de 4000 à 6000 m ;
 *   - l'eau absorbe la lumière, le rouge d'abord, le bleu en dernier ;
 *   - l'eau profonde est froide partout : environ 4 °C vers 1000 m, environ 2 °C dans les abysses.
 * Les animaux du jeu sont agrandis pour être vus : leur vraie taille est écrite dans le carnet.
 */

/* Le monde est plus court que l'océan : on monte et on descend de 170 unités pour 5000 m.
 * Chaque zone occupe à peu près la même hauteur à l'écran ; l'instrument, lui, dit la vraie profondeur. */
export const ECHELLE = [[0, 0], [-14, 30], [-45, 200], [-90, 1000], [-135, 4000], [-170, 5000]];
export const FOND = -170;

function entre(table, v, i, j) {
  for (let k = 1; k < table.length; k++) {
    const a = table[k - 1], b = table[k];
    if ((v - a[i]) * (v - b[i]) <= 0) return a[j] + (b[j] - a[j]) * (v - a[i]) / (b[i] - a[i] || 1);
  }
  return Math.abs(v - table[0][i]) < Math.abs(v - table[table.length - 1][i]) ? table[0][j] : table[table.length - 1][j];
}
export const profondeur = y => entre(ECHELLE, Math.min(0, y), 0, 1);      // hauteur du monde -> mètres
export const hauteur = m => entre(ECHELLE, m, 1, 0);                       // mètres -> hauteur du monde

/* Température d'une mer chaude, en gros : tiède en haut, puis elle chute, puis reste glacée. */
const TEMPERATURES = [[0, 26], [30, 25], [200, 15], [1000, 5], [4000, 2], [5000, 2]];
export const temperature = m => entre(TEMPERATURES, m, 0, 1);

export const ZONES = [
  {id: 'lumiere', nom: 'Zone de la lumière', de: 0, a: 200, couleur: '#39c0e6',
   dit: 'Zone de la lumière, de 0 à 200 mètres. Le soleil éclaire l’eau : les algues peuvent pousser, et beaucoup d’animaux trouvent à manger.',
   dit4: 'Ici, le soleil éclaire l’eau.'},
  {id: 'crepuscule', nom: 'Zone du crépuscule', de: 200, a: 1000, couleur: '#1f5fa8',
   dit: 'Zone du crépuscule, de 200 à 1000 mètres. Il reste un tout petit peu de lumière bleue, mais plus assez pour les plantes.',
   dit4: 'Il fait de plus en plus sombre.'},
  {id: 'nuit', nom: 'Zone de minuit', de: 1000, a: 4000, couleur: '#141f52',
   dit: 'Zone de minuit, sous 1000 mètres. Plus aucune lumière du soleil n’arrive jusqu’ici : il fait nuit tout le temps.',
   dit4: 'Ici, il fait toujours nuit.'},
  {id: 'abysses', nom: 'Abysses', de: 4000, a: 6000, couleur: '#07091f',
   dit: 'Les abysses, sous 4000 mètres. Il fait noir, l’eau est glacée, environ 2 degrés, et tout le poids de l’eau appuie très fort.',
   dit4: 'Nous voilà tout au fond de la mer.'}
];
export const zoneDe = m => ZONES.find(z => m < z.a) || ZONES[3];

/* Les animaux. x, y, z : où ils vivent dans le monde ; t : leur longueur à l'écran ;
 * nage : 'ronde' (une boucle), 'pose' (sur le fond), 'derive' (monte et descend doucement). */
export const ANIMAUX = [
  {id: 'tortue', nom: 'Tortue marine', le: 'la tortue', un: 'une tortue', x: -40, y: -5.5, z: -3, t: 2.6, nage: 'ronde', rx: 13, rz: 2.5, ry: 1.2, v: 1.5,
   taille: 'Environ 1 mètre',
   fait4: 'La tortue de mer respire de l’air. Elle remonte à la surface pour respirer.',
   fait7: 'La tortue marine respire de l’air : elle doit remonter à la surface. Beaucoup de tortues mangent des méduses. La femelle pond ses œufs dans le sable d’une plage.'},
  {id: 'clown', nom: 'Poisson-clown', le: 'le poisson-clown', un: 'un poisson-clown', x: -27, y: -6.9, z: -4, t: 1.15, nage: 'ronde', rx: 1.6, rz: 0.35, ry: 0.3, v: 1.3,
   taille: 'Grand comme ta main',
   fait4: 'Le poisson-clown habite dans une anémone. Elle pique les autres poissons, mais pas lui !',
   fait7: 'Le poisson-clown vit caché dans une anémone de mer. Les tentacules de l’anémone piquent les autres poissons, mais lui est protégé par le mucus qui couvre sa peau.'},
  {id: 'pieuvre', nom: 'Pieuvre', le: 'la pieuvre', un: 'une pieuvre', x: -52, y: -9.2, z: -2.5, t: 1.5, nage: 'pose',
   taille: 'Jusqu’à 1 mètre, bras compris',
   fait4: 'La pieuvre a huit bras. Compte-les !',
   fait7: 'La pieuvre a huit bras couverts de ventouses, trois cœurs et le sang bleu. Elle change de couleur pour se cacher. Elle mange des crabes et des coquillages.'},
  {id: 'meduse', nom: 'Méduse', le: 'la méduse', un: 'une méduse', x: -4, y: -8, z: -3, t: 1.7, nage: 'derive', copies: [[4.5, -2.5, -2.5], [-3.5, 2.5, -5]],
   taille: 'Grande comme une assiette',
   fait4: 'La méduse est toute molle. Elle n’a pas d’os. Attention : elle pique !',
   fait7: 'La méduse n’a ni os, ni cerveau, ni cœur. Son corps est fait presque entièrement d’eau. Ses tentacules piquent pour attraper du plancton et de petits animaux.'},
  {id: 'dauphin', nom: 'Dauphin', le: 'le dauphin', un: 'un dauphin', x: 22, y: -5, z: -4, t: 3.6, nage: 'ronde', rx: 14, rz: 3, ry: 1.8, v: 3.2, copies: [[-3.2, -1.2, -1.8]],
   taille: '2 à 4 mètres',
   fait4: 'Le dauphin n’est pas un poisson. Il respire de l’air par un trou sur sa tête.',
   fait7: 'Le dauphin est un mammifère, comme nous. Il respire de l’air par son évent, un trou au sommet de sa tête, et la maman allaite son petit. Il chasse des poissons.'},
  {id: 'requin', nom: 'Requin', le: 'le requin', un: 'un requin', x: 3, y: -22, z: -4, t: 4.4, nage: 'ronde', rx: 13, rz: 3, ry: 1.5, v: 2.4,
   taille: 'Environ 2 mètres',
   fait4: 'Le requin est un grand poisson. Ses dents repoussent toute sa vie.',
   fait7: 'Le requin est un poisson. Son squelette n’est pas en os mais en cartilage, souple comme ton oreille. Ses dents tombent et repoussent toute sa vie. Il chasse des poissons.'},
  {id: 'baleine', nom: 'Baleine à bosse', le: 'la baleine', un: 'une baleine', x: 55, y: -31, z: -9.5, t: 14, nage: 'ronde', rx: 20, rz: 3, ry: 2.5, v: 1.7,
   taille: '12 à 16 mètres',
   fait4: 'La baleine à bosse est énorme. Les papas baleines chantent sous l’eau !',
   fait7: 'La baleine à bosse est un mammifère long comme un autobus. Elle n’a pas de dents mais des fanons, comme un peigne géant, pour filtrer le krill et les petits poissons. Les mâles chantent.'},
  {id: 'lanterne', nom: 'Poisson-lanterne', le: 'le poisson-lanterne', un: 'un poisson-lanterne', x: 36, y: -66, z: -3, t: 1.25, nage: 'ronde', rx: 6, rz: 1.5, ry: 1, v: 1.5,
   copies: [[-1.8, 0.7, -1], [-3.3, -0.5, 0.8], [-5, 0.4, -1.6], [-6.4, -0.9, 0.2]], lueur: 0x8ff4ff,
   taille: 'Petit comme ton doigt',
   fait4: 'Le poisson-lanterne fabrique sa lumière. Il brille dans le noir !',
   fait7: 'Le poisson-lanterne fabrique sa propre lumière avec de petits organes alignés sous son ventre : c’est la bioluminescence. La nuit, il monte près de la surface pour manger du plancton.'},
  {id: 'calmar', nom: 'Calmar', le: 'le calmar', un: 'un calmar', x: 62, y: -82, z: -4, t: 3.4, nage: 'ronde', rx: 9, rz: 2, ry: 1.5, v: 1.8,
   taille: 'Selon l’espèce, de quelques centimètres à plus de 10 mètres',
   fait4: 'Le calmar avance en soufflant de l’eau, comme une petite fusée.',
   fait7: 'Le calmar a huit bras et deux longs tentacules. Il avance en soufflant de l’eau, comme une fusée. Beaucoup d’animaux des profondeurs sont rouges : sans lumière rouge, ils paraissent noirs, presque invisibles.'},
  {id: 'cachalot', nom: 'Cachalot', le: 'le cachalot', un: 'un cachalot', x: 50, y: -95, z: -8.5, t: 15, nage: 'ronde', rx: 18, rz: 3, ry: 2, v: 1.6,
   taille: 'Jusqu’à 16 mètres ou plus',
   fait4: 'Le cachalot retient son souffle très longtemps pour plonger dans le noir.',
   fait7: 'Le cachalot est le plus grand animal à dents du monde. Il respire à la surface, puis plonge à plus de 1000 mètres en retenant son souffle, parfois plus d’une heure, pour chasser les calmars dans le noir.'},
  {id: 'baudroie', nom: 'Baudroie des abysses', le: 'la baudroie', un: 'une baudroie', x: 58, y: -116, z: -3, t: 2.3, nage: 'ronde', rx: 5, rz: 1.5, ry: 1, v: 0.6, lueur: 0xb8fbff, os: 'leurre',
   taille: 'Souvent pas plus grosse qu’un ballon',
   fait4: 'La baudroie a une petite lampe sur la tête pour attirer son repas.',
   fait7: 'La baudroie des abysses pêche avec une lanterne ! Au bout de sa canne, des bactéries fabriquent de la lumière. Les petits animaux s’approchent… et elle les avale. Seule la femelle a cette canne.'},
  {id: 'dumbo', nom: 'Poulpe dumbo', le: 'le poulpe dumbo', un: 'un poulpe dumbo', x: 66, y: -162.5, z: -3, t: 1.9, nage: 'derive',
   taille: 'Souvent 20 à 30 centimètres',
   fait4: 'Le poulpe dumbo nage en battant ses nageoires, qui ressemblent à de grandes oreilles !',
   fait7: 'Le poulpe dumbo nage en battant ses deux nageoires, qui ressemblent à des oreilles. Il vit très profond, là où l’eau est glacée et où il fait toujours nuit.'}
];
export const animal = id => ANIMAUX.find(a => a.id === id);

/* Les missions. Trois sortes :
 *   photo      : trouver et photographier un animal (cible : ceux qui conviennent) ;
 *   profondeur : amener le sous-marin entre deux profondeurs et s'y arrêter ;
 *   quiz       : aller assez profond (sous), puis répondre à une question.
 * Une erreur ne coûte rien : elle déclenche une aide (aide, ou autre[animal]) et la flèche. */
export const MISSIONS = {
  4: [
    {type: 'photo', cible: ['tortue'], texte: 'Trouve la tortue !',
     dit: 'Touche l’eau pour faire avancer ton sous-marin. Trouve la tortue, et touche-la pour la prendre en photo !',
     aide: 'La tortue nage tout près, au-dessus des coraux. Suis la flèche !'},
    {type: 'photo', cible: ['clown'], texte: 'Trouve le poisson-clown !',
     dit: 'Trouve le poisson-clown. Il est orange et blanc, et il habite dans une anémone.',
     aide: 'Le poisson-clown est orange avec des bandes blanches. Suis la flèche !'},
    {type: 'photo', cible: ['pieuvre'], texte: 'Trouve la pieuvre !',
     dit: 'Trouve la pieuvre. Elle se cache sur un rocher, avec ses huit bras.',
     aide: 'La pieuvre est posée sur un rocher, au fond. Suis la flèche !'},
    {type: 'photo', cible: ['meduse'], texte: 'Trouve une méduse !',
     dit: 'Trouve une méduse. Elle est rose et toute molle.',
     aide: 'Les méduses flottent comme de petits parapluies roses. Suis la flèche !'},
    {type: 'photo', cible: ['dauphin'], texte: 'Trouve le dauphin !',
     dit: 'Trouve le dauphin. Il nage vite, tout près de la surface.',
     aide: 'Les dauphins nagent en haut, près de la surface. Suis la flèche !'},
    {type: 'photo', cible: ['requin'], texte: 'Trouve le requin !',
     dit: 'Trouve le requin. Il est gris, avec un aileron pointu. Descends un peu.',
     aide: 'Le requin nage un peu plus bas, le long du grand mur de rochers. Suis la flèche !'},
    {type: 'photo', cible: ['baleine'], texte: 'Trouve la baleine !',
     dit: 'Trouve la baleine. Elle est énorme, longue comme un autobus !',
     aide: 'La baleine est énorme. Elle nage au large, un peu plus bas. Suis la flèche !'},
    {type: 'photo', cible: ['lanterne'], texte: 'Trouve le poisson qui brille !',
     dit: 'Maintenant, descends, descends… Il fait de plus en plus noir ! Trouve le petit poisson qui brille.',
     aide: 'Descends dans le noir : de petites lumières bleues brillent. Suis la flèche !'}
  ],
  7: [
    {type: 'profondeur', zone: 'lumiere', de: 88, a: 112, texte: 'Descends à 100 mètres, pile.',
     dit: 'Regarde le profondimètre, à droite. Descends à 100 mètres, et arrête-toi.',
     aide: 'Le profondimètre affiche la profondeur en mètres. Monte ou descends doucement jusqu’à lire 100.',
     bravo: 'Bravo, 100 mètres ! Ici, le soleil éclaire encore l’eau : c’est la zone de la lumière, de 0 à 200 mètres.'},
    {type: 'photo', zone: 'lumiere', cible: ['tortue'], texte: 'Qui mange les méduses ? Photographie-le.',
     dit: 'Qui mange qui ? Trouve l’animal qui mange les méduses, et photographie-le.',
     aide: 'Cherche un animal à carapace, qui nage au-dessus des coraux.',
     autre: {meduse: 'Ça, c’est la méduse ! Mais qui la mange ? Un animal à carapace, près des coraux.',
             requin: 'Le requin chasse surtout des poissons. Cherche un animal à carapace.',
             dauphin: 'Le dauphin chasse des poissons. Cherche un animal à carapace.'},
     bravo: 'Oui ! Beaucoup de tortues marines mangent des méduses.'},
    {type: 'quiz', zone: 'crepuscule', sous: 200, texte: 'Descends sous 200 mètres, dans la zone du crépuscule.',
     dit: 'Descends sous 200 mètres, dans la zone du crépuscule, et regarde autour de toi.',
     aide: 'Descends encore : le profondimètre doit dépasser 200 mètres.',
     question: 'Pourquoi fait-il de plus en plus sombre ?',
     choix: [
       {t: 'Le soleil se couche', aide: 'Là-haut, il fait toujours jour ! Regarde vers le haut : la lumière vient de la surface.'},
       {t: 'L’eau arrête peu à peu la lumière', ok: true},
       {t: 'Les poissons éteignent la lumière', aide: 'Les poissons n’ont pas d’interrupteur ! Pense à toute l’eau qu’il y a maintenant au-dessus de nous.'}],
     bravo: 'Oui ! L’eau absorbe la lumière du soleil. Le rouge disparaît en premier, le bleu descend le plus loin : tout devient bleu, puis noir.'},
    {type: 'photo', zone: 'crepuscule', cible: ['lanterne', 'baudroie'], texte: 'Photographie un animal qui fabrique sa lumière.',
     dit: 'Ici, certains animaux fabriquent leur propre lumière. Trouve-en un, et photographie-le.',
     aide: 'Cherche de petits points bleus qui brillent dans l’eau sombre, vers 500 mètres.',
     autre: {calmar: 'Ce calmar ne brille pas. Cherche de petits points de lumière bleue, un peu plus haut.',
             cachalot: 'Le cachalot ne fabrique pas de lumière. Cherche de petits points bleus qui brillent.'},
     bravo: 'Bravo ! Un animal qui fabrique sa lumière, c’est la bioluminescence.'},
    {type: 'photo', zone: 'nuit', cible: ['baudroie'], texte: 'Sous 1000 m : trouve le poisson qui pêche avec une lanterne.',
     dit: 'Descends sous 1000 mètres, dans la zone de minuit. Allume ton phare, et trouve le poisson qui pêche avec une lanterne.',
     aide: 'Descends sous 1000 mètres et cherche une petite lumière qui se balance au bout d’une canne.',
     autre: {lanterne: 'Le poisson-lanterne brille, mais il ne pêche pas avec une canne. Descends plus bas, sous 1000 mètres.'},
     bravo: 'Oui, la baudroie ! Sa lanterne attire les petits animaux jusqu’à sa bouche.'},
    {type: 'photo', zone: 'nuit', cible: ['cachalot'], texte: 'Quel géant mange les calmars ? Photographie-le.',
     dit: 'Qui mange qui ? Un géant plonge depuis la surface, en retenant son souffle, pour manger des calmars. Trouve-le !',
     aide: 'Cherche un énorme animal à tête carrée, un peu au-dessous de 1000 mètres.',
     autre: {calmar: 'Ça, c’est le calmar ! Qui vient le chasser ? Un géant qui respire de l’air.',
             baudroie: 'La baudroie est toute petite. Cherche un géant qui respire de l’air.'},
     bravo: 'Oui ! Le cachalot plonge à plus de 1000 mètres pour chasser les calmars.'},
    {type: 'quiz', zone: 'abysses', sous: 4000, texte: 'Descends à 4000 mètres et lis le thermomètre.',
     dit: 'Descends à 4000 mètres, à l’entrée des abysses, et regarde bien le thermomètre.',
     aide: 'Descends encore : le profondimètre doit afficher 4000 mètres.',
     question: 'Quelle température fait-il ici ?',
     choix: [
       {t: '26 degrés, comme à la surface', aide: 'Regarde le thermomètre, sous le profondimètre : il a beaucoup baissé pendant la descente.'},
       {t: '100 degrés, l’eau bout', aide: 'Oh non, rien ne bout ici ! Lis le thermomètre, sous le profondimètre.'},
       {t: '2 degrés, presque de la glace', ok: true}],
     bravo: 'Oui, environ 2 degrés ! Le soleil ne chauffe que le dessus de l’océan. Sa chaleur ne descend pas jusqu’ici.'},
    {type: 'photo', zone: 'abysses', cible: ['dumbo'], texte: 'Tout au fond : photographie le poulpe à oreilles.',
     dit: 'Dernière mission ! Descends tout près du fond, et photographie le poulpe qui a de grandes oreilles.',
     aide: 'Descends jusqu’au fond, vers 4700 mètres, et éclaire avec ton phare.',
     bravo: 'Tu l’as trouvé, à presque 5000 mètres ! On ne connaît aucune pieuvre qui vive plus profond.'}
  ]
};
