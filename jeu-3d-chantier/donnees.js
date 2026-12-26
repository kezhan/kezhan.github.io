/* Le grand chantier : les missions et tout ce qui se lit ou s'entend. Chaque fait a été relu.
 * texte : ce qui s'affiche ; dit : ce que la voix dit (sinon, le texte) ; fait : ce qu'on retient. */
import { M9 } from './donnees9.js';

export const ENGINS = {
  pelleteuse: {nom: 'la pelleteuse', le: 'La pelleteuse', role: 'elle creuse', signe: 'un long bras avec un godet au bout'},
  camion: {nom: 'le camion-benne', le: 'Le camion-benne', role: 'il transporte la terre', signe: 'une grande benne derrière la cabine'},
  betonniere: {nom: 'la bétonnière', le: 'La bétonnière', role: 'elle apporte le béton', signe: 'une grosse toupie qui tourne'},
  rouleau: {nom: 'le rouleau', le: 'Le rouleau', role: 'il écrase et aplatit le sol', signe: 'un gros cylindre lisse à l’avant'},
  grue: {nom: 'la grue', le: 'La grue', role: 'elle soulève ce qui est très lourd', signe: 'une tour très haute avec un crochet'}
};

export const MISSIONS = {
  4: [
    {id: 'engins', titre: 'Les engins', image: 'pelleteuse', fait: 'La pelleteuse creuse, le camion-benne transporte, la bétonnière apporte le béton, le rouleau aplatit et la grue soulève.'},
    {id: 'creuser', titre: 'On creuse', image: 'godet', fait: 'La pelleteuse creuse avec son godet : une énorme cuillère avec des dents.'},
    {id: 'camion', titre: 'Le camion', image: 'camion', fait: 'Quand la benne se lève, la terre glisse et tombe toute seule.'},
    {id: 'rouleau', titre: 'Le sol plat', image: 'rouleau', fait: 'Le rouleau est très lourd : il écrase la terre pour la rendre plate et dure.'},
    {id: 'beton', titre: 'Le béton', image: 'betonniere', fait: 'Le béton est mou quand on le verse. Ensuite, il devient dur comme de la pierre.'},
    {id: 'murs', titre: 'Les murs', image: 'grue', fait: 'La grue soulève ce qui est trop lourd pour nos bras.'},
    {id: 'ordre', titre: 'Dans l’ordre', image: 'ordre', fait: 'Une maison se construit de bas en haut : les fondations, puis les murs, et le toit à la fin.'},
    {id: 'toit', titre: 'Le toit', image: 'toit', fait: 'Le toit protège de la pluie et du soleil. Ce sont les murs qui le portent.'},
    {id: 'cour', titre: 'La cour', image: 'toboggan', fait: 'Sur un chantier, chaque engin a son travail. Ensemble, ils ont construit une école !'}
  ],
  7: [
    {id: 'plan', titre: 'Lire le plan', image: 'plan', fait: 'Un plan montre le chantier vu de dessus, comme le verrait un oiseau. Pour s’y retrouver, on cherche des repères : ici, la baraque et le grand arbre.',
      quiz: {question: 'Sur un plan vu de dessus, à quoi ressemble une table carrée ?', choix: [
        {t: 'À un carré', ok: 1}, {t: 'À une table avec quatre pieds', aide: 'Les pieds sont cachés sous le plateau : vu de dessus, on ne les voit pas.'}, {t: 'À une ligne toute fine', aide: 'Ça, c’est ce qu’on verrait en regardant le plateau de côté, juste à sa hauteur. D’en haut, on voit tout le plateau.'}], bravo: 'Oui ! D’en haut, on ne voit que le plateau : un carré.'}},
    {id: 'fondations', titre: 'Les fondations', image: 'fondations', fait: 'Les fondations posent le bâtiment sur un sol dur et répartissent son poids. Sans elles, il risquerait de s’enfoncer et de pencher.',
      quiz: {question: 'Pourquoi les fondations sont-elles plus larges que le mur ?', choix: [
        {t: 'Pour répartir le poids sur plus de sol', ok: 1}, {t: 'Pour que le mur soit plus joli', aide: 'On ne les voit même pas : elles sont cachées sous la terre ! Pense plutôt au poids du mur.'}, {t: 'Pour que le mur soit plus léger', aide: 'Le mur garde le même poids. Mais si ce poids appuie sur une plus grande surface, il écrase moins le sol.'}], bravo: 'Exactement ! C’est comme les raquettes dans la neige : le poids s’étale, donc on s’enfonce moins.'}},
    {id: 'levier', titre: 'Le levier', image: 'levier', fait: 'Avec un levier, plus le bras où l’on appuie est long par rapport à l’autre, moins il faut forcer. En échange, la charge monte moins haut que la main ne descend.',
      quiz: {question: 'Où faut-il mettre l’appui pour soulever un gros rocher en forçant le moins possible ?', choix: [
        {t: 'Tout près du rocher', ok: 1}, {t: 'Au milieu de la poutre', aide: 'Au milieu, les deux bras sont égaux : il faudrait appuyer avec autant de force que le poids du rocher.'}, {t: 'Tout près de mes mains', aide: 'Alors ton bras de levier serait tout petit : il faudrait forcer beaucoup plus que le poids du rocher !'}], bravo: 'Oui ! Le bras du côté de tes mains est alors très long.'}},
    {id: 'rampe', titre: 'La rampe', image: 'rampe', fait: 'La rampe est un plan incliné. Plus elle est longue, plus sa pente est douce : on pousse moins fort, mais sur un plus long chemin.',
      quiz: {question: 'Une route de montagne monte en faisant des lacets. À quoi servent-ils ?', choix: [
        {t: 'À rendre la pente plus douce', ok: 1}, {t: 'À raccourcir le chemin', aide: 'Au contraire, les lacets allongent la route ! Mais chaque mètre monte moins.'}, {t: 'À aller plus vite', aide: 'Dans les virages, on ralentit. Pense à la rampe : plus elle est longue, plus la pente est douce.'}], bravo: 'Bravo ! Les lacets sont une très longue rampe enroulée sur la montagne.'}},
    {id: 'roue', titre: 'La roue', image: 'brouette', fait: 'Une charge qu’on traîne frotte par terre. Sur des roues, elle roule et il faut bien moins forcer. Dans une brouette, plus la charge est près de la roue, moins elle pèse dans les bras.',
      quiz: {question: 'Où mettre les briques dans la brouette pour moins se fatiguer les bras ?', choix: [
        {t: 'Tout près de la roue', ok: 1}, {t: 'Tout près des poignées', aide: 'Près des poignées, ce sont tes bras qui portent presque tout. Il vaut mieux que ce soit la roue !'}, {t: 'C’est pareil partout', aide: 'Souviens-toi de la jauge : quand les briques avançaient vers la roue, l’effort baissait.'}], bravo: 'Oui ! C’est alors la roue qui porte presque tout le poids.'}},
    {id: 'aplomb', titre: 'Droit et plat', image: 'niveau', fait: 'Le fil à plomb montre la verticale, car son poids est attiré vers le bas. Dans un niveau, la bulle va toujours vers le côté le plus haut.',
      quiz: {question: 'Dans le niveau, la bulle est partie à gauche. Quel côté de la poutre est trop bas ?', choix: [
        {t: 'Le côté droit', ok: 1}, {t: 'Le côté gauche', aide: 'La bulle est de l’air : elle monte ! Si elle est à gauche, c’est que la gauche est plus haute. Et donc, le côté trop bas…'}, {t: 'Aucun : la poutre est bien horizontale', aide: 'Quand la poutre est horizontale, la bulle reste au milieu, entre les deux traits.'}], bravo: 'Bien vu ! La bulle monte à gauche, donc la droite est trop basse.'}},
    {id: 'poulie', titre: 'La poulie', image: 'poulie', fait: 'Avec un moufle à deux brins, on tire deux fois moins fort, mais il faut tirer deux fois plus de corde.',
      quiz: {question: 'Avec quatre brins, on veut monter une charge de 3 mètres. Combien de corde faut-il tirer ?', choix: [
        {t: '12 mètres', ok: 1}, {t: '3 mètres', aide: 'Ça, c’est avec un seul brin. Avec quatre brins, chacun des quatre doit raccourcir de 3 mètres.'}, {t: '7 mètres', aide: 'Il ne faut pas ajouter 3 et 4 : il faut compter quatre fois 3 mètres.'}], bravo: 'Exact ! 4 fois 3 mètres, cela fait 12 mètres. En échange, on tire quatre fois moins fort.'}},
    {id: 'contrepoids', titre: 'Le contrepoids', image: 'grue', fait: 'Plus la charge est lourde et loin du mât, plus elle fait basculer la grue. Le contrepoids, placé de l’autre côté, aide à l’équilibrer.',
      quiz: {question: 'La grue porte une charge et commence à pencher en avant. Que doit faire le grutier ?', choix: [
        {t: 'Rapprocher la charge du mât', ok: 1}, {t: 'Éloigner la charge du mât', aide: 'Plus loin, la charge ferait encore plus basculer la grue ! C’est comme sur une balançoire à bascule.'}, {t: 'Retirer du contrepoids', aide: 'Le contrepoids retient la grue en arrière. Sans lui, elle basculerait encore plus vite.'}], bravo: 'Oui ! Plus près du mât, la même charge fait moins basculer la grue.'}},
    {id: 'grue', titre: 'Grutier !', image: 'clocher', fait: 'Le grutier a trois commandes : la flèche tourne, le chariot avance ou recule, le crochet monte ou descend. Et il attend que la charge ne se balance plus avant de la poser.',
      quiz: {question: 'Dans quel ordre a-t-on construit l’école ?', choix: [
        {t: 'Fondations, murs, charpente, toit', ok: 1}, {t: 'Murs, fondations, toit, charpente', aide: 'Les murs s’appuient sur les fondations : elles doivent donc être là avant eux. Et la charpente porte le toit.'}, {t: 'Fondations, charpente, murs, toit', aide: 'La charpente repose sur les murs : il faut donc les monter avant elle.'}], bravo: 'Parfait ! Chaque partie repose sur celle d’en dessous.'}}
  ],
  9: M9      // l'atelier des machines : donnees9.js
};
