// Le labo des petits savants : les expériences. Pour chaque essai : la question (q), les prévisions possibles (choix : [réponse, mot, pictogramme]),
// le geste à faire (faire), les réglages de la simulation (o) et l'explication (pourquoi). La simulation dit ce qui se passe vraiment :
// une prévision fausse n'est jamais comptée comme une faute.
// libre : les essais (tous, ou les n premiers) sont joués dans un ordre tiré au sort ; ou : [essai, essai…] = un essai tiré au sort parmi plusieurs ;
// o.cache 'hasard' : la boîte qui cache l'aimant est tirée au sort. Chaque question doit donc se comprendre seule.
(function () {
'use strict';
var FC = [['flotte', 'Ça flotte', 'flotte'], ['coule', 'Ça coule', 'coule']];
var ON = [['oui', 'Oui', 'oui'], ['non', 'Non', 'non']];
var MP = [['melange', 'Ça reste mélangé', 'melange'], ['pas', 'Ça se sépare', 'pas']];
var CF = [['chaud', 'Chaud', 'chaud'], ['froid', 'Froid', 'froid']];
var SLG = [['solide', 'Solide', 'solide'], ['liquide', 'Liquide', 'liquide'], ['gaz', 'Gaz', 'gaz']];
var AR = [['attire', 'Ils s’attirent', 'attire'], ['repousse', 'Ils se repoussent', 'repousse']];
var POSE = 'Prends l’objet et lâche-le dans l’eau.', AIM = 'Approche l’aimant tout près.', VERSE = 'Verse dans le verre, puis tourne avec la cuillère.';

window.EXPERIENCES = {
  4: [
    { id: 'flotte1', titre: 'Ça flotte ou ça coule ?', icone: 'flotte', sim: 'bassin', libre: 1, carnet: 'La pomme flotte. Le caillou coule. Pour le savoir, on essaie !', essais: [
      { o: { objet: 'pomme' }, q: 'La pomme : elle flotte ou elle coule ?', choix: FC, faire: POSE, pourquoi: 'La pomme flotte ! Dedans, il y a plein de toutes petites poches d’air.' },
      { o: { objet: 'caillou' }, q: 'Le caillou : il flotte ou il coule ?', choix: FC, faire: POSE, pourquoi: 'Le caillou coule tout au fond. Il est lourd pour sa taille.' },
      { ou: [
        { o: { objet: 'bouchon' }, q: 'Le bouchon en liège : il flotte ou il coule ?', choix: FC, faire: POSE, pourquoi: 'Le bouchon flotte. Le liège est très léger pour sa taille.' },
        { o: { objet: 'balle' }, q: 'La balle : elle flotte ou elle coule ?', choix: FC, faire: POSE, pourquoi: 'La balle flotte tout en haut. Elle est pleine d’air : elle est très légère pour sa taille.' }] }] },
    { id: 'aimant1', titre: 'Que fait l’aimant ?', icone: 'aimant', sim: 'aimant', libre: 1, carnet: 'L’aimant attire le fer. Il n’attire pas le bois.', essais: [
      { o: { objet: 'clou' }, q: 'L’aimant va-t-il attirer le clou ?', choix: ON, faire: AIM, pourquoi: 'Clac ! L’aimant attire le clou, parce que le clou est en fer.' },
      { o: { objet: 'crayon' }, q: 'L’aimant va-t-il attirer le crayon en bois ?', choix: ON, faire: AIM, pourquoi: 'Rien ne bouge. L’aimant n’attire pas le bois.' },
      { o: { objet: 'trombone' }, q: 'L’aimant va-t-il attirer le trombone ?', choix: ON, faire: AIM, pourquoi: 'Clac ! Le trombone est en acier. Dans l’acier, il y a du fer. Et on ne met jamais un aimant ou un trombone dans la bouche !' }] },
    { id: 'glace4', titre: 'La glace et l’eau', icone: 'glacon', sim: 'meteo', libre: 1, carnet: 'Au chaud, la glace devient de l’eau. Au grand froid, l’eau devient de la glace.', essais: [
      { o: { mode: 'glacon' }, q: 'Le glaçon au soleil : va-t-il fondre ou rester pareil ?', choix: [['fond', 'Il fond', 'fond'], ['pareil', 'Il reste pareil', 'pareil']], faire: 'Pousse le nuage pour que le soleil chauffe le glaçon.', pourquoi: 'Le soleil chauffe le glaçon. La glace fond : elle devient de l’eau. Dehors, on ne regarde jamais le Soleil en face !' },
      { o: { mode: 'gel' }, q: 'L’eau dans le congélateur : va-t-elle devenir de la glace, ou rester de l’eau ?', choix: [['gele', 'De la glace', 'gele'], ['eau', 'Toujours de l’eau', 'eau']], faire: 'Mets le verre d’eau dans le congélateur.', pourquoi: 'Il fait très froid dans le congélateur. L’eau gèle : elle devient de la glace, toute dure.' }] },
    { id: 'lourd', titre: 'Lourd ou léger ?', icone: 'balance', sim: 'balance', libre: 2, carnet: 'Sur la balance, le côté le plus lourd descend. Le plus gros n’est pas toujours le plus lourd.', essais: [
      { o: { a: 'caillou', b: 'plume' }, q: 'Le caillou ou la plume : lequel est le plus lourd ?', choix: [['caillou', 'Le caillou', 'caillou'], ['plume', 'La plume', 'plume']], faire: 'Pose-les sur la balance, un de chaque côté.', pourquoi: 'Le caillou est le plus lourd : son côté descend.' },
      { o: { a: 'fraise', b: 'pasteque' }, q: 'La fraise ou la pastèque : laquelle est la plus lourde ?', choix: [['fraise', 'La fraise', 'fraise'], ['pasteque', 'La pastèque', 'pasteque']], faire: 'Pose-les sur la balance, un de chaque côté.', pourquoi: 'La pastèque est bien plus lourde que la petite fraise.' },
      { o: { a: 'ballon', b: 'petanque' }, q: 'Le gros ballon ou la petite boule en métal : lequel est le plus lourd ?', choix: [['ballon', 'Le ballon', 'ballon'], ['petanque', 'La boule', 'petanque']], faire: 'Pose-les sur la balance, un de chaque côté.', pourquoi: 'La petite boule en métal est plus lourde que le gros ballon plein d’air. Le plus gros n’est pas toujours le plus lourd !' }] },
    { id: 'melange1', titre: 'Ça se mélange ?', icone: 'melange', sim: 'melange', libre: 1, carnet: 'Le sucre se dissout dans l’eau. Le sable retombe au fond, et l’huile remonte.', essais: [
      { o: { produit: 'sucre' }, q: 'Le sucre dans l’eau : quand on a fini de tourner, ça reste mélangé ou ça se sépare ?', choix: MP, faire: VERSE, pourquoi: 'On ne voit plus le sucre, mais il est toujours là : l’eau est sucrée. Le sucre s’est dissous.' },
      { o: { produit: 'sable' }, q: 'Le sable dans l’eau : quand on a fini de tourner, ça reste mélangé ou ça se sépare ?', choix: MP, faire: VERSE, pourquoi: 'Le sable tourne un moment, puis il retombe au fond du verre.' },
      { o: { produit: 'huile' }, q: 'L’huile dans l’eau : quand on a fini de tourner, ça reste mélangé ou ça se sépare ?', choix: MP, faire: VERSE, pourquoi: 'L’huile ne se mélange pas à l’eau : elle remonte et flotte dessus.' }] },
    { id: 'chaud', titre: 'Chaud ou froid ?', icone: 'thermo', sim: 'toucher', libre: 1, carnet: 'Le thermomètre monte quand c’est chaud. Il descend quand c’est froid.', essais: [
      { o: { objet: 'soupe' }, q: 'La soupe qui fume : chaud ou froid ?', choix: CF, faire: 'Pose le thermomètre sur la soupe.', pourquoi: 'La soupe est chaude : le rouge monte dans le thermomètre. Attention, ça brûle : c’est un adulte qui la sert.' },
      { o: { objet: 'neige' }, q: 'Le bonhomme de neige : chaud ou froid ?', choix: CF, faire: 'Pose le thermomètre sur le bonhomme de neige.', pourquoi: 'La neige est froide : le thermomètre descend tout en bas.' },
      { o: { objet: 'chocolat' }, q: 'Le chocolat qui fume : chaud ou froid ?', choix: CF, faire: 'Pose le thermomètre sur la tasse.', pourquoi: 'Le chocolat est chaud, il peut brûler. On attend qu’un adulte dise : « C’est bon ! »' },
      { o: { objet: 'glace' }, q: 'La glace à l’eau : chaud ou froid ?', choix: CF, faire: 'Pose le thermomètre sur la glace.', pourquoi: 'La glace à l’eau est froide. C’est de l’eau gelée.' }] },
    { id: 'flotte2', titre: 'Gros ou petit, dans l’eau', icone: 'buche', sim: 'bassin', libre: 1, carnet: 'La grosse bûche flotte, la petite bille coule. Ce qui compte, c’est en quoi l’objet est fait.', essais: [
      { o: { objet: 'buche' }, q: 'La grosse bûche : elle flotte ou elle coule ?', choix: FC, faire: POSE, pourquoi: 'La grosse bûche flotte ! Presque tous les bois sont légers pour leur taille : ils flottent, même en gros morceau.' },
      { o: { objet: 'bille' }, q: 'La toute petite bille en verre : elle flotte ou elle coule ?', choix: FC, faire: POSE, pourquoi: 'La petite bille coule. Le verre est lourd pour sa taille, même en petit morceau. Une bille ne va jamais dans la bouche !' },
      { o: { objet: 'glacon' }, q: 'Le glaçon : il flotte ou il coule ?', choix: FC, faire: POSE, pourquoi: 'Le glaçon flotte ! Pour la même taille, la glace est un peu plus légère que l’eau.' },
      { o: { objet: 'cle' }, q: 'La clé en métal : elle flotte ou elle coule ?', choix: FC, faire: POSE, pourquoi: 'La clé coule au fond. Le métal est lourd pour sa taille.' }] },
    { id: 'aimant2', titre: 'L’aimant, encore plus fort', icone: 'trombone', sim: 'aimant', libre: 3, carnet: 'L’aimant n’attire pas tous les métaux. Il attire même à travers le verre et l’eau.', essais: [
      { o: { objet: 'alu' }, q: 'La boule de papier d’aluminium : l’aimant va-t-il l’attirer ?', choix: ON, faire: AIM, pourquoi: 'L’aluminium est un métal, mais l’aimant ne l’attire pas.' },
      { o: { objet: 'ciseaux' }, q: 'Les ciseaux : l’aimant va-t-il les attirer ?', choix: ON, faire: AIM, pourquoi: 'Clac ! Les lames des ciseaux sont en acier. L’aimant les attire.' },
      { o: { objet: 'gomme' }, q: 'La gomme : l’aimant va-t-il l’attirer ?', choix: ON, faire: AIM, pourquoi: 'La gomme ne bouge pas. L’aimant ne l’attire pas.' },
      { o: { objet: 'trombone', eau: 1 }, q: 'Le trombone est au fond de l’eau. L’aimant peut-il l’attirer à travers le verre ?', choix: ON, faire: 'Approche l’aimant du verre, sur le côté.', pourquoi: 'Oui ! L’aimant attire le trombone même à travers le verre et l’eau.' }] },
    { id: 'limaille4', titre: 'La poudre de fer', icone: 'limaille', sim: 'limaille', carnet: 'La poudre de fer dessine des lignes autour de l’aimant. Elle se serre aux deux bouts.', essais: [
      { o: { forme: 'barre' }, q: 'On saupoudre de la poudre de fer sur l’aimant. Où va-t-elle se serrer le plus : aux deux bouts, ou partout pareil ?', choix: [['bouts', 'Aux deux bouts', 'bouts'], ['partout', 'Partout pareil', 'partout']], faire: 'Promène la salière partout au-dessus de la vitre.', pourquoi: 'La poudre de fer se serre aux deux bouts de l’aimant : c’est là qu’il attire le plus fort. Regarde les jolies lignes !' },
      { o: { forme: 'u' }, q: 'Et avec l’aimant en forme de U : la poudre se serre-t-elle aux deux bouts, ou partout pareil ?', choix: [['bouts', 'Aux deux bouts', 'bouts'], ['partout', 'Partout pareil', 'partout']], faire: 'Promène la salière partout au-dessus de la vitre.', pourquoi: 'Encore aux deux bouts ! Les lignes font un pont entre les deux bouts de l’aimant. En vrai, la poudre de fer, c’est avec un adulte.' }] },
    { id: 'flaque', titre: 'La flaque au soleil', icone: 'part', sim: 'meteo', carnet: 'Au soleil, l’eau de la flaque s’évapore : elle part dans l’air.', essais: [
      { o: { mode: 'flaque' }, q: 'La flaque d’eau au soleil : va-t-elle s’en aller, ou rester là ?', choix: [['part', 'Elle s’en va', 'part'], ['reste', 'Elle reste', 'reste']], faire: 'Pousse le nuage pour que le soleil chauffe la flaque.', pourquoi: 'Le soleil chauffe la flaque. L’eau s’en va dans l’air, en morceaux si petits qu’on ne les voit pas. On dit qu’elle s’évapore.' }] },
    { id: 'melange2', titre: 'Encore des mélanges', icone: 'cuillere', sim: 'melange', libre: 1, carnet: 'Le sirop et le sel se mélangent à l’eau. Les petits cailloux restent au fond.', essais: [
      { o: { produit: 'sirop' }, q: 'Le sirop dans l’eau : quand on a fini de tourner, ça reste mélangé ou ça se sépare ?', choix: MP, faire: VERSE, pourquoi: 'Le sirop se mélange : toute l’eau devient rose et sucrée. On goûte un mélange seulement si un adulte est d’accord.' },
      { o: { produit: 'sel' }, q: 'Le sel dans l’eau : quand on a fini de tourner, ça reste mélangé ou ça se sépare ?', choix: MP, faire: VERSE, pourquoi: 'On ne voit plus le sel, mais il est toujours là : l’eau est salée.' },
      { o: { produit: 'gravier' }, q: 'Les petits cailloux dans l’eau : quand on a fini de tourner, ça reste mélangé ou ça se sépare ?', choix: MP, faire: VERSE, pourquoi: 'Les petits cailloux se séparent de l’eau : ils restent au fond.' }] }
  ],

  7: [
    { id: 'etats', titre: 'Solide ou liquide ?', icone: 'solide', sim: 'bocal', libre: 1, carnet: 'Un solide garde sa forme. Un liquide prend la forme du récipient, et sa surface au repos est plane et horizontale.',
      essais: [
        { o: { type: 'glacon' }, q: 'Le bloc de glace : solide, liquide ou gaz ?', choix: SLG, faire: 'Penche le bocal d’un côté, puis de l’autre, et observe.', pourquoi: 'Le bloc de glace glisse, mais il garde sa forme : c’est un solide.' },
        { o: { type: 'eau' }, q: 'L’eau : solide, liquide ou gaz ?', choix: SLG, faire: 'Penche le bocal d’un côté, puis de l’autre, et observe la surface.', pourquoi: 'L’eau n’a pas de forme à elle : elle prend celle du bocal, et sa surface reste horizontale. C’est un liquide.' },
        { o: { type: 'sable' }, q: 'Le sable, qui coule entre les doigts : solide, liquide ou gaz ?', choix: SLG, faire: 'Penche le bocal d’un côté, puis de l’autre, et observe la surface.', pourquoi: 'Le sable se verse, mais sa surface reste en pente, en tas : elle ne redevient pas horizontale. Chaque grain est un petit solide qui garde sa forme.' }],
      conclusion: { q: 'Comment reconnaître un liquide ?', choix: [
        ['Au repos, sa surface est plane et horizontale.', 1],
        ['On peut le verser.', 0, 'On peut aussi verser du sable ou du sucre, qui sont des solides en grains.'],
        ['Il est transparent.', 0, 'Le lait et le sirop sont des liquides, et on ne voit pas à travers.']] } },
    { id: 'gaz', titre: 'L’air, un gaz', icone: 'seringue', sim: 'seringue', carnet: 'L’air est de la matière à l’état de gaz. Un gaz peut être comprimé ; un liquide, presque pas.',
      essais: [
        { o: { type: 'air' }, q: 'La seringue est pleine d’air et son bout est bouché. Peut-on enfoncer le piston ?', choix: [['oui', 'Oui', null], ['non', 'Non', null]], faire: 'Pousse le piston vers le bouchon, puis lâche-le.', pourquoi: 'Oui : l’air se laisse serrer dans moins de place. On dit qu’un gaz est compressible. Quand tu lâches, l’air repousse le piston.' },
        { o: { type: 'eau' }, q: 'Cette fois, la seringue est pleine d’eau. Peut-on enfoncer le piston ?', choix: [['oui', 'Oui', null], ['non', 'Non', null]], faire: 'Pousse le piston de toutes tes forces, puis lâche-le.', pourquoi: 'Non : le piston est bloqué. Un liquide comme l’eau ne se laisse presque pas comprimer.' }],
      conclusion: { q: 'Quelle différence entre l’air et l’eau ?', choix: [
        ['L’air, un gaz, peut être comprimé ; l’eau, un liquide, presque pas.', 1],
        ['L’air n’est pas de la matière.', 0, 'L’air est bien de la matière : il occupe de la place (il a bloqué le piston à la fin) et il a même une masse.'],
        ['L’eau se comprime plus facilement que l’air.', 0, 'Souviens-toi de la seringue pleine d’eau : le piston était bloqué.']] } },
    { id: 'fusion', titre: 'La glace fond', icone: 'glacon', sim: 'thermo', carnet: 'Fusion : à 0 °C, la glace (solide) devient de l’eau (liquide). La température reste à 0 °C tant qu’il reste de la glace à fondre.',
      essais: [
        { o: { T0: -10, glace: 1, but: 'fondre' }, q: 'Ces glaçons sortent du congélateur. À quelle température la glace commence-t-elle à fondre ?', choix: [['-10', '−10 °C', null], ['0', '0 °C', null], ['20', '20 °C', null]], faire: 'Monte le feu et surveille le thermomètre jusqu’à ce que toute la glace ait fondu.', pourquoi: 'La glace commence à fondre à 0 °C. Ce passage du solide au liquide s’appelle la fusion.' },
        { o: { T0: -10, glace: 1, but: 'fondreFort' }, q: 'De nouveaux glaçons. Tu chauffes au maximum : pendant que la glace fond, la température…', choix: [['monte', 'monte vite', null], ['reste', 'reste à 0 °C', null]], faire: 'Mets le feu au maximum et regarde le graphique pendant que la glace fond.', pourquoi: 'Même à feu fort, le mélange d’eau et de glace reste à 0 °C : la chaleur sert à faire fondre la glace. Sur le graphique, la courbe fait un palier.' }],
      conclusion: { q: 'Que retiens-tu de la fusion de la glace ?', choix: [
        ['La glace fond à 0 °C, et la température reste à 0 °C jusqu’à ce que toute la glace ait fondu.', 1],
        ['Plus on chauffe fort, plus la température de fusion est élevée.', 0, 'Chauffer plus fort fait fondre plus vite, mais toujours à 0 °C.'],
        ['La glace ne fond qu’au-dessus de 20 °C.', 0, 'Regarde le thermomètre : la glace a fondu alors qu’il indiquait 0 °C.']] } },
    { id: 'ebullition', titre: 'L’eau bout', icone: 'bulles', sim: 'thermo', carnet: 'À 100 °C, l’eau bout : elle devient de la vapeur d’eau, un gaz invisible. La température reste à 100 °C pendant l’ébullition.',
      essais: [
        { o: { T0: 20, but: 'bouillir' }, q: 'À quelle température l’eau se met-elle à bouillir ?', choix: [['50', '50 °C', null], ['80', '80 °C', null], ['100', '100 °C', null]], faire: 'Monte le feu et attends les grosses bulles.', pourquoi: 'L’eau bout à 100 °C (au niveau de la mer). Les grosses bulles sont remplies de vapeur d’eau : de l’eau devenue un gaz. Attention : l’eau bouillante et la vapeur brûlent, seul un adulte s’en occupe.' },
        { o: { T0: 100, p0: 0.35, but: 'bouillirFort' }, q: 'L’eau bout déjà. Si tu chauffes encore plus fort, la température…', choix: [['monte', 'dépasse 100 °C', null], ['reste', 'reste à 100 °C', null]], faire: 'Mets le feu au maximum et regarde le thermomètre.', pourquoi: 'Elle reste à 100 °C. Chauffer plus fort fait seulement bouillir plus vite : le niveau baisse, car l’eau part dans l’air sous forme de vapeur.' }],
      conclusion: { q: 'La vapeur d’eau, c’est…', choix: [
        ['un gaz invisible. Le petit nuage blanc, lui, est fait de minuscules gouttes d’eau liquide.', 1],
        ['la fumée blanche qu’on voit au-dessus de la casserole.', 0, 'Ce nuage blanc n’est ni de la fumée ni un gaz : ce sont de minuscules gouttes d’eau, déjà redevenue liquide.'],
        ['de l’air très chaud.', 0, 'La vapeur n’est pas de l’air : c’est de l’eau, passée de l’état liquide à l’état de gaz.']] } },
    { id: 'gel', titre: 'L’eau gèle', icone: 'gele', sim: 'thermo', carnet: 'Solidification : à 0 °C, l’eau liquide devient de la glace. La glace prend plus de place que l’eau.',
      essais: [
        { o: { T0: 20, froid: 1, but: 'geler' }, q: 'À quelle température l’eau se change-t-elle en glace ?', choix: [['0', '0 °C', null], ['-10', '−10 °C', null], ['-18', '−18 °C', null]], faire: 'Monte le froid et surveille le thermomètre jusqu’à ce que toute l’eau soit gelée.', pourquoi: 'L’eau commence à geler à 0 °C : c’est la solidification. La température reste à 0 °C tant que toute l’eau n’est pas gelée.' },
        { o: { T0: 20, froid: 1, but: 'gelerPlace', repere: 1 }, q: 'Un trait rouge marque le niveau de l’eau. Une fois gelée, elle prendra…', choix: [['plus', 'plus de place', null], ['autant', 'autant de place', null], ['moins', 'moins de place', null]], faire: 'Monte le froid et compare le niveau de la glace avec le trait rouge.', pourquoi: 'La glace dépasse le trait : elle prend plus de place que l’eau liquide. C’est pour cela qu’une bouteille pleine d’eau peut éclater au congélateur : on n’y met jamais de bouteille en verre.' }],
      conclusion: { q: 'Que sais-tu de la fusion de la glace et de la solidification de l’eau ?', choix: [
        ['Elles se font toutes les deux à 0 °C.', 1],
        ['La glace fond à 0 °C, mais l’eau ne gèle qu’à −18 °C.', 0, '−18 °C, c’est la température d’un congélateur. Souviens-toi du thermomètre quand la glace est apparue : il était bien plus haut.'],
        ['L’eau gèle à 10 °C.', 0, 'À 10 °C, l’eau est encore liquide : c’est la température d’une cave fraîche.']] } },
    { id: 'buee', titre: 'La buée', icone: 'buee', sim: 'buee', libre: 1, carnet: 'Condensation : en se refroidissant, la vapeur d’eau (gaz) redevient de l’eau liquide. C’est ainsi que se forme la buée.',
      essais: [
        { o: { mode: 'assiette' }, q: 'Tu tiens une assiette froide au-dessus de l’eau qui bout. Dessous, il va se former…', choix: [['gouttes', 'des gouttes d’eau', null], ['glace', 'de la glace', null], ['rien', 'rien du tout', null]], faire: 'Tiens l’assiette froide juste au-dessus de la casserole.', pourquoi: 'La vapeur d’eau touche l’assiette froide, se refroidit et redevient liquide : des gouttes se forment. C’est la condensation. À faire seulement avec un adulte : la vapeur brûle.' },
        { o: { mode: 'verre' }, q: 'Tu sors un verre de jus très froid du réfrigérateur. Dans la cuisine, sur le verre, il va se former…', choix: [['buee', 'de la buée', null], ['rien', 'rien du tout', null]], faire: 'Sors le verre du réfrigérateur et pose-le sur la table.', pourquoi: 'De la buée ! L’air de la cuisine contient de la vapeur d’eau invisible. Au contact du verre froid, elle se condense en minuscules gouttes.' }],
      conclusion: { q: 'D’où vient l’eau de la buée sur le verre froid ?', choix: [
        ['De la vapeur d’eau contenue dans l’air.', 1],
        ['Du jus, qui traverse le verre.', 0, 'Le verre est étanche : le jus ne peut pas le traverser. Et la buée n’a pas le goût du jus !'],
        ['Du froid, qui se transforme en eau.', 0, 'Le froid n’est pas de la matière. Il ne peut pas se changer en eau : cette eau était déjà là, quelque part autour du verre.']] } },
    { id: 'poles', titre: 'Les deux pôles', icone: 'attire', sim: 'poles', libre: 3, carnet: 'Un aimant a deux pôles, nord et sud. Deux pôles différents s’attirent, deux pôles identiques se repoussent.',
      essais: [
        { o: { a: 'S', b: 'S' }, q: 'Le pôle nord (N) de ton aimant s’approche du pôle sud (S) du chariot. Ils vont…', choix: [['attire', 's’attirer', 'attire'], ['repousse', 'se repousser', 'repousse']], faire: 'Fais glisser ton aimant vers le chariot.', pourquoi: 'Clac ! Un pôle nord et un pôle sud s’attirent.' },
        { o: { a: 'S', b: 'N' }, q: 'Deux pôles nord (N) sont face à face. Ils vont…', choix: [['attire', 's’attirer', 'attire'], ['repousse', 'se repousser', 'repousse']], faire: 'Fais glisser ton aimant vers le chariot.', pourquoi: 'Deux pôles nord se repoussent : ton aimant pousse le chariot à distance.' },
        { o: { a: 'N', b: 'S' }, q: 'Deux pôles sud (S) sont face à face. Ils vont…', choix: [['attire', 's’attirer', 'attire'], ['repousse', 'se repousser', 'repousse']], faire: 'Fais glisser ton aimant vers le chariot.', pourquoi: 'Deux pôles sud se repoussent : le chariot recule sans que tu le touches.' },
        { o: { a: 'S', b: 'S', defi: 1 }, q: 'Défi : envoie le chariot dans le garage sans le toucher.', faire: 'Tu peux retourner ton aimant, puis le faire glisser.', pourquoi: 'Avec deux pôles identiques face à face, ton aimant pousse le chariot à distance.' }],
      conclusion: { q: 'Quelle est la règle des pôles ?', choix: [
        ['Deux pôles différents s’attirent, deux pôles identiques se repoussent.', 1],
        ['Deux aimants s’attirent toujours.', 0, 'Souviens-toi du chariot qui reculait : nord contre nord, ils se repoussent.'],
        ['Le nord attire le nord, le sud attire le sud.', 0, 'Nord contre nord, le chariot reculait. Et nord contre sud, que faisait-il ?']] } },
    { id: 'metaux', titre: 'Quels métaux ?', icone: 'clou', sim: 'aimant', libre: 1, carnet: 'L’aimant attire le fer et la plupart des aciers (et aussi le nickel et le cobalt), mais pas l’aluminium ni le cuivre.',
      essais: [
        { o: { objet: 'clou' }, q: 'Le clou en fer : attiré par l’aimant ?', choix: ON, faire: AIM, pourquoi: 'Le fer est attiré par l’aimant. Attention : on ne met jamais d’aimant dans la bouche, c’est très dangereux si on l’avale.' },
        { o: { objet: 'canette' }, q: 'La canette en aluminium : attirée par l’aimant ?', choix: ON, faire: AIM, pourquoi: 'L’aluminium est un métal, mais il n’est pas attiré par l’aimant.' },
        { o: { objet: 'cuivre' }, q: 'Le fil de cuivre : attiré par l’aimant ?', choix: ON, faire: AIM, pourquoi: 'Le cuivre est un métal, lui aussi, mais il n’est pas attiré par l’aimant.' },
        { o: { objet: 'ciseaux' }, q: 'Les ciseaux, aux lames en acier : attirés par l’aimant ?', choix: ON, faire: AIM, pourquoi: 'L’acier est fait surtout de fer : les lames sont attirées.' }],
      conclusion: { q: 'Quels objets un aimant attire-t-il ?', choix: [
        ['Surtout ceux en fer ou en acier (et aussi en nickel ou en cobalt).', 1],
        ['Tous les objets en métal.', 0, 'La canette en aluminium et le fil de cuivre sont en métal, et ils n’ont pas bougé.'],
        ['Tous les objets gris et brillants.', 0, 'La canette est grise et brillante, mais l’aimant ne l’attire pas : ce qui compte, c’est la matière.']] } },
    { id: 'lignes', titre: 'Les lignes de l’aimant', icone: 'limaille', sim: 'limaille', carnet: 'La limaille de fer rend visible le champ magnétique de l’aimant. Il est le plus fort près des pôles.',
      essais: [
        { o: { forme: 'barre' }, q: 'On saupoudre de la limaille de fer au-dessus d’un aimant. Où s’accumule-t-elle le plus ?', choix: [['bouts', 'Aux deux pôles', 'bouts'], ['milieu', 'Au milieu', null], ['partout', 'Partout pareil', 'partout']], faire: 'Promène la salière partout au-dessus de la vitre.', pourquoi: 'La limaille s’accumule près des deux pôles : c’est là que l’aimant agit le plus fort. Chaque grain de fer s’aligne et dessine les lignes du champ magnétique.' },
        { o: { forme: 'ns' }, q: 'Deux aimants, pôle nord face au pôle sud. Entre eux, les lignes vont…', choix: [['relient', 'relier les deux aimants', null], ['ecartent', 's’écarter sans se rejoindre', null]], faire: 'Saupoudre partout, surtout entre les deux aimants.', pourquoi: 'Entre deux pôles différents, les lignes passent d’un aimant à l’autre : ces deux pôles s’attirent.' },
        { o: { forme: 'nn' }, q: 'Cette fois, deux pôles nord sont face à face. Entre eux, les lignes vont…', choix: [['relient', 'relier les deux aimants', null], ['ecartent', 's’écarter sans se rejoindre', null]], faire: 'Saupoudre partout, surtout entre les deux aimants.', pourquoi: 'Entre deux pôles identiques, les lignes se courbent et s’écartent : aucune ne relie les deux pôles. Ils se repoussent.' }],
      conclusion: { q: 'Que montre la limaille de fer ?', choix: [
        ['Le champ magnétique, invisible, tout autour de l’aimant.', 1],
        ['Des fissures dans l’aimant.', 0, 'L’aimant est intact. La limaille est posée sur la vitre, au-dessus de lui.'],
        ['De l’électricité qui sort de l’aimant.', 0, 'Aucun courant ne sort de l’aimant : il n’y a ni pile ni fil, et pourtant la limaille s’aligne.']] } },
    { id: 'boussole', titre: 'La boussole', icone: 'boussole', sim: 'boussole', carnet: 'L’aiguille d’une boussole est un petit aimant : elle indique à peu près le nord, sauf si un aimant proche la dévie.',
      essais: [
        { o: { mode: 'tourne' }, q: 'Tu fais tourner le boîtier de la boussole. L’aiguille…', choix: [['boite', 'tourne avec le boîtier', null], ['nord', 'montre toujours la même direction', null]], faire: 'Fais tourner le boîtier avec ton doigt, presque un tour complet.', pourquoi: 'La pointe rouge revient toujours vers le nord. L’aiguille est un petit aimant léger, qui s’aligne sur le champ magnétique de la Terre.' },
        { o: { mode: 'cache', cache: 'hasard' }, q: 'Un aimant est caché sous une des trois boîtes. Quand la boussole s’en approchera, son aiguille…', choix: [['nord', 'restera vers le nord', null], ['trouve', 'sera déviée par l’aimant', null]], faire: 'Promène la boussole devant les boîtes, puis touche celle qui cache l’aimant.', pourquoi: 'L’aiguille a quitté le nord pour se tourner vers l’aimant caché : de près, l’aimant agit plus fort sur elle que la Terre.' },
        { o: { mode: 'cache', cache: 'hasard' }, q: 'L’aimant a changé de cachette. Retrouve-le avec la boussole !', faire: 'Promène la boussole devant les boîtes, puis touche celle qui cache l’aimant.', pourquoi: 'Trouvé ! La pointe rouge de l’aiguille est attirée par le pôle sud de l’aimant caché.' }],
      conclusion: { q: 'Pourquoi l’aiguille d’une boussole indique-t-elle le nord ?', choix: [
        ['C’est un petit aimant, qui s’aligne sur le champ magnétique de la Terre.', 1],
        ['Elle est attirée par le froid du pôle Nord.', 0, 'Le froid n’attire pas l’aiguille : une boussole marche aussi bien dans un désert brûlant.'],
        ['Elle suit le Soleil.', 0, 'Une boussole marche aussi la nuit et dans une pièce sans fenêtre.']] } },
    { id: 'matiere', titre: 'Flotter selon la matière', icone: 'cbois', sim: 'bassin', libre: 1, carnet: 'À volume égal, les matières plus légères que l’eau flottent (liège, bois, glace) et les plus lourdes coulent (fer, pâte à modeler).',
      essais: [
        { o: { objet: 'cliege' }, q: 'Tous ces cubes ont la même taille. Le cube en liège…', choix: FC, faire: POSE, pourquoi: 'Le liège flotte très haut sur l’eau : à volume égal, il est bien plus léger que l’eau.' },
        { o: { objet: 'cfer' }, q: 'Tous ces cubes ont la même taille. Le cube en fer…', choix: FC, faire: POSE, pourquoi: 'Le fer coule : à volume égal, il est près de 8 fois plus lourd que l’eau.' },
        { o: { objet: 'cbois' }, q: 'Tous ces cubes ont la même taille. Le cube en bois…', choix: FC, faire: POSE, pourquoi: 'Le bois flotte, bien enfoncé dans l’eau : à volume égal, il est un peu plus léger que l’eau.' },
        { o: { objet: 'cglace' }, q: 'Tous ces cubes ont la même taille. Le cube de glace…', choix: FC, faire: POSE, pourquoi: 'La glace flotte, presque entièrement sous l’eau : seul un petit bout dépasse, comme pour un iceberg.' },
        { o: { objet: 'cpate' }, q: 'Tous ces cubes ont la même taille. Le cube en pâte à modeler…', choix: FC, faire: POSE, pourquoi: 'La pâte à modeler coule : à volume égal, elle est plus lourde que l’eau.' }],
      conclusion: { q: 'Un objet plein flotte sur l’eau si…', choix: [
        ['sa matière est plus légère que l’eau, à volume égal.', 1],
        ['il est petit.', 0, 'Tous les cubes avaient la même taille, et certains ont coulé. Une grosse bûche flotte, une petite bille coule.'],
        ['il n’est pas en métal.', 0, 'La pâte à modeler n’est pas un métal, et elle a coulé.']] } },
    { id: 'bateau', titre: 'Le bateau en pâte à modeler', icone: 'bateau', sim: 'bateau', carnet: 'Flotter dépend aussi de la forme : la pâte à modeler coule en boule, mais flotte en coque creuse.',
      essais: [
        { sim: 'bassin', o: { objet: 'boulepate' }, q: 'Une boule de pâte à modeler, dans l’eau…', choix: FC, faire: POSE, pourquoi: 'La boule coule : la pâte à modeler est plus lourde que l’eau, à volume égal.' },
        { o: { mode: 'modele' }, q: 'Avec la même boule, tu modèles une coque creuse. Dans l’eau, elle va…', choix: [['coule', 'couler', 'coule'], ['flotte', 'flotter', 'flotte']], faire: 'Appuie plusieurs fois sur la boule pour la creuser, puis pose-la sur l’eau.', pourquoi: 'Elle flotte ! C’est la même pâte, avec la même masse, mais la coque creuse occupe bien plus de place dans l’eau : l’eau la pousse assez fort vers le haut pour la porter.' },
        { o: { mode: 'charge' }, q: 'Défi : charge le bateau de billes, une par une. Combien peut-il en porter ?', faire: 'Touche le tas de billes, ou fais glisser une bille jusqu’au bateau.', pourquoi: 'Ton bateau a porté 5 billes. À chaque bille, il s’enfonce un peu plus ; quand son bord passe sous l’eau, l’eau entre et il coule.' }],
      conclusion: { q: 'Pourquoi le bateau en pâte à modeler flotte-t-il ?', choix: [
        ['Sa forme creuse déplace beaucoup d’eau : coque et air ensemble sont plus légers que l’eau, à volume égal.', 1],
        ['En changeant de forme, la pâte est devenue plus légère.', 0, 'Rien n’a été enlevé : la pâte a exactement la même masse en boule et en coque.'],
        ['Tout ce qui a la forme d’un bateau flotte.', 0, 'Trop chargé, ton bateau a coulé : il faut que l’ensemble reste plus léger que l’eau, à volume égal.']] } },
    { id: 'sel', titre: 'Où est passé le sel ?', icone: 'sel', sim: 'melange', carnet: 'Le sel dissous n’a pas disparu : la masse se conserve, et on le récupère en faisant évaporer l’eau.',
      essais: [
        { o: { produit: 'sel', balance: 1 }, q: 'Tu verses 20 g de sel dans 200 g d’eau et tu remues. Quand on ne voit plus le sel, la balance affiche…', choix: [['200', '200 g', null], ['melange', '220 g', null], ['moins', 'moins de 200 g', null]], faire: 'Verse le sel, remue avec la cuillère et surveille la balance.', pourquoi: 'La balance affiche 220 g. On ne voit plus le sel, mais il est là, dissous dans l’eau : 200 g + 20 g = 220 g. La masse se conserve.' },
        { sim: 'thermo', o: { T0: 20, but: 'evap', assiette: 1 }, q: 'Tu chauffes l’eau salée jusqu’à ce que toute l’eau soit partie. Dans la coupelle, il reste…', choix: [['rien', 'rien du tout', null], ['sel', 'du sel', 'sel'], ['eau', 'de l’eau douce', null]], faire: 'Monte le feu et attends que toute l’eau se soit évaporée.', pourquoi: 'L’eau est partie en vapeur, mais pas le sel : il reste en cristaux blancs. (Le feu, c’est avec un adulte.) Dans les marais salants, le soleil et le vent font ce travail.' }],
      conclusion: { q: 'Dissoudre du sel dans l’eau, c’est…', choix: [
        ['le mélanger si finement qu’on ne le voit plus, alors qu’il est toujours là.', 1],
        ['le faire disparaître pour de bon.', 0, 'La balance affichait 220 g, et le sel est revenu quand l’eau s’est évaporée.'],
        ['le faire fondre.', 0, 'Fondre, c’est passer du solide au liquide en chauffant, comme la glace. Dans l’eau, le sel ne fond pas : il se dissout.']] } },
    { id: 'filtre', titre: 'L’eau boueuse', icone: 'filtre', sim: 'filtre', carnet: 'Filtrer retient les morceaux solides, pas ce qui est dissous. Une eau claire n’est pas forcément potable.',
      essais: [
        { o: { filtre: 'passoire' }, q: 'Tu verses l’eau boueuse dans une passoire. L’eau qui passe sera…', choix: [['claire', 'claire', null], ['marron', 'encore marron', null]], faire: 'Amène la cruche au-dessus de l’entonnoir pour verser.', pourquoi: 'La passoire retient les feuilles, mais ses trous laissent passer le sable et la boue : l’eau est encore marron.' },
        { o: { filtre: 'papier' }, q: 'Avec un filtre en papier, l’eau sera…', choix: [['claire', 'bien plus claire', null], ['marron', 'toujours aussi marron', null]], faire: 'Amène la cruche au-dessus de l’entonnoir pour verser.', pourquoi: 'Les trous du papier sont minuscules : ils retiennent les feuilles, le sable et presque toute la boue. L’eau est bien plus claire. Attention : claire ne veut pas dire bonne à boire !' },
        { o: { filtre: 'papier', sale: 1 }, q: 'De l’eau salée dans le filtre en papier. Le sel dissous…', choix: [['reste', 'reste dans le filtre', null], ['passe', 'passe avec l’eau', null]], faire: 'Verse l’eau salée, puis regarde sécher une goutte de l’eau filtrée.', pourquoi: 'Le sel dissous traverse le filtre avec l’eau : la goutte qui sèche laisse du sel. Pour le récupérer, il faut faire évaporer l’eau.' }],
      conclusion: { q: 'Que retient un filtre ?', choix: [
        ['Les morceaux solides plus gros que ses trous, mais pas ce qui est dissous.', 1],
        ['Tout ce qui salit l’eau, même les microbes.', 0, 'Les microbes sont bien plus petits que les trous d’un filtre en papier : une eau filtrée, même claire, peut rendre malade.'],
        ['Le sel et le sucre dissous.', 0, 'L’eau salée est ressortie salée : ce qui est dissous passe à travers le filtre.']] } }
  ]
};
// pas de retour à la ligne avant « : », « ; », « ! » ou « ? », ni entre un nombre et son unité
(function insecable(o) { for (var k in o) { if (typeof o[k] === 'string') { if (k !== 'id' && k !== 'sim' && k !== 'icone') o[k] = o[k].replace(/ ([:;!?»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (°C|g\b)/g, '$1\u00a0$2'); } else if (o[k] && typeof o[k] === 'object') insecable(o[k]); } })(window.EXPERIENCES);
})();
