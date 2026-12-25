// Les petits docteurs : la troisième série, huit missions pour comprendre comment le corps marche, calculer et décider.
// Mêmes manches que missions.js. « var » : plusieurs versions d'une manche, le jeu en tire une à chaque partie ;
// « calc » : le calcul de la bonne réponse, refait par verifier.js.
(function (racine) {
  'use strict';
  var MI = typeof module !== 'undefined' && module.exports ? require('./missions.js') : racine.Missions, M = MI.M;
  var VRAI = [{ id: 'oui', mot: 'Vrai', img: 'vrai' }, { id: 'non', mot: 'Faux', img: 'faux' }];
  function v(img, mot, aide) { return { img: img, mot: mot, bac: 'oui', aide: 'C’est vrai : ' + aide }; }
  function f(img, mot, aide) { return { img: img, mot: mot, bac: 'non', aide: 'C’est faux : ' + aide }; }
  function c(img, mot) { return { img: img, mot: mot }; }
  function ok(img, mot) { return { img: img, mot: mot, ok: 1 }; }
  function ko(img, mot, aide) { return { img: img, mot: mot, aide: aide }; }
  // une question de calcul : trois nombres, et l'aide montre le chemin sans donner le résultat
  function calcul(img, txt, calc, unite, bon, faux, aide, savoir) {
    function o(n) { return String(n) + (unite ? ' ' + unite : ''); }
    return { img: img, txt: txt, calc: calc, options: [{ gros: String(bon), mot: o(bon) + (unite ? '' : ' en tout'), ok: 1 }].concat(faux.map(function (n) { return { gros: String(n), mot: o(n) + (unite ? '' : ' en tout'), aide: aide }; })), savoir: savoir };
  }
  function pouls(n) { return calcul(['montre', 'coeur'], 'Tu poses deux doigts sur ton poignet. Tu comptes ' + n + ' battements en 15 secondes. Combien de fois ton cœur bat-il en 1 minute ?', n + '*4', 'fois', n * 4, [n * 2, n * 3], 'Une minute, c’est 60 secondes, donc 4 fois 15 secondes. Multiplie par 4.', n + ' × 4 = ' + n * 4 + '. Au repos, le cœur d’un enfant bat souvent entre 70 et 100 fois par minute. Pendant une course, bien plus vite !'); }
  function sucre(g) { return calcul('etiquette', 'L’étiquette dit : 1 verre contient ' + g * 5 + ' g de sucre. Un morceau de sucre pèse 5 g. Combien de morceaux dans ce verre ?', g * 5 + '/5', 'morceaux', g, [g * 5, g + 3], 'Cherche combien de fois 5 g dans ' + g * 5 + ' g : c’est une division par 5.', g * 5 + ' ÷ 5 = ' + g + ' morceaux ! Dans l’eau, il y en a zéro.'); }
  function nuit(h, m, lever, bon, faux) { return { img: ['lune', 'montre'], txt: 'Tu t’endors à ' + h + ' h ' + m + ' et tu te réveilles à ' + lever + ' h. Combien de temps as-tu dormi ?', calc: '((24-' + h + '-' + m + '/60)+' + lever + ')*60', options: [{ gros: bon, mot: bon + ' de sommeil', ok: 1 }].concat(faux.map(function (x) { return { gros: x, mot: x + ' de sommeil', aide: 'Compte d’abord jusqu’à minuit, puis de minuit à ' + lever + ' heures. Ensuite, additionne.' }; })), savoir: 'On passe par minuit : c’est la façon la plus sûre de compter une nuit. Entre 6 et 12 ans, il faut 9 à 11 heures de sommeil.' }; }
  function contagion(n, r) { return calcul('microbe', 'Une personne malade contamine 2 personnes. Le jour suivant, chacune en contamine 2 autres, et ainsi de suite. Combien de nouveaux malades le ' + n + 'e jour ?', 'Math.pow(2,' + n + ')', 'malades', r, [n * 2, r * 2], 'Jour 1 : 2 nouveaux malades. Jour 2 : 4. Continue en doublant chaque jour.', 'On double chaque jour : ' + r + ' le ' + n + 'e jour. Se laver les mains et rester chez soi quand on est malade, cela casse la chaîne.'); }

  M[9] = [];
  M[9].push({
    id: 'coeur', titre: 'Le cœur et le souffle', ico: 'coeur', teinte: '#ffd1da',
    retenir: 'Le cœur est un muscle qui pousse le sang partout. Les poumons donnent au sang de l’oxygène. À l’effort, les deux accélèrent ensemble.',
    manches: [
      { t: 'choix', txt: 'Combien de fois bat ce cœur ?', savoir: 'On compte 15 secondes, puis on multiplie par 4.', options: [ok('coeur', 'Je compte'), ko('coeur', 'Je devine', 'Il faut compter.'), ko('coeur', 'Je passe', 'Il faut compter.')], var: [pouls(20), pouls(22), pouls(25), pouls(30)] },
      { t: 'ordre', txt: 'Suis l’oxygène, de l’air jusqu’à ton muscle.', cartes: [c('souffler', 'L’air entre par le nez'), c('poumons', 'Il arrive dans les poumons'), c('sang', 'L’oxygène passe dans le sang'), c('coeur', 'Le cœur pousse ce sang'), c('muscle', 'Le muscle reçoit l’oxygène')],
        aide: 'L’air va d’abord dans les poumons. Le sang s’y charge d’oxygène, et c’est le cœur qui l’envoie ensuite dans tout le corps.', savoir: 'Le muscle utilise l’oxygène pour bouger. Il rejette un gaz, le dioxyde de carbone, qui fait le chemin inverse et ressort quand tu souffles.' },
      { t: 'choix', img: 'courir', txt: 'Tu viens de courir. Pourquoi es-tu essoufflé ?', options: [ok('muscle', 'Mes muscles réclament plus d’oxygène'), ko('poumons', 'Mes poumons sont devenus plus petits', 'Tes poumons gardent leur taille. C’est le besoin d’oxygène qui augmente : regarde qui travaille quand tu cours.'), ko('estomac', 'Mon ventre pousse l’air dehors', 'Le ventre n’y est pour rien. Demande-toi de quoi les muscles ont besoin pour travailler.')],
        savoir: 'Plus le muscle travaille, plus il a besoin d’oxygène : on respire plus vite, et le cœur bat plus vite.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        v('coeur', 'Le cœur est un muscle.', 'il se serre et se relâche sans que tu y penses, jour et nuit.'), f('dormir', 'Le cœur s’arrête un peu quand on dort.', 'il ne s’arrête jamais. La nuit, il bat seulement plus lentement.'), v('velo', 'Faire du sport rend le cœur plus fort.', 'comme tout muscle, il devient plus puissant quand on l’entraîne.'),
        f('sang', 'Le sang reste toujours au même endroit.', 'il fait le tour du corps en une minute environ, au repos.'), v('sang', 'Le sang porte aussi ce que nous avons mangé.', 'il apporte à chaque partie du corps le sucre, les vitamines et l’eau.'), f('fumee', 'La fumée de cigarette est sans danger pour ceux qui ne fument pas.', 'respirer la fumée des autres abîme aussi les poumons. On s’en éloigne.')],
        savoir: 'Bouger tous les jours, respirer de l’air pur et bien dormir : le cœur et les poumons adorent.' }
    ]
  });
  M[9].push({
    id: 'digestion', titre: 'Le voyage de la tartine', ico: 'estomac', teinte: '#ffe2c2',
    retenir: 'Bouche, œsophage, estomac, intestin grêle, gros intestin : les aliments deviennent si petits qu’ils passent dans le sang.',
    manches: [
      { t: 'ordre', txt: 'Tu avales une bouchée de tartine. Par où passe-t-elle ?', cartes: [c('bouche', 'La bouche mâche'), c('oesophage', 'L’œsophage la fait descendre'), c('estomac', 'L’estomac la brasse'), c('intestin', 'L’intestin grêle prend ce qui nourrit'), c('grosIntestin', 'Le gros intestin récupère l’eau')],
        aide: 'La tartine descend : d’abord la bouche, puis le tuyau qui va jusqu’au ventre. Les intestins viennent après l’estomac.', savoir: 'Le voyage dure souvent plus d’une journée. Ce qui ne sert pas sort quand tu vas aux toilettes.' },
      { t: 'choix', img: 'sang', txt: 'Où la plus grande partie de la nourriture passe-t-elle dans le sang ?', options: [ok('intestin', 'Dans l’intestin grêle'), ko('bouche', 'Dans la bouche', 'Dans la bouche, les morceaux sont encore bien trop gros. Il faut attendre qu’ils soient presque liquides.'), ko('estomac', 'Dans l’estomac', 'L’estomac brasse et prépare la bouillie. Le passage dans le sang se fait juste après.')],
        savoir: 'L’intestin grêle mesure plusieurs mètres, plié dans le ventre. Ses plis minuscules laissent passer ce qui nourrit.' },
      { t: 'choix', img: 'bouche', txt: 'Pourquoi faut-il bien mâcher ?', options: [ok('dent', 'Pour aider l’estomac, avec de petits morceaux'), ko('chips', 'Pour faire plus de bruit', 'Le bruit ne sert à rien ! Pense au travail qui attend l’estomac.'), ko('dormir', 'Pour s’endormir plus vite', 'Mâcher n’endort pas. Demande-toi ce que l’estomac préfère recevoir.')],
        savoir: 'Mâcher découpe, et la salive commence déjà la digestion. En mangeant lentement, on sent aussi mieux quand on n’a plus faim.' },
      { t: 'tri', txt: 'À quoi servent surtout ces aliments ?', bacs: [{ id: 'energie', mot: 'L’énergie', img: 'courir' }, { id: 'bati', mot: 'Construire le corps', img: 'muscle' }, { id: 'vit', mot: 'Vitamines et fibres', img: 'bouclier' }], n: 6, items: [
        { img: 'pates', mot: 'les pâtes', bac: 'energie', aide: 'Les pâtes sont des féculents : elles donnent de l’énergie qui dure.' }, { img: 'pain', mot: 'le pain', bac: 'energie', aide: 'Le pain est un féculent : c’est du carburant pour les muscles et le cerveau.' }, { img: 'huile', mot: 'l’huile', bac: 'energie', aide: 'L’huile est une matière grasse : elle donne beaucoup d’énergie, une petite quantité suffit.' },
        { img: 'poisson', mot: 'le poisson', bac: 'bati', aide: 'Le poisson apporte des protéines, les briques des muscles.' }, { img: 'oeuf', mot: 'l’œuf', bac: 'bati', aide: 'L’œuf apporte des protéines, les briques des muscles.' }, { img: 'lait', mot: 'le lait', bac: 'bati', aide: 'Le lait apporte du calcium et des protéines, pour les os et les muscles.' },
        { img: 'brocoli', mot: 'le brocoli', bac: 'vit', aide: 'Les légumes apportent surtout des vitamines, qui protègent, et des fibres.' }, { img: 'pomme', mot: 'la pomme', bac: 'vit', aide: 'Les fruits apportent des vitamines et des fibres, qui aident l’intestin.' }, { img: 'carotte', mot: 'la carotte', bac: 'vit', aide: 'La carotte apporte des fibres et de quoi fabriquer la vitamine A, bonne pour les yeux.' }],
        savoir: 'Glucides et graisses pour l’énergie, protéines et calcium pour construire, vitamines et fibres pour bien fonctionner : il faut de tout.' }
    ]
  });
  M[9].push({
    id: 'etiquette', titre: 'Détective des étiquettes', ico: 'etiquette', teinte: '#d6f0ff',
    retenir: 'Sur une étiquette, le premier ingrédient est celui qu’il y a en plus grande quantité. On regarde aussi le sucre, le sel, la date et les allergènes.',
    manches: [
      { t: 'choix', img: 'etiquette', txt: 'Ingrédients : « sucre, farine de blé, huile, cacao maigre 6 % ». De quoi y a-t-il le plus dans ce biscuit ?', options: [ok('bonbon', 'Du sucre'), ko('pain', 'De la farine', 'La farine est écrite en deuxième. Les ingrédients sont rangés du plus présent au moins présent.'), ko('gateau', 'Du cacao', 'Le cacao est écrit en dernier, et il n’y en a que 6 %. Regarde le début de la liste.')],
        savoir: 'La liste va toujours du plus présent au moins présent. Si le sucre arrive en premier, c’est surtout du sucre.' },
      { t: 'choix', txt: 'Combien de morceaux de sucre ?', savoir: 'On divise par 5.', options: [ok('bonbon', 'Je calcule'), ko('bonbon', 'Je devine', 'Il faut calculer.'), ko('bonbon', 'Je passe', 'Il faut calculer.')], var: [sucre(4), sucre(5), sucre(6), sucre(7)] },
      { t: 'choix', img: 'yaourt', txt: 'Sur un pot, on lit : « À consommer jusqu’au 12 mars ». Nous sommes le 15 mars. Que fais-tu ?', options: [ok('prevenir', 'Je ne le mange pas et je préviens un adulte'), ko('yaourt', 'Je goûte pour voir', 'Des microbes dangereux n’ont parfois ni goût ni odeur. « Jusqu’au » veut dire : pas après.'), ko('glacon', 'Je le mets au congélateur, il redevient bon', 'Le froid endort les microbes, il ne les fait pas disparaître. La date reste dépassée.')],
        savoir: '« Jusqu’au » : après cette date, on ne mange plus. « De préférence avant » : c’est moins bon après, mais pas dangereux, comme pour des pâtes.' },
      { t: 'choix', img: 'amande', txt: 'Ton amie est allergique aux noisettes. Sur le gâteau, on lit « peut contenir des fruits à coque ». Que fais-tu ?', options: [ok('parler', 'Je ne lui en donne pas et je lui montre l’étiquette'), ko('gateau', 'Je lui en donne un tout petit bout', 'Pour une personne allergique, une miette peut suffire à déclencher une réaction grave.'), ko('blague', 'Je lui en donne sans rien dire', 'C’est très dangereux, même pour rire. Une allergie n’est ni un caprice ni un jeu.')],
        savoir: 'Les noisettes, noix et amandes sont des fruits à coque. Sur les étiquettes, les allergènes sont écrits en gras ou soulignés.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 4, items: [
        v('soda', '« Sirop de glucose », c’est aussi du sucre.', 'le sucre a plusieurs noms : glucose, fructose, sirop, miel…'), f('etiquette', 'Un beau dessin de fruits prouve qu’il y a beaucoup de fruits dedans.', 'seule la liste des ingrédients le dit. Le dessin sert à donner envie.'), v('chips', 'Un aliment salé peut aussi contenir du sucre.', 'on en trouve dans des sauces, des pizzas ou des chips.'),
        f('verre', 'Un produit « allégé » se mange sans limite.', '« allégé » veut dire « un peu moins de », pas « sans ».'), v('brocoli', 'Un légume frais n’a pas besoin de longue liste d’ingrédients.', 'il n’y a qu’un ingrédient : lui-même !')], savoir: 'Le devant du paquet fait de la publicité. L’information est derrière, en petit.' }
    ]
  });
  M[9].push({
    id: 'defenses', titre: 'L’armée invisible', ico: 'bouclier', teinte: '#dff5c9',
    retenir: 'La peau bloque les microbes, les globules blancs les attaquent. Les antibiotiques soignent des maladies dues à des bactéries, jamais un rhume.',
    manches: [
      { t: 'ordre', txt: 'Un microbe entre par une écorchure. Que se passe-t-il ?', cartes: [c('genou', 'La peau est abîmée'), c('microbe', 'Des microbes entrent'), c('loupe', 'Des globules blancs les repèrent'), c('bouclier', 'Ils les combattent'), c('pansement', 'La peau guérit')], aide: 'Tant que la peau est entière, les microbes restent dehors. Tout commence donc par l’écorchure.', savoir: 'Autour de la blessure, c’est rouge et chaud : c’est le signe que les défenses du corps travaillent.' },
      { t: 'choix', img: 'thermo', txt: 'Tu as de la fièvre. À quoi sert-elle ?', options: [ok('bouclier', 'Elle aide mon corps à se défendre'), ko('soleil', 'Elle montre que j’ai mis trop de pulls', 'Un pull tient chaud, mais ne donne pas la fièvre. C’est le corps lui-même qui monte sa température.'), ko('microbe', 'Elle nourrit les microbes', 'C’est le contraire : beaucoup de microbes se multiplient moins bien quand il fait plus chaud.')],
        savoir: 'La fièvre est une réaction de défense. On le dit à un adulte, on se repose et on boit. C’est l’adulte qui décide s’il faut un médecin.' },
      { t: 'choix', img: ['medicament', 'mouchoir'], txt: 'Tu as un rhume, causé par un virus. Un copain dit : « Prends l’antibiotique qui reste chez toi ! » Que réponds-tu ?', options: [ok('soignant', 'Non : il n’agit pas sur les virus, et seul un médecin le donne'), ko('medicament', 'D’accord, un médicament ne peut pas faire de mal', 'Un médicament pris au hasard peut rendre malade. Et contre un virus, l’antibiotique ne fait rien.'), ko('sirop', 'D’accord, mais seulement la moitié', 'Même la moitié est inutile contre un virus. On ne prend jamais un médicament sans un adulte.')],
        savoir: 'Les antibiotiques tuent des bactéries, pas les virus. Utilisés pour rien, ils aident les bactéries à devenir résistantes.' },
      { t: 'choix', txt: 'Combien de malades ?', savoir: 'On double chaque jour.', options: [ok('microbe', 'Je calcule'), ko('microbe', 'Je devine', 'Il faut calculer.'), ko('microbe', 'Je passe', 'Il faut calculer.')], var: [contagion(4, 16), contagion(5, 32), contagion(6, 64)] },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        v('soignant', 'Un vaccin entraîne le corps avant la maladie.', 'il montre un microbe rendu sans danger, ou un petit morceau. Le corps s’en souvient.'), f('bonnet', 'On attrape un rhume seulement parce qu’on a froid.', 'il faut un virus. Mais en hiver, on reste enfermés ensemble, et il circule mieux.'), v('yaourt', 'Des milliards de bactéries utiles vivent dans mon intestin.', 'elles aident à digérer et prennent la place des microbes dangereux.'),
        v('mouchoir', 'Aérer la chambre chasse une partie des microbes de l’air.', 'dix minutes de fenêtre ouverte renouvellent l’air, même en hiver.'), f('mainsMousse', 'Plus la peau est grattée, mieux elle protège.', 'une peau abîmée laisse entrer les microbes. On lave en douceur, sans gratter.')], savoir: 'Peau propre, air frais, sommeil et vaccins : voilà de bons alliés pour l’armée invisible.' }
    ]
  });
  M[9].push({
    id: 'muscles', titre: 'Des os et des muscles', ico: 'muscle', teinte: '#d3f3e4',
    retenir: 'Les os portent, les muscles tirent, les articulations plient. On s’échauffe avant, on s’arrête quand ça fait mal, et on varie les jeux.',
    manches: [
      { t: 'choix', img: 'os', txt: 'Combien d’os un adulte a-t-il environ ?', options: [{ gros: '206', mot: 'Environ 206', ok: 1 }, { gros: '20', mot: 'Environ 20', aide: 'Rien que dans une main, il y en a déjà 27 ! Vise bien plus haut.' }, { gros: '2 000', mot: 'Environ 2 000', aide: 'C’est beaucoup trop. Une main en compte 27, un pied 26 : le total est de quelques centaines.' }],
        savoir: 'Un bébé en a près de 300 : beaucoup se soudent en grandissant. Plus de la moitié des os sont dans les mains et les pieds.' },
      { t: 'choix', img: 'muscle', txt: 'Tu plies ton bras. Que fait le muscle du dessus ?', options: [{ gros: 'Tire', mot: 'Il se raccourcit et tire sur l’os', ok: 1 }, { gros: 'Pousse', mot: 'Il s’allonge et pousse l’os', aide: 'Un muscle ne sait que tirer. Touche ton bras en le pliant : le muscle devient court et dur.' }, { gros: 'Dort', mot: 'Il se repose', aide: 'Touche ton bras en le pliant : le muscle devient court et dur. Il travaille !' }],
        savoir: 'Un muscle tire, jamais il ne pousse. Pour déplier le bras, c’est un autre muscle, derrière, qui tire à son tour.' },
      { t: 'ordre', txt: 'Une séance de sport bien menée : remets-la dans l’ordre.', cartes: [c('gourde', 'Je remplis ma gourde'), c('courir', 'Je m’échauffe doucement'), c('ballon', 'Je joue à fond'), c('souffler', 'Je ralentis et je souffle'), c('dormir', 'Le soir, je dors : mes muscles se réparent')], aide: 'Des muscles froids se blessent plus facilement : on ne joue pas à fond tout de suite. Et on prépare l’eau avant de partir.', savoir: 'L’échauffement réveille le cœur et les muscles. C’est au repos, ensuite, que le muscle devient plus fort.' },
      { t: 'choix', img: 'ballon', txt: 'En plein match, ta cheville se tord et gonfle. Que fais-tu ?', options: [ok('prevenir', 'Je m’arrête et je préviens un adulte'), ko('courir', 'Je continue, ça va passer', 'Continuer peut aggraver la blessure. La douleur est un signal d’alarme : on l’écoute.'), ko('muscle', 'Je tire fort dessus pour la remettre', 'Surtout pas : on ne tire jamais sur une articulation blessée. On ne la bouge plus.')],
        savoir: 'On arrête, on surélève la jambe, on met du froid enveloppé dans un linge, jamais directement sur la peau, et un adulte décide.' },
      { t: 'tri', txt: 'Bon ou mauvais pour les os et le dos ?', bacs: [{ id: 'oui', mot: 'Bon', img: 'bon' }, { id: 'non', mot: 'Mauvais', img: 'pasbon' }], n: 5, items: [
        { img: 'courir', mot: 'Courir et sauter souvent', bac: 'oui', aide: 'Les os deviennent plus solides quand on court et qu’on saute.' }, { img: 'lait', mot: 'Manger des produits laitiers', bac: 'oui', aide: 'Ils apportent du calcium, dont les os sont faits.' }, { img: 'soleil', mot: 'Jouer dehors chaque jour', bac: 'oui', aide: 'Un peu de lumière du jour aide la peau à fabriquer la vitamine D, qui fixe le calcium.' },
        { img: 'tablette', mot: 'Rester des heures penché sur un écran', bac: 'non', aide: 'La tête penchée tire sur le cou. On se redresse et on bouge souvent.' }, { img: 'livre', mot: 'Porter un cartable très lourd sur une seule épaule', bac: 'non', aide: 'On porte le cartable sur les deux épaules, avec le moins de livres possible.' }, { img: 'soda', mot: 'Boire du soda à la place de l’eau et du lait', bac: 'non', aide: 'Le soda n’apporte pas de calcium, et il prend la place de boissons utiles.' }],
        savoir: 'Les os se construisent surtout pendant l’enfance et l’adolescence : c’est le bon moment pour bouger.' }
    ]
  });
  M[9].push({
    id: 'nuit', titre: 'La nuit en chiffres', ico: 'lune', teinte: '#e3dcff',
    retenir: 'Une nuit est faite de plusieurs cycles d’environ une heure et demie. Le sommeil répare le corps et fixe ce que l’on a appris.',
    manches: [
      { t: 'choix', txt: 'Combien de temps as-tu dormi ?', savoir: 'On passe par minuit.', options: [ok('lune', 'Je calcule'), ko('lune', 'Je devine', 'Il faut calculer.'), ko('lune', 'Je passe', 'Il faut calculer.')], var: [nuit(21, 30, 7, '9 h 30', ['10 h 30', '8 h 30']), nuit(20, 45, 7, '10 h 15', ['11 h 15', '9 h 45']), nuit(22, 15, 7, '8 h 45', ['9 h 15', '9 h 45'])] },
      calculCycle(),
      { t: 'choix', img: 'tablette', txt: 'Pourquoi un écran, juste avant de dormir, retarde-t-il le sommeil ?', options: [ok('cerveau', 'Sa lumière fait croire au cerveau qu’il fait jour'), ko('lit', 'Il chauffe trop le lit', 'Ce n’est pas une question de chaleur. Pense à ce que la lumière raconte au cerveau.'), ko('livre', 'Il vide la mémoire', 'La mémoire ne se vide pas ! Pense à ce que la lumière raconte au cerveau.')],
        savoir: 'Le soir, dans le noir, le cerveau fabrique la mélatonine, l’hormone du sommeil. La lumière des écrans la retarde, et le jeu nous excite.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        v('livre', 'Relire sa leçon le soir, puis dormir, aide à la retenir.', 'pendant le sommeil, le cerveau rejoue et range ce qu’il a appris.'), f('dormir', 'Si je ne me souviens pas d’un rêve, c’est que je n’ai pas rêvé.', 'on rêve chaque nuit. On oublie presque tout au réveil.'), v('fatigue', 'Bâiller, avoir les yeux qui piquent : c’est le train du sommeil qui passe.', 'il vaut mieux le prendre ! Le suivant n’arrive que bien plus tard.'),
        f('soda', 'Un soda au cola le soir n’empêche pas de dormir.', 'il contient souvent de la caféine, qui tient éveillé.'), v('lune', 'Une chambre fraîche et sombre aide à mieux dormir.', 'autour de 18 °C, dans le noir, le corps s’endort plus facilement.')], savoir: 'Mêmes horaires, chambre fraîche, pas d’écran : le sommeil aime les habitudes.' }
    ]
  });
  function calculCycle() { var x = calcul(['lit', 'montre'], 'Un cycle de sommeil dure environ 90 minutes. Tu en fais 6 dans la nuit. Combien d’heures cela fait-il ?', '6*90/60', 'heures', 9, [6, 12], '90 minutes, c’est 1 h 30. Deux cycles font donc 3 heures. Et six cycles ?', '6 × 90 = 540 minutes, soit 9 heures. À chaque cycle, il y a du sommeil léger, du sommeil profond et des rêves.'); x.t = 'choix'; return x; }
  M[9].push({
    id: 'tete', titre: 'La tête aussi', ico: 'cerveau', teinte: '#ffe0ef',
    retenir: 'Être en bonne santé, c’est aussi se sentir bien. Quand une peine dure ou qu’on me fait du mal, j’en parle à un adulte de confiance. Ce n’est jamais ma faute.',
    manches: [
      { t: 'choix', img: 'triste', txt: 'Depuis plusieurs jours, tu te sens triste et tu n’as plus envie de jouer. Que fais-tu ?', options: [ok('parler', 'J’en parle à un adulte en qui j’ai confiance'), ko('doudou', 'Je le cache, pour ne déranger personne', 'Une peine cachée pèse plus lourd. Un adulte qui t’aime préfère toujours savoir.'), ko('ecran', 'Je regarde des vidéos toute la nuit', 'Les vidéos occupent, mais la tristesse reste, et la fatigue s’ajoute. Il faut quelqu’un pour t’écouter.')],
        savoir: 'Être triste arrive à tout le monde. Si cela dure, on demande de l’aide, comme pour un genou blessé. Un médecin peut aussi écouter.' },
      { t: 'ordre', txt: 'La colère monte ! Remets ces gestes dans l’ordre.', cartes: [c('pasbon', 'Je m’arrête avant de crier'), c('souffler', 'Je souffle lentement, plusieurs fois'), c('cerveau', 'Je cherche pourquoi je suis fâché'), c('parler', 'Je l’explique avec des mots')], aide: 'On ne réfléchit pas bien quand le cœur bat trop vite. Il faut d’abord s’arrêter, puis se calmer.', savoir: 'Toutes les émotions sont permises, mais pas tous les gestes. Souffler lentement ralentit vraiment le cœur.' },
      { t: 'choix', img: 'moque', txt: 'Chaque jour, des élèves se moquent du même enfant et l’empêchent de jouer. Tu le vois. Que fais-tu ?', options: [ok('prevenir', 'Je vais vers lui et je préviens un adulte'), ko('blague', 'Je ris avec les autres, pour être tranquille', 'Rire avec eux donne de la force à ceux qui font du mal. L’enfant, lui, se sent encore plus seul.'), ko('dormir', 'Je ne m’en mêle pas', 'Quand tout le monde se tait, cela continue. Prévenir un adulte n’est pas « rapporter » : c’est protéger.')],
        savoir: 'Des moqueries ou des coups répétés, c’est du harcèlement. Ce n’est jamais la faute de celui qui le subit. On en parle, et on insiste jusqu’à être écouté.' },
      { t: 'choix', img: 'tablette', txt: 'Sur un jeu en ligne, un inconnu te demande une photo et te dit : « C’est notre secret. » Que fais-tu ?', options: [ok('prevenir', 'Je n’envoie rien et je montre le message à un adulte'), ko('tablette', 'J’envoie une photo, il a l’air gentil', 'En ligne, on ne sait jamais qui écrit vraiment. Une photo envoyée ne se rattrape plus.'), ko('blague', 'Je garde le secret, je l’ai promis', 'Un secret qui met mal à l’aise ou qui vient d’un inconnu, on ne le garde jamais.')],
        savoir: 'Un bon secret fait plaisir, comme un cadeau surprise. Un secret qui fait peur ou qui gêne, on le dit tout de suite.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        v('courir', 'Bouger aide à se sentir mieux.', 'l’effort fait fabriquer au cerveau des substances qui apaisent.'), f('triste', 'Un garçon ne doit pas pleurer.', 'pleurer soulage, et c’est permis à tout le monde.'), v('forme', 'Avoir un peu peur avant un contrôle est normal.', 'un peu de stress réveille l’attention. S’il devient trop fort, on en parle.'),
        f('fatigue', 'Dormir peu ne change rien à l’humeur.', 'quand on manque de sommeil, on s’énerve et on pleure plus facilement.'), v('parler', 'Mettre un mot sur ce que je ressens aide à me calmer.', 'dire « je suis jaloux » ou « j’ai peur » aide le cerveau à reprendre la main.')], savoir: 'Amis, jeux dehors, sommeil et paroles : la tête aussi a ses vitamines.' }
    ]
  });
  M[9].push({
    id: 'secourir', titre: 'Protéger, alerter, secourir', ico: 'defib', teinte: '#d6f3ee',
    retenir: 'D’abord protéger, ensuite alerter, enfin secourir. Au téléphone : où, quoi, combien de blessés, et on ne raccroche pas le premier.',
    manches: [
      { t: 'ordre', txt: 'Un cycliste est tombé sur la route et ne bouge plus. Dans quel ordre agis-tu ?', cartes: [c('bouclier', 'Je reste à l’abri des voitures'), c('adulte', 'J’appelle un adulte autour de moi'), c('telephone', 'On appelle le 112'), c('parler', 'On répond à toutes les questions'), c('pompiers', 'On attend les secours')], aide: 'Avant tout, il ne faut pas de deuxième blessé : on se met en sécurité. Ensuite seulement, on donne l’alerte.', savoir: 'Protéger, alerter, secourir : toujours dans cet ordre. Un sauveteur blessé ne peut plus aider personne.' },
      { t: 'choix', img: 'telephone', txt: 'Les secours décrochent. Que dis-tu en premier ?', options: [ok('nomMaison', 'L’endroit exact où je suis, et ce qui se passe'), ko('doudou', 'Tout ce que j’ai fait depuis ce matin', 'Chaque minute compte. Si la ligne se coupe, que doivent-ils absolument savoir pour venir ?'), ko('blague', 'Rien, je raccroche s’ils posent des questions', 'On ne raccroche jamais le premier : ils peuvent te guider pendant qu’une équipe part déjà.')],
        savoir: 'L’adresse d’abord : même si la ligne coupe, ils sauront où aller. Puis ce qui se passe, combien de blessés, et s’ils répondent.' },
      { t: 'choix', img: 'evanoui', txt: 'Une personne ne répond pas, mais elle respire. Dans quelle position la met-on ?', options: [ok('pls', 'Sur le côté, bouche vers le sol'), ko('evanoui', 'Bien à plat sur le dos', 'Sur le dos, sa langue ou un vomissement peut boucher sa gorge. Il faut que l’air passe.'), ko('adulte', 'Assise sur une chaise', 'Elle tomberait. Il faut qu’elle soit allongée et que sa bouche reste dégagée.')],
        savoir: 'C’est la position latérale de sécurité : sur le côté, l’air passe. On appelle les secours, et on vérifie qu’elle respire toujours.' },
      { t: 'choix', img: 'defib', txt: 'Dans un gymnase, tu vois une boîte verte avec un cœur et un éclair. Qu’est-ce que c’est ?', options: [ok('coeur', 'Un défibrillateur, pour relancer un cœur'), ko('ecran', 'Un chargeur de téléphone', 'Regarde le dessin : un cœur, avec un éclair. À quoi peut servir un choc électrique sur un cœur ?'), ko('glacon', 'Une boîte à glaçons pour les bosses', 'Le cœur et l’éclair sont un indice : il s’agit d’électricité, pas de froid.')],
        savoir: 'Si une personne ne répond pas et ne respire plus : on appelle le 112, on appuie fort et vite au milieu de sa poitrine, et l’appareil explique à voix haute quoi faire.' },
      { t: 'appel', numero: '112', img: ['europe', 'evanoui'], txt: 'Tu es en vacances dans un autre pays d’Europe, et quelqu’un a un malaise grave. Quel numéro marche partout en Europe ?', aide: 'C’est un numéro à trois chiffres : il commence par deux fois le 1, puis il finit par un 2.', savoir: 'Ce numéro est gratuit et marche dans toute l’Union européenne, même depuis un téléphone verrouillé.' },
      { t: 'tri', txt: 'Vrai ou faux ?', bacs: VRAI, n: 5, items: [
        v('eauFraiche', 'Une brûlure se met tout de suite sous l’eau fraîche qui coule.', 'pas glacée, et longtemps : 15 minutes au moins. Un adulte juge ensuite.'), f('beurre', 'On met du beurre ou du dentifrice sur une brûlure.', 'ils gardent la chaleur et salissent la plaie. Seulement de l’eau fraîche.'), f('casque', 'On enlève tout de suite le casque d’un blessé de la route.', 'son cou est peut-être touché. On ne le bouge pas, sauf danger immédiat.'),
        v('pansement', 'Si une plaie saigne beaucoup, on appuie dessus avec un linge propre.', 'appuyer arrête le sang. On garde la pression en attendant les secours.'), f('nezArriere', 'Quand on saigne du nez, on penche la tête en arrière.', 'le sang coulerait dans la gorge. On penche la tête en avant et on pince le nez.')], savoir: 'Tu peux apprendre ces gestes pour de vrai : des associations de secourisme proposent des ateliers pour les enfants.' }
    ]
  });
  MI.partout(M[9]);
  if (typeof module !== 'undefined' && module.exports) module.exports = MI;
})(this);
