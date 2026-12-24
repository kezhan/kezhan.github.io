/* La ruche en 3D : les fleurs, les petites bêtes, et les missions des deux âges.
 *
 * Chaque mission a une consigne (texte : écrite ; dit : lue à voix haute), une aide (donnée après une erreur
 * ou quand on la demande) et un fait à retenir (fait), montré et lu quand la mission est réussie.
 * Les faits ont été relus un par un : voir les notes à côté de ceux qui demandent une précision.
 */

export const FLEURS = {
  pissenlit:  {nom: 'pissenlit', de: 'de pissenlit', autre: 'un autre pissenlit', un: 'un pissenlit', le: 'le pissenlit', couleur: 'jaune', teinte: '#ffd21a', nectar: true},
  lavande:    {nom: 'lavande', de: 'de lavande', autre: 'une autre lavande', un: 'une lavande', le: 'la lavande', couleur: 'violette', teinte: '#9a6ae0', nectar: true},
  bleuet:     {nom: 'bleuet', de: 'de bleuet', autre: 'un autre bleuet', un: 'un bleuet', le: 'le bleuet', couleur: 'bleue', teinte: '#4a74f0', nectar: true},
  marguerite: {nom: 'marguerite', de: 'de marguerite', autre: 'une autre marguerite', un: 'une marguerite', le: 'la marguerite', couleur: 'blanche', teinte: '#ffffff', nectar: true},
  // le coquelicot ne fabrique pas de nectar : il offre seulement du pollen (beaucoup !)
  coquelicot: {nom: 'coquelicot', de: 'de coquelicot', autre: 'un autre coquelicot', un: 'un coquelicot', le: 'le coquelicot', couleur: 'rouge', teinte: '#f0321e', nectar: false}
};

export const BETES = {
  papillon:   {nom: 'Le papillon', le: 'le papillon', insecte: true, pattes: 6,
               mot: 'Oui ! Le papillon est un insecte : six pattes, et un corps en trois parties.'},
  coccinelle: {nom: 'La coccinelle', le: 'la coccinelle', insecte: true, pattes: 6,
               mot: 'Oui ! La coccinelle est un insecte : six pattes. Elle mange les pucerons.'},
  libellule:  {nom: 'La libellule', le: 'la libellule', insecte: true, pattes: 6,
               mot: 'Oui ! La libellule est un insecte : six pattes et quatre ailes.'},
  araignee:   {nom: 'L’araignée', le: 'l’araignée', insecte: false, pattes: 8,
               mot: 'Compte ses pattes : l’araignée en a huit, et son corps n’a que deux parties. Ce n’est pas un insecte : c’est un arachnide.'},
  escargot:   {nom: 'L’escargot', le: 'l’escargot', insecte: false, pattes: 0,
               mot: 'L’escargot n’a pas de pattes du tout : il glisse sur son pied. Ce n’est pas un insecte : c’est un mollusque.'}
};

/* Les rôles dans la ruche */
export const ROLES = {
  reine: 'la reine', ouvriere: 'une ouvrière', male: 'un faux bourdon'
};

const QUATRE = [
  {id: 'voler', lieu: 'pre', type: 'butiner', image: 'pissenlit', titre: 'Je vole',
   especes: ['pissenlit'], n: 1,
   texte: 'Touche une fleur jaune !', dit: 'Tu es une abeille ! Touche une fleur jaune pour voler jusqu’à elle.',
   aide: 'Touche une fleur jaune : l’abeille vole jusqu’à elle.',
   fait: 'L’abeille boit le nectar des fleurs. Le nectar, c’est un jus sucré.'},
  {id: 'butiner', lieu: 'pre', type: 'butiner', image: 'lavande', titre: 'Je butine',
   especes: ['lavande'], n: 3, compte: true,
   texte: 'Butine 3 fleurs violettes.', dit: 'Butine trois fleurs violettes. Compte avec moi !',
   aide: 'Touche les fleurs violettes, une par une.',
   fait: 'Avec le nectar des fleurs, les abeilles fabriquent le miel.'},
  {id: 'ruche', lieu: 'pre', type: 'ruche', image: 'ruche', titre: 'La ruche',
   texte: 'Rentre à la ruche !', dit: 'Ton ventre est plein de nectar. Rentre à la ruche : touche la petite maison.',
   aide: 'Touche la ruche : c’est la petite maison de toutes les couleurs.',
   fait: 'La ruche est la maison de milliers d’abeilles. Une vraie ruche, on la regarde de loin, avec un adulte.'},
  {id: 'pollen', lieu: 'pre', type: 'butiner', image: 'coquelicot', titre: 'Le pollen',
   especes: ['coquelicot'], n: 4, compte: true, pollen: true,
   texte: 'Ramasse le pollen de 4 fleurs rouges.', dit: 'Ramasse le pollen de quatre fleurs rouges. Regarde tes pattes !',
   aide: 'Touche les fleurs rouges, une par une.',
   fait: 'Le pollen est une poudre. L’abeille le range en petites boules sur ses pattes arrière.'},
  {id: 'insectes', lieu: 'pre', type: 'betes', image: 'papillon', titre: 'Les insectes',
   demandes: [
     {id: 'papillon', image: 'papillon', texte: 'Trouve le papillon !', dit: 'Trouve le papillon et touche-le !'},
     {id: 'coccinelle', image: 'coccinelle', texte: 'Trouve la coccinelle !', dit: 'Bravo ! Maintenant, trouve la coccinelle, rouge avec des points noirs.'}],
   texte: 'Trouve le papillon !', dit: 'Trouve le papillon et touche-le !',
   aide: 'Suis la flèche et touche l’animal.',
   fait: 'L’abeille, le papillon et la coccinelle sont des insectes. Les insectes ont six pattes.'},
  {id: 'reine', lieu: 'ruche', type: 'roles', image: 'reine', titre: 'La reine',
   demandes: [{role: 'reine', texte: 'Trouve la reine !', dit: 'Nous voici dans la ruche. Trouve la reine : c’est la plus longue. L’apiculteur lui a peint un point bleu sur le dos.'}],
   texte: 'Trouve la reine !', dit: 'Nous voici dans la ruche. Trouve la reine : c’est la plus longue. L’apiculteur lui a peint un point bleu sur le dos.',
   aide: 'La reine est la plus longue. L’apiculteur lui a peint un point bleu sur le dos.',
   autre: {ouvriere: 'Ça, c’est une ouvrière. La reine est plus longue, avec un point bleu.', male: 'Ça, c’est un faux bourdon, avec ses gros yeux. La reine est plus longue, avec un point bleu.'},
   // l'apiculteur peint vraiment un point de couleur sur le dos de sa reine pour la retrouver
   fait: 'La reine est la maman de la ruche : c’est elle qui pond tous les œufs.'},
  {id: 'miel', lieu: 'ruche', type: 'remplir', image: 'miel', titre: 'Le miel',
   n: 5,
   texte: 'Remplis 5 alvéoles de miel.', dit: 'Remplis cinq alvéoles de miel. Touche les alvéoles vides et compte avec moi !',
   aide: 'Touche une alvéole vide, celle qui brille.',
   fait: 'Les abeilles rangent le miel dans des alvéoles. Chaque alvéole a six côtés.'},
  {id: 'larves', lieu: 'ruche', type: 'nourrir', image: 'larve', titre: 'Les bébés',
   n: 4,
   texte: 'Donne à manger aux 4 larves.', dit: 'Les bébés ont faim ! Touche les quatre larves pour leur donner à manger.',
   aide: 'Touche une larve : toute blanche, elle ressemble à un petit ver au fond de l’alvéole.',
   fait: 'Le bébé de l’abeille s’appelle une larve. Les ouvrières lui donnent à manger.'},
  {id: 'proteger', lieu: 'pre', type: 'planter', image: 'pousse', titre: 'Je protège',
   n: 5,
   texte: 'Sème 5 fleurs dans le jardin.', dit: 'Aidons les abeilles ! Touche la terre pour semer cinq fleurs.',
   aide: 'Touche un petit trou dans la terre du jardin.',
   fait: 'Pour aider les abeilles, on peut planter des fleurs. Et on les regarde sans les toucher.'}
];

const SEPT = [
  {id: 'nectar', lieu: 'pre', type: 'butiner', image: 'bleuet', titre: 'Le nectar',
   especes: ['pissenlit', 'lavande', 'bleuet', 'marguerite'], n: 5, retour: true,
   texte: 'Butine 5 fleurs pour remplir ton jabot de nectar, puis rentre à la ruche.',
   dit: 'Butine cinq fleurs pour remplir ton jabot de nectar, puis rentre à la ruche.',
   texteRetour: 'Jabot plein ! Rapporte le nectar à la ruche.',
   aide: 'Touche une fleur pour t’y poser. Une fleur déjà butinée n’a plus de nectar : changes-en !',
   autre: {coquelicot: 'Le coquelicot ne fabrique pas de nectar : il donne seulement du pollen. Essaie une autre fleur.'},
   fait: 'L’abeille aspire le nectar avec sa langue et le transporte dans son jabot, une petite poche dans son ventre.'},
  {id: 'pollinisation', lieu: 'pre', type: 'polliniser', image: 'coquelicot', titre: 'La pollinisation',
   n: 3,
   texte: 'Prends du pollen sur une fleur, puis porte-le sur une autre fleur de la même espèce. Trois fois !',
   dit: 'Prends du pollen sur une fleur, puis porte-le sur une autre fleur de la même espèce. Fais-le trois fois.',
   aide: 'Le pollen d’une fleur ne sert qu’à une fleur de la même espèce : même forme, même couleur.',
   quiz: {question: 'Que fabrique une fleur qui a reçu le pollen d’une autre fleur de son espèce ?',
     choix: [
       {t: 'Des graines, souvent dans un fruit', ok: true},
       {t: 'Du miel', aide: 'Le miel, ce sont les abeilles qui le fabriquent, dans la ruche, avec le nectar.'},
       {t: 'De nouvelles feuilles', aide: 'Les feuilles poussent sans pollen. Le pollen sert à faire naître autre chose, qu’on peut semer…'}],
     bravo: 'Oui ! Grâce au pollen, la fleur fabrique des graines, souvent cachées dans un fruit.'},
   fait: 'En portant le pollen de fleur en fleur, l’abeille permet aux plantes de faire des graines et des fruits : c’est la pollinisation.'},
  {id: 'insectes', lieu: 'pre', type: 'betes', image: 'coccinelle', titre: 'Insecte ou pas ?',
   bons: ['papillon', 'coccinelle', 'libellule'],
   texte: 'Cinq petites bêtes vivent dans le pré. Retrouve les 3 insectes. Attention aux intrus !',
   dit: 'Cinq petites bêtes vivent dans le pré. Retrouve les trois insectes. Attention aux intrus !',
   aide: 'Compte les pattes : un insecte en a toujours six.',
   fait: 'Un insecte a six pattes et un corps en trois parties : la tête, le thorax et l’abdomen.'},
  {id: 'alveoles', lieu: 'ruche', type: 'cotes', image: 'miel', titre: 'Les alvéoles',
   texte: 'Touche chaque côté de l’alvéole pour les compter.',
   dit: 'Voici une alvéole de cire, vue de tout près. Touche chacun de ses côtés pour les compter.',
   aide: 'Touche les bords de l’alvéole, l’un après l’autre, en faisant le tour.',
   quiz: {question: 'Six côtés : c’est un hexagone. Pourquoi les abeilles choisissent-elles cette forme ?',
     choix: [
       {t: 'Les hexagones se collent sans laisser de trou, avec très peu de cire', ok: true},
       {t: 'Parce que les abeilles ont six pattes', aide: 'Jolie idée, mais non ! Regarde le rayon : y a-t-il de la place perdue entre deux alvéoles ?'},
       {t: 'Pour que le miel ait meilleur goût', aide: 'La forme ne change pas le goût. Pense à la cire : les abeilles la fabriquent avec leur corps, elle est précieuse.'}],
     bravo: 'Oui ! Avec des hexagones, pas de place perdue et très peu de cire dépensée.'},
   // la cire sort en petites écailles de glandes placées sous l'abdomen des ouvrières
   fait: 'Les alvéoles sont des hexagones en cire : six côtés, aucun trou entre elles, et très peu de cire dépensée.'},
  {id: 'roles', lieu: 'ruche', type: 'roles', image: 'reine', titre: 'Qui est qui ?',
   demandes: [
     {role: 'reine', texte: 'Trouve la reine : son abdomen est très long.', dit: 'Trouve la reine. Son abdomen est très long, et l’apiculteur lui a peint un point de couleur sur le dos.',
      bravo: 'C’est la reine ! Il n’y en a qu’une : elle pond tous les œufs, jusqu’à deux mille par jour à la belle saison.'},
     {role: 'male', texte: 'Trouve un faux bourdon : trapu, avec d’énormes yeux.', dit: 'Trouve maintenant un faux bourdon. Il est trapu, avec d’énormes yeux qui se touchent.',
      bravo: 'Un faux bourdon ! C’est un mâle. Il n’a pas de dard et ne butine pas.'},
     {role: 'ouvriere', texte: 'Trouve une ouvrière : la plus petite des trois.', dit: 'Trouve enfin une ouvrière : c’est la plus petite des trois.',
      bravo: 'Une ouvrière ! Ce sont toutes des femelles : elles nettoient, nourrissent, bâtissent, gardent et butinent.'}],
   texte: 'Trouve la reine : son abdomen est très long.', dit: '',
   aide: 'La reine : très longue, avec un point bleu peint par l’apiculteur. Le faux bourdon : trapu, de gros yeux. L’ouvrière : la plus petite.',
   autre: {reine: 'Ça, c’est la reine : la plus longue, avec son point de couleur.', ouvriere: 'Ça, c’est une ouvrière : la plus petite, et la plus nombreuse.',
           male: 'Ça, c’est un faux bourdon : trapu, avec d’énormes yeux.'},
   fait: 'Dans une ruche vivent une seule reine, qui pond les œufs, des milliers d’ouvrières, qui font tout le travail, et des faux bourdons, les mâles. Les vrais bourdons, gros et poilus, sont d’autres insectes.'},
  {id: 'cycle', lieu: 'ruche', type: 'cycle', image: 'larve', titre: 'De l’œuf à l’abeille',
   texte: 'Remets la vie de l’abeille dans l’ordre : touche d’abord l’œuf, puis la suite.',
   dit: 'Voici quatre moments de la vie d’une abeille. Remets-les dans l’ordre : touche d’abord l’œuf, puis ce qui vient après.',
   aide: 'L’œuf est un minuscule grain blanc. Il en sort une larve toute blanche, qui ressemble à un ver et grossit. Puis l’alvéole est fermée : c’est la nymphe.',
   etapes: [
     {etat: 'oeuf', nom: 'l’œuf', bravo: 'L’œuf ! La reine en pond un par alvéole. Trois jours plus tard, il en sort…'},
     {etat: 'larve', nom: 'la larve', bravo: 'La larve ! Elle ressemble à un ver blanc. Nourrie par les ouvrières, elle grossit très vite pendant six jours.'},
     {etat: 'nymphe', nom: 'la nymphe', bravo: 'La nymphe ! Enfermée sous un bouchon de cire, elle se transforme : pattes, ailes, yeux…'},
     {etat: 'naissance', nom: 'la jeune abeille', bravo: 'La jeune abeille ronge le bouchon et sort de son alvéole !'}],
   // ouvrière : œuf 3 jours, larve 6 jours, alvéole fermée 12 jours = 21 jours
   fait: 'Œuf, larve, nymphe, adulte : il faut environ 21 jours pour qu’un œuf devienne une ouvrière.'},
  {id: 'miel', lieu: 'ruche', type: 'miel', image: 'miel', titre: 'La fabrique de miel',
   n: 3,
   texte: 'Le nectar est trop liquide. Touche les 3 alvéoles de nectar pour le ventiler.',
   dit: 'Les butineuses ont rapporté du nectar, mais il est trop liquide. Touche les trois alvéoles de nectar : les ouvrières vont le ventiler avec leurs ailes.',
   texteFermer: 'Le miel est prêt ! Touche les 3 alvéoles pour les fermer avec un bouchon de cire.',
   aide: 'Le nectar est jaune clair et brillant. Touche une de ces alvéoles.',
   quiz: {question: 'Pourquoi les ouvrières battent-elles des ailes au-dessus du nectar ?',
     choix: [
       {t: 'Pour faire partir l’eau du nectar', ok: true},
       {t: 'Pour le réchauffer avant de le manger', aide: 'Elles ne le mangent pas tout de suite : elles le gardent pour l’hiver. Qu’est-ce que le vent fait au linge mouillé ?'},
       {t: 'Pour chasser les mouches', aide: 'Non : regarde comme le nectar est liquide. Le courant d’air le fait changer…'}],
     bravo: 'Oui ! Le courant d’air fait partir l’eau : le nectar s’épaissit et devient du miel.'},
   // nectar : beaucoup d'eau ; miel mûr : moins de 20 % d'eau, il se conserve très longtemps
   fait: 'Le nectar est plein d’eau. Les abeilles le ventilent avec leurs ailes pour le sécher : il devient du miel. Elles ferment alors l’alvéole avec un bouchon de cire.'},
  {id: 'danse', lieu: 'ruche', type: 'danse', image: 'abeille', titre: 'La danse',
   texte: 'Regarde la danseuse : de quel côté frétille-t-elle ? Elle montre où sont les fleurs.',
   dit: 'Une butineuse a trouvé des fleurs. Elle danse pour dire aux autres où elles sont. Regarde bien de quel côté elle avance en frétillant.',
   aide: 'Sur le rayon, le haut veut dire : vers le soleil. Regarde vers où la danseuse avance quand elle frétille.',
   manches: [
     {angle: 0, bravo: 'Oui ! Elle frétille vers le haut : les fleurs sont dans la direction du soleil.'},
     {angle: 90, bravo: 'Oui ! Elle frétille vers la droite : les fleurs sont à droite du soleil.'},
     {angle: 180, bravo: 'Oui ! Elle frétille vers le bas : les fleurs sont à l’opposé du soleil.'}],
   fait: 'Par sa danse frétillante, une butineuse montre aux autres la direction des fleurs par rapport au soleil. Plus elle frétille longtemps, plus les fleurs sont loin.'},
  {id: 'proteger', lieu: 'pre', type: 'proteger', image: 'pousse', titre: 'Protéger les abeilles',
   n: 4,
   texte: 'Les abeilles ont besoin de nous. Réponds aux trois questions, puis sème des fleurs.',
   dit: 'Les abeilles ont besoin de nous. Réponds aux trois questions, puis sème des fleurs dans le jardin.',
   texteSemer: 'Sème 4 fleurs dans le jardin : touche la terre.',
   aide: 'Touche un petit trou dans la terre du jardin pour y semer une fleur.',
   questions: [
     {question: 'Des pucerons boivent la sève des rosiers du jardin. Que faire pour ne pas faire de mal aux abeilles ?',
      choix: [
        {t: 'Laisser les coccinelles manger les pucerons', ok: true},
        {t: 'Vaporiser un insecticide', aide: 'Un insecticide ne choisit pas : il peut tuer aussi les abeilles. Qui adore manger les pucerons ?'}],
      bravo: 'Oui ! Les coccinelles dévorent les pucerons, et les abeilles ne risquent rien.'},
     {question: 'Une abeille vole tout près de toi. Que faire ?',
      choix: [
        {t: 'Rester calme et s’éloigner doucement', ok: true},
        {t: 'Agiter les bras pour la chasser', aide: 'Les grands gestes l’inquiètent. Si elle se sent en danger, elle peut piquer pour se défendre.'},
        {t: 'L’attraper pour la regarder', aide: 'Une abeille prise dans la main se croit attaquée : elle peut piquer. On l’observe sans la toucher.'}],
      bravo: 'Oui ! Une abeille pique pour se défendre. Si tu te fais piquer, va tout de suite voir un adulte.'},
     {question: 'Il fait très chaud et les abeilles ont soif. Comment les aider ?',
      choix: [
        {t: 'Une coupelle d’eau avec des cailloux', ok: true},
        {t: 'Un grand seau rempli d’eau', aide: 'Dans un seau profond, une abeille peut tomber et se noyer. Il lui faut un endroit où se poser.'},
        {t: 'Un verre de limonade', aide: 'Les abeilles ont besoin d’eau, pas de boissons sucrées. Et il leur faut un endroit où se poser.'}],
      bravo: 'Oui ! Elles se posent sur les cailloux et boivent sans se noyer.'}],
   // environ les trois quarts des principales cultures alimentaires dépendent, au moins en partie, des pollinisateurs
   fait: 'Pommes, cerises, fraises, courgettes… beaucoup de fruits et de légumes ont besoin des insectes pollinisateurs. Pour les protéger : des fleurs, pas de pesticides, un peu d’eau.'}
];

export const MISSIONS = {4: QUATRE, 7: SEPT};
