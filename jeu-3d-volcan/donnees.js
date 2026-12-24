// Le volcan et le cœur de la Terre — le contenu : les étapes, les missions, les textes.
// Une mission est une suite de pas. Types de pas (voir jeu.js) :
//   dis     : une phrase à lire ou à écouter, puis « Continuer »
//   touche  : toucher quelque chose dans la scène (bon : noms acceptés ; aides : explication selon l'erreur)
//   choix   : choisir une réponse (la première de la liste est la bonne ; elles sont mélangées à l'écran)
//   ordre   : toucher plusieurs choses dans l'ordre
//   action  : un geste particulier (couper, pousser le magma, sauver les animaux…)
// « scene » règle le décor avant le pas (voir M.regle dans monde.js).

const ILE = { vue: 'ile', coupe: false, niveau: 1, eruption: 'repos', coulees: 0, deltas: 0, animaux: false };
const COUPE = { vue: 'ile', coupe: true, niveau: 1, eruption: 'repos', coulees: 0, deltas: 0, animaux: false };
const TERRE = { vue: 'terre', ouvert: true };

const c = (txt, bonne, ...autres) => ({ t: 'choix', txt, options: [{ l: bonne[0], ok: true, oui: bonne[1] }, ...autres.map(a => ({ l: a[0], aide: a[1] }))] });
const avec = (pas, plus) => Object.assign(pas, plus);

export const NOMS = {
  tortue: 'La tortue', crabe: 'Le crabe', oiseau: 'L’oiseau', chevre: 'La chèvre', lezard: 'Le lézard',
  croute: 'La croûte', manteau: 'Le manteau', noyau_externe: 'Le noyau externe', noyau_interne: 'Le noyau interne'
};

export const ETAPES = {
  4: [{ nom: 'L’île du volcan' }, { nom: 'Chaud devant !' }, { nom: 'La Terre et ses trésors' }],
  7: [{ nom: 'Dans le volcan' }, { nom: 'Nées du feu' }, { nom: 'Le cœur de la Terre' }]
};

const EFFUSIF = 'Un volcan effusif (qui coule)', EXPLOSIF = 'Un volcan explosif (qui explose)';
const tri = (txt, bon, oui, aide) => ({ t: 'choix', fixe: true, txt, options: [
  { l: EFFUSIF, ok: bon === 'e', oui, aide }, { l: EXPLOSIF, ok: bon === 'x', oui, aide }] });
const etatCouche = (montre, txt, bon, oui, aide) => ({ t: 'choix', fixe: true, montre, txt, options: [
  { l: 'Solide', ok: bon === 's', oui, aide }, { l: 'Liquide', ok: bon === 'l', oui, aide }] });
const chaudFroid = (scene, montre, txt, bon, oui, aide) => ({ t: 'choix', fixe: true, gros: true, scene, montre, txt, options: [
  { l: 'Chaud', ico: 'chaud', ok: bon === 'c', oui, aide }, { l: 'Froid', ico: 'froid', ok: bon === 'f', oui, aide }] });

export const MISSIONS = {
  // ------------------------------------------------------------------------------------------ 4 ans
  4: [
    { titre: 'Je découvre l’île', ico: 'ile', pas: [
      { t: 'action', a: 'tourner', scene: ILE, txt: 'Fais tourner l’île avec ton doigt.', oui: 'Bravo ! Tu vois toute l’île.' },
      { t: 'touche', txt: 'Touche le volcan.', bon: ['volcan'], aides: { mer: 'Ça, c’est la mer. Le volcan, c’est la grande montagne.', verdure: 'Ici, ce sont les arbres. Le volcan, c’est la grande montagne.', plage: 'Ça, c’est la plage. Le volcan, c’est la grande montagne.' }, aide: 'Le volcan, c’est la grande montagne, avec un trou en haut.', oui: 'Oui ! C’est le volcan.' },
      { t: 'touche', txt: 'Touche la mer.', bon: ['mer'], aide: 'La mer, c’est toute l’eau bleue autour de l’île.', oui: 'Oui ! La mer entoure l’île.' },
      { t: 'touche', txt: 'Touche les arbres.', bon: ['verdure'], aide: 'Les arbres sont verts. Ils poussent au pied du volcan.', oui: 'Oui ! Les arbres poussent au pied du volcan.' }
    ] },
    { titre: 'Je coupe le volcan', ico: 'coupe', pas: [
      { t: 'action', a: 'couper', scene: ILE, txt: 'Coupons le volcan en deux ! Appuie sur le gros bouton.', oui: 'Regarde ! On voit l’intérieur du volcan.' },
      { t: 'touche', txt: 'Touche le magma, tout en bas.', bon: ['chambre'], aide: 'Le magma est tout en bas : c’est la grande poche orange.', oui: 'Oui ! C’est le magma : de la roche fondue, très chaude.' },
      { t: 'touche', txt: 'Touche le chemin par où le magma monte.', bon: ['cheminee'], aide: 'Le chemin du magma monte tout droit, du bas jusqu’en haut du volcan.', oui: 'Oui ! Le magma monte par la cheminée.' },
      { t: 'touche', txt: 'Touche le trou, tout en haut du volcan.', bon: ['cratere'], aide: 'Le trou est tout en haut, au sommet de la montagne.', oui: 'Oui ! Ce trou s’appelle le cratère.' }
    ] },
    { titre: 'Je fais monter le magma', ico: 'monte', pas: [
      { t: 'action', a: 'pomper', scene: { ...COUPE, niveau: 0.06, eruption: null }, txt: 'Appuie, appuie ! Fais monter le magma.', oui: 'Bravo ! Le volcan entre en éruption !' },
      { t: 'dis', txt: 'Le magma sort du volcan. Dehors, on l’appelle la lave.' },
      { t: 'touche', txt: 'Touche la lave qui coule.', bon: ['lave'], aide: 'La lave est orange. Elle coule sur le volcan.', oui: 'Oui ! La lave coule sur les pentes du volcan.' }
    ] },
    { titre: 'Chaud ou froid ?', ico: 'chaud', pas: [
      chaudFroid({ ...ILE, eruption: 'effusive', coulees: 3, cam: 'coulee' }, 'coulee', 'La lave : c’est chaud ou c’est froid ?', 'c', 'Oui ! La lave est brûlante.', 'La lave est très, très chaude. Elle brille comme le feu.'),
      chaudFroid({ ...COUPE, cam: 'coupe' }, 'chambre', 'Et le magma, sous le volcan : chaud ou froid ?', 'c', 'Oui ! Le magma est brûlant, lui aussi.', 'Le magma est de la roche fondue. Il est très, très chaud.'),
      chaudFroid({ ...ILE, coulees: 3, froid: 1, deltas: 3, cam: 'delta' }, 'delta', 'La lave ne coule plus depuis très, très longtemps. Elle est devenue de la roche noire. Chaud ou froid, maintenant ?', 'f', 'Oui ! Elle a eu tout son temps pour refroidir. C’est de la roche dure.', 'Il s’est passé très, très longtemps : la lave a refroidi. C’est de la roche, maintenant.')
    ] },
    { titre: 'Lave, fumée, roche', ico: 'fumee', pas: [
      { t: 'touche', scene: { ...ILE, eruption: 'effusive', coulees: ['chaud', 'froid'], deltas: [0, 1] }, txt: 'Touche la lave.', bon: ['lave'], aides: { roche: 'Ça, c’est de la roche noire. La lave est orange et elle brille.', fumee: 'Ça, c’est la fumée. La lave est orange et elle coule.' }, aide: 'La lave est orange. Elle coule sur le volcan.', oui: 'Oui ! La lave est de la roche fondue qui coule.' },
      { t: 'touche', txt: 'Touche la fumée.', bon: ['fumee'], aide: 'La fumée monte dans le ciel, au-dessus du volcan.', oui: 'Oui ! Cette fumée, ce sont des gaz et des cendres que le volcan crache.' },
      { t: 'touche', txt: 'Touche la roche noire, au bord de la mer.', bon: ['roche'], aides: { lave: 'Ça, c’est la lave, encore chaude. La roche noire ne brille plus.' }, aide: 'La roche noire est au bord de la mer, là où la lave a refroidi.', oui: 'Oui ! C’est de la lave refroidie. Elle est devenue de la roche.' }
    ] },
    { titre: 'Les animaux à l’abri', ico: 'patte', pas: [
      { t: 'action', a: 'animaux', scene: { ...ILE, animaux: true }, txt: 'Le volcan gronde ! Trouve les cinq animaux et touche-les : ils iront à l’abri sur le bateau.', oui: 'Bravo ! Tous les animaux sont à l’abri. Quand un volcan se réveille, on s’en éloigne vite.' }
    ] },
    { titre: 'L’île grandit', ico: 'ile', pas: [
      { t: 'action', a: 'grandir', scene: ILE, txt: 'Touche le volcan pour faire couler la lave.', apres: ['La lave arrive dans la mer. Pschitt ! Elle refroidit et devient de la roche. Touche encore le volcan !', 'Encore de la roche ! Touche le volcan une dernière fois.'], oui: 'Tu as vu ? La lave refroidie a fait grandir l’île !' }
    ] },
    { titre: 'Trois roches du volcan', ico: 'roche', pas: [
      { t: 'action', a: 'flotter', scene: { vue: 'roches' }, txt: 'Touche chaque roche pour la mettre dans l’eau.', oui: 'Deux roches coulent, une roche flotte !' },
      { t: 'touche', txt: 'Touche la roche qui flotte.', bon: ['ponce'], aide: 'Regarde bien : une seule roche reste en haut de l’eau.', oui: 'Oui ! C’est la pierre ponce. Elle est pleine de petits trous, alors elle flotte.' },
      { t: 'touche', txt: 'Touche la roche noire qui brille.', bon: ['obsidienne'], aides: { basalte: 'Celle-ci est sombre, mais elle ne brille pas. Cherche celle qui brille comme du verre.' }, aide: 'Cherche la roche toute noire, qui brille comme du verre.', oui: 'Oui ! C’est l’obsidienne. Elle brille comme du verre.' }
    ] },
    { titre: 'Au cœur de la Terre', ico: 'terre', pas: [
      { t: 'action', a: 'ouvrirTerre', scene: { vue: 'terre', ouvert: false }, txt: 'Voici la Terre, notre planète. Touche-la pour l’ouvrir !', oui: 'La Terre est faite de couches, comme une pêche avec son noyau.' },
      { t: 'touche', txt: 'Touche la boule, tout au milieu.', bon: ['noyau_interne'], aides: { noyau_externe: 'Presque ! La boule est encore plus au milieu.' }, aide: 'La boule jaune est tout au milieu de la Terre.', oui: 'Oui ! C’est le noyau, le cœur de la Terre. Il est très, très chaud.' },
      { t: 'touche', txt: 'Touche le dessus de la Terre, là où nous vivons.', bon: ['croute'], aide: 'Nous vivons tout au-dessus, là où il y a la mer et les pays.', oui: 'Oui ! Nous vivons tout au-dessus, sur la croûte de la Terre.' }
    ] }
  ],

  // ------------------------------------------------------------------------------------------ 7 ans
  7: [
    { titre: 'Les parties du volcan', ico: 'coupe', pas: [
      { t: 'action', a: 'couper', scene: ILE, txt: 'Voici une île volcanique. Fais-la tourner avec ton doigt, puis coupe-la en deux pour voir ce qui se cache dessous.', oui: 'Voilà l’intérieur du volcan !' },
      avec(c('Comment s’appelle cette grande poche, sous le volcan ?',
        ['La chambre magmatique', 'Oui ! C’est le réservoir où le magma s’accumule, à quelques kilomètres sous le volcan.'],
        ['La cheminée', 'La cheminée est le conduit étroit qui monte vers le sommet. Ici, c’est le grand réservoir de magma.'],
        ['Le cratère', 'Le cratère est le creux tout en haut du volcan. Ici, on est en profondeur.']), { montre: 'chambre' }),
      avec(c('Et ce conduit qui monte jusqu’au sommet ?',
        ['La cheminée', 'Oui ! Le magma monte de la chambre magmatique jusqu’à la surface par la cheminée.'],
        ['Une coulée de lave', 'Une coulée, c’est de la lave qui descend sur les pentes, à l’extérieur. Ici, on est à l’intérieur du volcan.'],
        ['La chambre magmatique', 'La chambre magmatique est la grande poche, tout en bas. Ici, c’est le conduit qui en part.']), { montre: 'cheminee' }),
      avec(c('Comment s’appelle l’ouverture au sommet ?',
        ['Le cratère', 'Oui ! C’est par le cratère que sortent la lave, les gaz et les cendres.'],
        ['Le cône', 'Le cône, c’est la montagne tout entière. L’ouverture au sommet porte un autre nom.'],
        ['La cheminée', 'La cheminée est le conduit caché à l’intérieur. Elle débouche dans cette ouverture.']), { montre: 'cratere' }),
      avec(c('Et la montagne elle-même, bâtie éruption après éruption ?',
        ['Le cône volcanique', 'Oui ! Le cône est fait de couches de lave refroidie et de cendres, empilées à chaque éruption.'],
        ['La chambre magmatique', 'La chambre magmatique est la poche de magma, en profondeur. Ici, c’est la montagne.'],
        ['Le cratère', 'Le cratère n’est que le creux du sommet. Ici, on montre toute la montagne.']), { montre: 'cone' }),
      avec(c('Le volcan se réveille ! Comment appelle-t-on cette langue de roche fondue qui descend la pente ?',
        ['Une coulée de lave', 'Oui ! En refroidissant, la coulée durcit et ajoute une couche de roche au volcan.'],
        ['Un panache', 'Le panache, c’est le nuage de gaz et de cendres qui monte dans le ciel.'],
        ['Une cheminée', 'La cheminée est à l’intérieur du volcan. Ici, la roche fondue coule dehors.']), { montre: 'coulee', scene: { ...ILE, eruption: 'effusive', coulees: 2, cam: 'coulee' } })
    ] },
    { titre: 'Magma ou lave ?', ico: 'monte', pas: [
      { t: 'action', a: 'pression', scene: { ...COUPE, niveau: 0.06, eruption: null }, txt: 'Dans la chambre, le magma contient des gaz, comme une bouteille de soda. Garde le doigt sur le bouton pour faire monter la pression !', oui: 'Éruption ! Les gaz ont poussé le magma jusqu’à la sortie.' },
      c('Pourquoi le magma monte-t-il vers la surface ?',
        ['Il est plus léger que les roches autour, et ses gaz le poussent', 'Oui ! Comme une bulle dans l’eau, le magma, plus léger, remonte. Près de la surface, ses gaz se dilatent et le chassent dehors.'],
        ['Il est aspiré par le ciel', 'Rien n’aspire le magma. La poussée vient d’en bas : le magma est plus léger que les roches, et ses gaz se dilatent.'],
        ['Il est plus lourd que les roches autour', 'S’il était plus lourd, il resterait au fond. Il monte justement parce qu’il est plus léger.']),
      c('Sous terre, la roche fondue s’appelle le magma. Et une fois sortie du volcan ?',
        ['La lave', 'Oui ! Magma à l’intérieur, lave à l’extérieur.'],
        ['Le basalte', 'Le basalte est une roche dure : c’est de la lave déjà refroidie.'],
        ['La cendre', 'Les cendres sont de minuscules morceaux de roche projetés par le volcan.']),
      c('Quelle est la température d’une lave qui coule ?',
        ['Environ 1 000 °C', 'Oui ! Entre 700 et 1 200 °C selon les volcans. L’eau, elle, bout à 100 °C seulement !'],
        ['100 °C, comme l’eau qui bout', 'Bien plus ! À 100 °C, la roche reste parfaitement dure.'],
        ['Un million de degrés', 'Beaucoup moins ! Même le centre de la Terre ne dépasse pas quelques milliers de degrés.'])
    ] },
    { titre: 'Ça coule ou ça explose ?', ico: 'volcan', pas: [
      { t: 'action', a: 'deuxLaves', scene: ILE, txt: 'Tous les volcans n’ont pas la même lave. Essaie les deux !',
        fluide: 'Lave fluide : les gaz s’échappent facilement. La lave coule en longues coulées. C’est un volcan effusif : on dit aussi un « volcan rouge ».',
        pateuse: 'Lave pâteuse : les gaz restent coincés, la pression monte… et tout explose ! Cendres et roches sont projetées très haut. C’est un volcan explosif : on dit aussi un « volcan gris ».' },
      tri('De longues coulées de lave descendent les pentes. C’est…', 'e', 'Oui ! La lave fluide s’écoule : c’est un volcan effusif.', 'Quand la lave coule en longues coulées, elle est fluide : c’est un volcan effusif.'),
      tri('Un énorme panache de cendres monte à des kilomètres dans le ciel. C’est…', 'x', 'Oui ! Le panache de cendres est la marque des volcans explosifs.', 'Un grand panache de cendres vient d’une explosion : c’est un volcan explosif.'),
      tri('Sa lave est épaisse et pâteuse : les gaz ne peuvent pas s’en échapper. C’est…', 'x', 'Oui ! Les gaz piégés font monter la pression, jusqu’à l’explosion.', 'Avec une lave pâteuse, les gaz restent piégés et la pression monte : le volcan explose.'),
      tri('Le piton de la Fournaise, sur l’île de La Réunion, émet souvent de longues coulées de lave fluide. C’est…', 'e', 'Oui ! C’est l’un des volcans les plus actifs du monde, et un volcan effusif.', 'De longues coulées de lave fluide : c’est un volcan effusif.'),
      c('Lequel est le plus dangereux pour ceux qui vivent tout près ?',
        ['Le volcan explosif', 'Oui ! Ses nuages brûlants de cendres et de gaz dévalent les pentes très vite. Heureusement, les volcanologues surveillent les volcans pour prévenir les habitants à temps.'],
        ['Le volcan effusif', 'Une coulée de lave avance souvent lentement : on a le temps de s’éloigner. Les explosions, elles, sont soudaines et violentes.'])
    ] },
    { titre: 'L’île grandit', ico: 'ile', pas: [
      { t: 'action', a: 'grandir', scene: ILE, txt: 'Touche le volcan pour faire couler la lave, et observe bien le rivage.', apres: ['La lave atteint la mer : l’eau la refroidit dans un nuage de vapeur. Recommence !', 'Le rivage avance encore. Une dernière coulée !'], oui: 'Coulée après coulée, la lave refroidie a agrandi l’île.' },
      c('Que devient la lave quand elle touche l’eau ?',
        ['Elle refroidit et durcit : elle devient de la roche', 'Oui ! L’eau lui prend sa chaleur et se change en vapeur. La lave, elle, durcit.'],
        ['Elle fond dans l’eau, comme du sucre', 'La lave ne se dissout pas. L’eau lui prend sa chaleur, et elle durcit en roche.'],
        ['Elle fait bouillir toute la mer', 'Seule l’eau toute proche se change en vapeur. La mer est bien trop grande !']),
      c('Comment une île volcanique est-elle née ?',
        ['Les coulées se sont empilées depuis le fond de la mer, jusqu’à dépasser la surface', 'Oui ! Éruption après éruption, souvent pendant des centaines de milliers d’années, parfois des millions. Les îles d’Hawaï et La Réunion sont nées ainsi.'],
        ['Un morceau de continent s’est détaché', 'Certaines îles sont nées ainsi, mais pas les îles volcaniques : elles sont bâties par leur propre lave.'],
        ['Le vent a apporté du sable', 'Du sable ne suffirait pas à bâtir une telle montagne. Ici, tout est fait de lave refroidie.']),
      c('Sur une coulée refroidie, qu’est-ce qui s’installe en premier ?',
        ['Des lichens, des mousses et des fougères', 'Oui ! En vivant et en mourant sur la roche, ils fabriquent peu à peu de la terre. Plus tard, les arbres pourront pousser.'],
        ['De grands arbres', 'Les arbres ont besoin de terre. Il faut d’abord que les lichens et les mousses s’installent sur la roche nue.'],
        ['Plus rien, jamais', 'Si ! Avec le temps, la roche volcanique donne même des sols très fertiles.'])
    ] },
    { titre: 'Trois roches volcaniques', ico: 'roche', pas: [
      { t: 'action', a: 'flotter', scene: { vue: 'roches' }, txt: 'Voici trois roches nées du volcan. Touche-les une à une pour les plonger dans l’eau.', oui: 'Deux roches ont coulé… et une flotte !' },
      { t: 'touche', txt: 'Touche la roche qui flotte.', bon: ['ponce'], aide: 'Observe bien : une seule roche est restée à la surface de l’eau.', oui: 'C’est la pierre ponce. Elle vient d’une lave pleine de bulles de gaz, projetée lors d’une éruption explosive. Refroidie, elle est si pleine de trous qu’elle est plus légère que l’eau.' },
      avec(c('Cette roche noire brille comme du verre. C’est…',
        ['L’obsidienne', 'Oui ! C’est un verre naturel : de la lave refroidie si vite que les cristaux n’ont pas eu le temps de se former. Ses éclats coupent : les humains de la préhistoire en faisaient des outils.'],
        ['Le basalte', 'Le basalte est sombre lui aussi, mais mat : il ne brille pas comme du verre.'],
        ['La pierre ponce', 'La pierre ponce est claire et pleine de trous. Celle-ci est noire et lisse.']), { montre: 'obsidienne' }),
      avec(c('Celle-ci est sombre, dense et lourde. C’est la roche volcanique la plus répandue sur Terre.',
        ['Le basalte', 'Oui ! Le basalte est de la lave fluide refroidie. Le fond des océans en est fait.'],
        ['L’obsidienne', 'L’obsidienne brille comme du verre. Celle-ci est mate, avec de tout petits trous.'],
        ['La pierre ponce', 'La pierre ponce est claire et légère. Celle-ci est sombre et lourde : elle a coulé.']), { montre: 'basalte' }),
      c('Pourquoi la pierre ponce flotte-t-elle ?',
        ['Elle est pleine de bulles de gaz piégées', 'Oui ! Des milliers de petites bulles, restées prisonnières quand la lave a durci.'],
        ['Elle contient un seul grand vide, comme un ballon', 'Pas un seul vide, mais des milliers de petites bulles, comme dans une éponge.'],
        ['Elle est faite de bois', 'C’est bien une roche ! Mais elle est remplie de petites bulles de gaz.'])
    ] },
    { titre: 'Les couches de la Terre', ico: 'terre', pas: [
      { t: 'action', a: 'ouvrirTerre', scene: { vue: 'terre', ouvert: false }, txt: 'D’où vient le magma ? Descendons sous nos pieds. Touche la Terre pour l’ouvrir.', oui: 'La Terre est faite de quatre grandes couches.' },
      { t: 'dis', montre: 'croute', txt: 'La croûte : la mince couche de roche dure sur laquelle nous vivons, épaisse de 5 à 70 km. À l’échelle de la Terre, c’est aussi fin que la peau d’une pomme. (Sur ce modèle, elle est dessinée plus épaisse, pour qu’on la voie.)' },
      { t: 'dis', montre: 'manteau', txt: 'Le manteau : la couche la plus épaisse, près de 2 900 km. Une roche brûlante, mais solide.' },
      { t: 'dis', montre: 'noyau_externe', txt: 'Le noyau externe : du fer et du nickel fondus. C’est la seule couche liquide.' },
      { t: 'dis', montre: 'noyau_interne', txt: 'Le noyau interne : une boule de fer et de nickel, solide, de 1 220 km de rayon. Il y fait plus de 5 000 °C !' },
      avec(c('Quelle est cette couche ?', ['Le manteau', 'Oui ! Le manteau est la couche la plus épaisse.'], ['La croûte', 'La croûte est la fine couche tout au-dessus.'], ['Le noyau externe', 'Le noyau externe est plus profond, autour de la boule centrale.']), { montre: 'manteau' }),
      avec(c('Et celle-ci ?', ['Le noyau externe', 'Oui ! Le noyau externe entoure le noyau interne.'], ['Le manteau', 'Le manteau est au-dessus, juste sous la croûte.'], ['Le noyau interne', 'Le noyau interne est la boule, tout au centre.']), { montre: 'noyau_externe' }),
      avec(c('Et cette fine couche, tout au-dessus ?', ['La croûte', 'Oui ! La croûte porte les continents et les océans.'], ['Le manteau', 'Le manteau est juste en dessous, bien plus épais.'], ['Le noyau interne', 'Le noyau interne est tout au centre de la Terre.']), { montre: 'croute' }),
      { t: 'ordre', txt: 'Du dessus jusqu’au centre : touche les quatre couches dans l’ordre.', suite: ['croute', 'manteau', 'noyau_externe', 'noyau_interne'], aide: 'On part du dessus, là où nous vivons, et on descend couche après couche jusqu’au centre.', oui: 'Croûte, manteau, noyau externe, noyau interne : tu connais la Terre jusqu’au centre !' }
    ] },
    { titre: 'Solide ou liquide ?', ico: 'goutte', pas: [
      avec(etatCouche('croute', 'La croûte est-elle solide ou liquide ?', 's', 'Oui ! De la roche dure : c’est elle qui nous porte, sous nos pieds.', 'La croûte, c’est le sol sur lequel nous marchons : de la roche dure.'), { scene: TERRE }),
      etatCouche('manteau', 'Et le manteau ?', 's', 'Oui, bien vu ! Le manteau est fait de roche solide. Elle est si chaude qu’elle se déforme très lentement, mais elle n’est pas liquide. Le magma ne se forme qu’à quelques endroits.', 'C’est le piège ! Le manteau est fait de roche solide. Elle est si chaude qu’elle se déforme très lentement, mais elle n’est pas liquide. Le magma ne se forme qu’à quelques endroits.'),
      etatCouche('noyau_externe', 'Et le noyau externe ?', 'l', 'Oui ! Du métal fondu, qui tourbillonne. Ses mouvements créent le champ magnétique de la Terre, celui qui oriente les boussoles.', 'Le noyau externe est la seule couche liquide : du fer et du nickel fondus.'),
      etatCouche('noyau_interne', 'Et le noyau interne, tout au centre ?', 's', 'Oui ! Il y fait plus de 5 000 °C, mais la pression est si énorme qu’elle garde le métal solide.', 'On pourrait le croire, car il y fait plus de 5 000 °C. Mais la pression y est si énorme qu’elle garde le métal solide.'),
      c('Quelle température fait-il au centre de la Terre ?',
        ['Plus de 5 000 °C, à peu près comme à la surface du Soleil', 'Oui ! Le cœur de la Terre est aussi chaud que la surface du Soleil.'],
        ['100 °C', 'Bien plus ! Même la lave d’un volcan atteint déjà 1 000 °C.'],
        ['0 °C', 'Au contraire : plus on descend dans la Terre, plus il fait chaud.']),
      c('Quelle distance nous sépare du centre de la Terre ?',
        ['Environ 6 400 km', 'Oui ! 6 371 km en moyenne : c’est le rayon de la Terre.'],
        ['Environ 100 km', 'À 100 km de profondeur, on a seulement traversé la croûte et un tout petit peu de manteau.'],
        ['Un million de km', 'C’est bien trop : la Lune elle-même n’est qu’à 384 000 km de nous.']),
      c('Jusqu’où les humains ont-ils réussi à creuser ?',
        ['Environ 12 km : même pas toute la croûte', 'Oui ! Alors, comment connaît-on l’intérieur de la Terre ? Grâce aux ondes des séismes : elles la traversent et changent de vitesse et de direction selon les couches.'],
        ['Jusqu’au manteau', 'Pas encore ! Le forage le plus profond s’est arrêté à 12 km environ, toujours dans la croûte.'],
        ['Jusqu’au noyau', 'Impossible : il faudrait creuser 2 900 km, dans une chaleur et une pression énormes.'])
    ] },
    { titre: 'Les plaques bougent', ico: 'plaques', pas: [
      { t: 'dis', scene: { vue: 'plaques', plaques: 'repos' }, txt: 'La croûte et le haut du manteau forment une coque rigide, découpée en grandes plaques, comme un puzzle. Ces plaques bougent très lentement, entraînées par les lents mouvements du manteau.' },
      { t: 'action', a: 'plaques', txt: 'Deux plaques peuvent bouger de trois façons. Essaie-les toutes !',
        ecart: 'Les plaques s’écartent : du magma monte dans l’ouverture, refroidit et fabrique de la croûte neuve. C’est ce qui se passe au fond de l’océan Atlantique.',
        rapproche: 'Les plaques se rapprochent : les roches se plissent et se soulèvent. Ainsi sont nées des chaînes de montagnes comme l’Himalaya ou les Alpes.',
        coulisse: 'Les plaques coulissent l’une contre l’autre. Elles se bloquent, puis lâchent d’un coup : c’est un séisme.' },
      c('À quelle vitesse les plaques bougent-elles ?',
        ['Quelques centimètres par an, comme les ongles qui poussent', 'Oui ! C’est très lent, mais en des millions d’années, cela ouvre des océans et soulève des montagnes.'],
        ['Quelques mètres par jour', 'Bien moins vite : on verrait les continents se déplacer ! Elles avancent de quelques centimètres par an.'],
        ['Elles ne bougent pas', 'Si ! Très lentement : quelques centimètres par an. On le mesure avec des satellites.']),
      c('Quand deux plaques se rapprochent, que peut-il se former ?',
        ['Une chaîne de montagnes', 'Oui ! Les roches, serrées entre les deux plaques, se plissent et s’élèvent. Parfois aussi, une plaque plonge sous l’autre, et des volcans naissent au-dessus.'],
        ['Un océan tout neuf', 'Un océan s’ouvre au contraire quand deux plaques s’écartent.'],
        ['Rien du tout', 'Si : les roches sont serrées, elles se plissent et se soulèvent.']),
      c('Où trouve-t-on la plupart des volcans et des séismes ?',
        ['Au bord des plaques', 'Oui ! Autour de l’océan Pacifique, il y en a tant qu’on parle de « ceinture de feu ».'],
        ['Au milieu des plaques', 'Il y en a quelques-uns, comme à Hawaï ou à La Réunion. Mais la plupart sont au bord des plaques.'],
        ['Seulement aux pôles', 'Non : il y en a sur toute la Terre, surtout là où deux plaques se touchent.'])
    ] },
    { titre: 'La terre tremble', ico: 'onde', pas: [
      { t: 'action', a: 'seisme', scene: { vue: 'plaques', plaques: 'repos' }, txt: 'Ces deux plaques voudraient coulisser, mais elles sont coincées l’une contre l’autre. Garde le doigt sur le bouton : les roches se tendent…', oui: 'Crac ! Les roches ont lâché d’un coup et le sol tremble : c’est un séisme, ou tremblement de terre.' },
      c('Qu’est-ce qui provoque la plupart des séismes ?',
        ['Des roches sous tension qui cassent ou glissent d’un coup', 'Oui ! La cassure le long de laquelle les roches glissent s’appelle une faille.'],
        ['Un vent très fort', 'Le vent souffle à la surface. Les séismes, eux, viennent des profondeurs de la Terre.'],
        ['Les vagues de la mer', 'C’est l’inverse : ce sont parfois les séismes qui soulèvent de grandes vagues.']),
      c('Avec quel appareil enregistre-t-on les séismes ?',
        ['Un sismographe', 'Oui ! Il enregistre les plus petites vibrations du sol, même celles qu’on ne sent pas.'],
        ['Un thermomètre', 'Le thermomètre mesure la température, pas les vibrations du sol.'],
        ['Un télescope', 'Le télescope sert à regarder les étoiles.']),
      c('Un séisme sous la mer peut déclencher…',
        ['Un tsunami : de très grandes vagues', 'Oui ! Le fond de la mer bouge d’un coup et pousse l’eau. Les vagues partent très vite et grandissent en arrivant près des côtes.'],
        ['Une éclipse', 'Une éclipse, c’est la Lune qui passe devant le Soleil : rien à voir avec les séismes.'],
        ['Un arc-en-ciel', 'L’arc-en-ciel vient de la pluie et du soleil.']),
      c('La terre tremble et tu es dans une maison. Que fais-tu ?',
        ['Je m’abrite sous une table solide et je protège ma tête', 'Oui ! Loin des fenêtres. On attend la fin des secousses, puis on sort calmement.'],
        ['Je cours dans l’escalier', 'Pendant les secousses, on peut tomber dans l’escalier et des objets peuvent chuter. On s’abrite d’abord.'],
        ['Je prends l’ascenseur', 'Jamais l’ascenseur : il peut se bloquer. On s’abrite d’abord sous un meuble solide.'])
    ] }
  ]
};
