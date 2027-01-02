/* Noël autour du monde : le jeu.
 * Un globe à faire tourner (projection orthographique sur un canvas), un ballon ou un traîneau qui vole d'étape en étape,
 * une carte de découverte et un timbre par étape. Rien n'est envoyé nulle part : la progression reste dans localStorage. */
(() => {
  'use strict';
  const $ = s => document.querySelector(s);
  const D = Math.PI / 180;
  const { animaux, objets, vehicules, divers } = window.DESSINS;
  const mouvement = matchMedia('(prefers-reduced-motion: reduce)');
  let reduit = mouvement.matches;
  mouvement.addEventListener && mouvement.addEventListener('change', e => { reduit = e.matches; });

  /* ======================= Les voyages ======================= */
  const DEPART = { lat: 48.9, lon: 2.3 };

  // 4 ans : un animal par grande région. Chaque position est vérifiée au chargement (voir verifier()).
  const VOYAGE4 = [
    { id: 'renne', animal: 'renne', le: 'le renne', lat: 66.5, lon: 25.7, dans: 'Finlande', fond: '#cfe9ff', lieu: 'La Laponie', genre: 'noel', fete: 'Le pays de la neige',
      recit: 'Voici la Laponie, tout au nord. Il y a beaucoup de neige et beaucoup de rennes. En Finlande, on raconte que le Père Noël habite ici.',
      objet: 'grelot', nomObjet: 'Un grelot', teinte: '#d9efff' },
    { id: 'ours', animal: 'ours', le: "l'ours blanc", lat: 76, lon: -66, dans: null, fond: '#8fd3ff', lieu: "L'Arctique", genre: 'nature', fete: 'Tout en haut du globe',
      recit: "Voici l'Arctique, tout en haut du globe. La mer est gelée. Ici, en décembre, il fait nuit toute la journée !",
      objet: 'flocon', nomObjet: 'Un flocon', teinte: '#24408f' },
    { id: 'panda', animal: 'panda', le: 'le panda', lat: 31, lon: 103, dans: 'Chine', fond: '#bfeccb', lieu: 'La Chine', genre: 'autre', fete: 'Le Nouvel An chinois',
      recit: "Voici la Chine. Ici, la plus grande fête, c'est le Nouvel An chinois. Il arrive un peu plus tard dans l'hiver. On accroche des lanternes rouges.",
      objet: 'lanterne', nomObjet: 'Une lanterne rouge', teinte: '#ffe9b8' },
    { id: 'elephant', animal: 'elephant', le: "l'éléphant", lat: 20, lon: 78, dans: 'Inde', fond: '#ffd9a8', lieu: "L'Inde", genre: 'autre', fete: 'Diwali, la fête des lumières',
      recit: "Voici l'Inde. Ici, une très grande fête s'appelle Diwali, la fête des lumières. Elle a lieu en automne. On allume plein de petites lampes.",
      objet: 'diya', nomObjet: 'Une petite lampe', teinte: '#3b2a7a' },
    { id: 'kangourou', animal: 'kangourou', le: 'le kangourou', lat: -25, lon: 134, dans: 'Australie', fond: '#ffe08a', lieu: "L'Australie", genre: 'noel', fete: 'Noël en été',
      recit: "Voici l'Australie. Ici, en décembre, c'est l'été ! Beaucoup de familles fêtent Noël dehors, et même à la plage.",
      objet: 'coquillage', nomObjet: 'Un coquillage', teinte: '#bfeaf5' },
    { id: 'manchot', animal: 'manchot', le: 'le manchot', lat: -73, lon: 10, dans: 'Antarctique', fond: '#bfe6ff', lieu: "L'Antarctique", genre: 'nature', fete: 'Tout en bas du globe',
      recit: "Voici l'Antarctique, tout en bas du globe. Il y a de la glace partout. Ici, en décembre, le soleil ne se couche pas !",
      objet: 'iceberg', nomObjet: 'Un iceberg', teinte: '#bfe6ff' },
    { id: 'girafe', animal: 'girafe', le: 'la girafe', lat: -1, lon: 37.5, dans: 'Kenya', fond: '#c9eeb4', lieu: 'La savane', genre: 'noel', fete: 'Noël au Kenya',
      recit: 'Voici la savane, au Kenya, en Afrique. Il fait chaud. À Noël, beaucoup de familles se retrouvent pour un grand repas.',
      objet: 'acacia', nomObjet: 'Un acacia', teinte: '#ffe2b0' },
    { id: 'ara', animal: 'ara', le: 'le perroquet', lat: -5, lon: -60, dans: 'Brésil', fond: '#b4f0dc', lieu: "L'Amazonie", genre: 'noel', fete: 'Noël au Brésil',
      recit: "Voici la grande forêt d'Amazonie, au Brésil. Ici aussi, Noël tombe en été. Le Père Noël s'appelle Papai Noel.",
      objet: 'plume', nomObjet: 'Une plume', teinte: '#d9f5c9' },
  ];

  // 7 ans : douze pays. Les indices 1 à 3 s'ajoutent à la boussole (calculée, elle).
  const VOYAGE7 = [
    { id: 'allemagne', pays: 'Allemagne', le: "l'Allemagne", lat: 51, lon: 10, avant: [['continent', 'EU']], genre: 'noel', fete: 'Les marchés de Noël',
      indices: ["C'est un voisin de la France, du côté où le soleil se lève.", 'Ses autres voisins : la Pologne à l\'est, le Danemark au nord.', 'Au nord, il touche deux mers : la mer du Nord et la mer Baltique.'],
      recit: "En décembre, les marchés de Noël illuminent les villes d'Allemagne. Le calendrier de l'Avent est né ici, il y a plus de cent ans. Et le 6 décembre, saint Nicolas apporte des friandises aux enfants.",
      objet: 'calendrier', nomObjet: "Un calendrier de l'Avent", teinte: '#ffe9b8' },
    { id: 'suede', pays: 'Suède', le: 'la Suède', lat: 62, lon: 15, genre: 'noel', fete: 'La Sainte-Lucie',
      indices: ['Il faut traverser la mer Baltique.', "Ses voisins : la Norvège à l'ouest, la Finlande à l'est.", "C'est un long pays étiré du sud au nord, en Scandinavie."],
      recit: "Le 13 décembre, la Suède fête la Sainte-Lucie, une fête de la lumière au cœur de l'hiver. Des enfants habillés de blanc chantent en cortège, et une jeune fille porte une couronne de bougies. On mange des brioches au safran.",
      objet: 'couronne', nomObjet: 'Une couronne de bougies', teinte: '#24408f' },
    { id: 'egypte', pays: 'Égypte', le: "l'Égypte", lat: 27, lon: 30, avant: [['continent', 'AF']], genre: 'autre', fete: "L'Aïd et le Noël copte",
      indices: ['Il faut traverser toute l\'Europe, puis la mer Méditerranée.', "Ses voisins : la Libye à l'ouest, le Soudan au sud.", "C'est le coin nord-est de l'Afrique. Un très long fleuve, le Nil, le traverse."],
      recit: "En Égypte, la plupart des habitants sont musulmans. Leurs grandes fêtes sont les deux Aïd : leur date suit la lune et change chaque année. Pendant le mois du ramadan, on allume des lanternes appelées fanous. Les chrétiens coptes, eux, fêtent Noël le 7 janvier.",
      objet: 'fanous', nomObjet: 'Une lanterne fanous', teinte: '#3b2a7a' },
    { id: 'ethiopie', pays: 'Éthiopie', le: "l'Éthiopie", lat: 9, lon: 39.5, genre: 'noel', fete: 'Genna, le 7 janvier',
      indices: ["C'est dans l'est de l'Afrique, un peu au-dessus de l'équateur.", "Ses voisins : le Soudan à l'ouest, le Kenya au sud, la Somalie à l'est.", "C'est dans la Corne de l'Afrique, cette pointe tournée vers l'est. Le pays ne touche pas la mer."],
      recit: "En Éthiopie, Noël s'appelle Genna et se fête le 7 janvier, car le calendrier éthiopien n'est pas le même que le nôtre. Beaucoup de gens s'habillent de blanc pour aller à l'église. Genna, c'est aussi le nom d'un jeu de crosse qui ressemble au hockey.",
      objet: 'crosse', nomObjet: 'Une crosse de genna', teinte: '#d9f5c9' },
    { id: 'inde', pays: 'Inde', le: "l'Inde", lat: 22, lon: 79, avant: [['ocean', 'IND'], ['continent', 'AS']], genre: 'autre', fete: 'Diwali, la fête des lumières',
      indices: ["Un océan porte son nom : l'océan Indien.", "Ses voisins : le Pakistan à l'ouest, le Népal et la Chine au nord.", "C'est un grand triangle qui pointe vers le sud, sous les montagnes de l'Himalaya."],
      recit: "En Inde, la grande fête des lumières s'appelle Diwali. Elle a lieu en octobre ou en novembre : on allume des petites lampes à huile, les diyas. Noël aussi est fêté, par les chrétiens, qui sont une petite partie des habitants.",
      objet: 'diya', nomObjet: 'Une diya', teinte: '#3b2a7a' },
    { id: 'chine', pays: 'Chine', le: 'la Chine', lat: 35, lon: 103, genre: 'autre', fete: 'Le Nouvel An chinois',
      indices: ["C'est de l'autre côté de l'Himalaya.", "Ses voisins : la Mongolie et la Russie au nord, l'Inde au sud-ouest.", "C'est le plus grand pays de l'est de l'Asie."],
      recit: "En Chine, la plus grande fête de l'année est le Nouvel An chinois, qu'on appelle aussi la fête du Printemps. Elle tombe en janvier ou en février. On décore tout en rouge et les enfants reçoivent des enveloppes rouges porte-bonheur.",
      objet: 'enveloppe', nomObjet: 'Une enveloppe rouge', teinte: '#ffe9b8' },
    { id: 'japon', pays: 'Japon', le: 'le Japon', lat: 36, lon: 138, genre: 'autre', fete: 'Les 108 coups de cloche',
      indices: ["Va jusqu'au bord de l'océan Pacifique.", "Pas de voisin collé : ce sont des îles. En face, de l'autre côté de la mer : la Corée et la Russie.", "Ses îles dessinent un arc allongé, tout à l'est de l'Asie."],
      recit: "Au Japon, le 25 décembre n'est pas un jour férié. La grande fête, c'est le Nouvel An. Le soir du 31 décembre, les cloches des temples sonnent 108 fois pour accueillir la nouvelle année.",
      objet: 'cloche', nomObjet: 'Une cloche de temple', teinte: '#ffd9d0' },
    { id: 'philippines', pays: 'Philippines', le: 'les Philippines', lat: 16.5, lon: 121.3, genre: 'noel', fete: 'Les étoiles parol',
      indices: ['Redescends vers les mers chaudes.', "Ce sont des îles : au nord, Taïwan ; au sud, l'Indonésie et la Malaisie.", "Plus de sept mille îles, entre la mer de Chine et l'océan Pacifique."],
      recit: "Aux Philippines, Noël est une très grande fête. Du 16 au 24 décembre, beaucoup de familles vont à la messe avant le lever du jour : c'est Simbang Gabi. Les maisons se couvrent de lanternes en forme d'étoile, les parols.",
      objet: 'parol', nomObjet: 'Un parol', teinte: '#24408f', sont: true },
    { id: 'australie', pays: 'Australie', le: "l'Australie", lat: -25, lon: 134, avant: [['continent', 'OC']], genre: 'noel', fete: 'Noël en plein été', saison: 2,
      indices: ["On passe l'équateur : cap sur l'autre moitié de la Terre !", "C'est une île immense. Tout près, au nord : l'Indonésie et la Papouasie-Nouvelle-Guinée.", "Là-bas, décembre est en été : c'est dans l'hémisphère Sud."],
      recit: "L'Australie est dans l'hémisphère Sud : les saisons y sont inversées. En décembre, c'est l'été et ce sont les grandes vacances ! Beaucoup de familles fêtent Noël dehors, autour d'un pique-nique ou à la plage.",
      objet: 'coquillage', nomObjet: 'Un coquillage', teinte: '#bfeaf5' },
    { id: 'mexique', pays: 'Mexique', le: 'le Mexique', lat: 23, lon: -102, avant: [['ocean', 'PAC'], ['continent', 'AN']], genre: 'noel', fete: 'Las Posadas',
      indices: ["Il faut traverser tout l'océan Pacifique.", 'Ses voisins : les États-Unis au nord, le Guatemala au sud.', "D'un côté l'océan Pacifique, de l'autre le golfe du Mexique."],
      recit: "Au Mexique, du 16 au 24 décembre, on fête Las Posadas : chaque soir, voisins et amis vont de maison en maison en chantant. Puis les enfants cassent une piñata en forme d'étoile à sept pointes, pleine de fruits et de bonbons.",
      objet: 'pinata', nomObjet: 'Une piñata', teinte: '#bfeaf5' },
    { id: 'bresil', pays: 'Brésil', le: 'le Brésil', lat: -10, lon: -52, avant: [['continent', 'AM']], genre: 'noel', fete: 'Le réveillon en blanc', saison: 2,
      indices: ["On repasse l'équateur.", "Il touche presque tous les pays d'Amérique du Sud : le Pérou à l'ouest, l'Argentine au sud…", "C'est le plus grand pays d'Amérique du Sud, dans l'hémisphère Sud : Noël y tombe en été."],
      recit: "Au Brésil aussi, Noël tombe en été, et le Père Noël s'appelle Papai Noel. Le soir du 31 décembre, à Rio de Janeiro, une foule habillée de blanc regarde un immense feu d'artifice sur la plage.",
      objet: 'feu', nomObjet: "Un feu d'artifice", teinte: '#ffe9b8' },
    { id: 'canada', pays: 'Canada', le: 'le Canada', lat: 57, lon: -100, genre: 'noel', fete: 'Le courrier du Père Noël',
      indices: ['Remonte tout en haut du continent américain.', 'Un seul grand voisin : les États-Unis, au sud.', "C'est le deuxième plus grand pays du monde. Il touche trois océans."],
      recit: "Au Canada, l'hiver est long et très enneigé. La poste canadienne a donné une adresse au Père Noël, avec un drôle de code postal : H0H 0H0. Chaque année, il répond à un très grand nombre de lettres d'enfants !",
      objet: 'lettre', nomObjet: 'Une lettre', teinte: '#d9efff' },
  ];

  const CONTINENTS = {
    EU: { nom: 'Europe', le: "l'Europe", ref: [50, 15], indice: "C'est le continent où se trouve la France." },
    AF: { nom: 'Afrique', le: "l'Afrique", ref: [5, 20], indice: "C'est le grand continent au sud de l'Europe, de l'autre côté de la mer Méditerranée." },
    AS: { nom: 'Asie', le: "l'Asie", ref: [40, 90], indice: "C'est le plus grand des continents, à l'est de l'Europe." },
    OC: { nom: 'Océanie', le: "l'Océanie", ref: [-25, 135], indice: "C'est le continent des îles, dans l'hémisphère Sud. La plus grande est l'Australie." },
    AN: { nom: 'Amérique du Nord', le: "l'Amérique du Nord", ref: [45, -100], indice: "C'est de l'autre côté de l'océan Pacifique, au nord de l'équateur." },
    AM: { nom: 'Amérique du Sud', le: "l'Amérique du Sud", ref: [-15, -58], indice: "C'est sous l'Amérique du Nord, de l'autre côté de l'équateur." },
    AQ: { nom: 'Antarctique', le: "l'Antarctique", ref: [-85, 0] },
  };
  const OCEANS = {
    IND: { nom: 'océan Indien', le: "l'océan Indien", ref: [-20, 80], indice: "Il s'étend entre l'Afrique, l'Asie et l'Australie." },
    PAC: { nom: 'océan Pacifique', le: "l'océan Pacifique", ref: [0, -150], indice: "C'est le plus grand océan du monde, entre l'Asie et l'Amérique." },
    ATL: { nom: 'océan Atlantique', le: "l'océan Atlantique", ref: [25, -40], indice: "Il sépare l'Amérique de l'Europe et de l'Afrique." },
    ARC: { nom: 'océan Arctique', le: "l'océan Arctique", ref: [88, 0] },
    AUS: { nom: 'océan Austral', le: "l'océan Austral", ref: [-65, 0] },
  };
  const GENRES = { noel: 'Noël', autre: 'Une autre grande fête', nature: 'Au bout du monde' };

  // grands.js : le grand tour (série 9) et les premiers pas (série 3) ; absent, le jeu garde ses deux voyages d'origine
  const G = window.GRANDS || { VOYAGE3: [], VOYAGE9: [], FIGURES: {}, NIVEAUX: { 4: [], 7: [] } };
  const VOYAGES = { 3: G.VOYAGE3, 4: VOYAGE4, 7: VOYAGE7, 9: G.VOYAGE9 };

  /* ======================= Géométrie ======================= */
  const vec = (lat, lon) => { const c = Math.cos(lat * D); return [c * Math.cos(lon * D), c * Math.sin(lon * D), Math.sin(lat * D)]; };
  const geo = v => ({ lat: Math.asin(Math.max(-1, Math.min(1, v[2]))) / D, lon: Math.atan2(v[1], v[0]) / D });
  const angle = (a, b) => Math.acos(Math.max(-1, Math.min(1, a[0] * b[0] + a[1] * b[1] + a[2] * b[2])));
  const slerp = (a, b, t) => {
    const w = angle(a, b); if (w < 1e-6) return a.slice();
    const s = Math.sin(w), ka = Math.sin((1 - t) * w) / s, kb = Math.sin(t * w) / s;
    return [a[0] * ka + b[0] * kb, a[1] * ka + b[1] * kb, a[2] * ka + b[2] * kb];
  };
  const dLon = (de, vers) => { let d = (vers - de) % 360; if (d > 180) d -= 360; if (d < -180) d += 360; return d; };
  // cap « de carte » (loxodromie) : celui qu'un enfant lit sur le globe, nord en haut
  const cap = (a, b) => {
    const psi = lat => Math.log(Math.tan(Math.PI / 4 + Math.max(-85, Math.min(85, lat)) * D / 2));
    return (Math.atan2(dLon(a.lon, b.lon) * D, psi(b.lat) - psi(a.lat)) / D + 360) % 360;
  };
  const VENTS = [['nord', 'au nord'], ['nord-est', 'au nord-est'], ['est', "à l'est"], ['sud-est', 'au sud-est'], ['sud', 'au sud'], ['sud-ouest', 'au sud-ouest'], ['ouest', "à l'ouest"], ['nord-ouest', 'au nord-ouest']];
  const vent = degres => VENTS[Math.round(degres / 45) % 8];

  /* ======================= La carte ======================= */
  const SABLE = new Set(['Algérie', 'Libye', 'Égypte', 'Mauritanie', 'Mali', 'Niger', 'Tchad', 'Soudan', 'Sahara occidental', 'Arabie saoudite', 'Yémen', 'Oman', 'Émirats arabes unis', 'Qatar', 'Koweït', 'Irak', 'Iran', 'Jordanie', 'Syrie',
    'Namibie', 'Botswana', 'Australie', 'Turkménistan', 'Ouzbékistan', 'Kazakhstan', 'Mongolie', 'Afghanistan', 'Pakistan', 'Somalie', 'Érythrée', 'Djibouti', 'Maroc', 'Tunisie', 'Israël', 'Palestine']);
  const NEIGE = new Set(['Antarctique', 'Groenland', 'Terres australes françaises']);
  const TAIGA = new Set(['Russie', 'Canada', 'Norvège', 'Suède', 'Finlande', 'Islande']);
  const TEINTES = { neige: '#f4faff', taiga: '#bfe6cf', sable: '#f0dba0', tropique: '#62bf7d', pre: '#93d488' };
  // le nom écrit sur la carte : la version courte quand le nom complet ne tient pas, '' quand on ne l'écrit pas
  const COURTS = { 'République démocratique du Congo': 'R. D. du Congo', 'République centrafricaine': 'Centrafrique', 'Papouasie-Nouvelle-Guinée': 'Papouasie-N.-G.', 'Émirats arabes unis': 'Émirats',
    'République dominicaine': 'Rép. dominicaine', 'Bosnie-Herzégovine': 'Bosnie', 'Terres australes françaises': '', 'Guinée équatoriale': 'Guinée éq.', 'Trinité-et-Tobago': 'Trinité', 'Macédoine du Nord': 'Macédoine',
    'Nouvelle-Calédonie': 'N.-Calédonie', 'Îles Malouines': 'Malouines', 'Îles Salomon': 'Salomon', 'Chypre du Nord': '', 'Somaliland': '', 'Sahara occidental': 'Sahara occ.' };
  const ETIQUETTES = { 'France': [46.6, 2.4], 'Norvège': [61, 8.6], 'Suède': [62.5, 15.5], 'Finlande': [63, 26.5], 'États-Unis': [39.5, -99], 'Canada': [58, -108], 'Russie': [62, 96], 'Chili': [-28, -70.6], 'Viêt Nam': [21.6, 105],
    'Indonésie': [-0.5, 114], 'Malaisie': [4, 102], 'Japon': [36.4, 138.6], 'Royaume-Uni': [53, -1.6], 'Italie': [43, 12.4], 'Croatie': [45.4, 16.4], 'Somalie': [4.5, 46], 'Mozambique': [-16, 38.5], 'Laos': [19.5, 102.5],
    'Antarctique': [-79, 30], 'Nouvelle-Zélande': [-43.5, 171.5], 'Argentine': [-35, -65], 'Pérou': [-10, -75.5], 'Thaïlande': [16, 101.5], 'Portugal': [39.6, -8.2], 'Grèce': [39.5, 21.8], 'Danemark': [56, 9.2], 'Israël': [31, 34.9],
    'Philippines': [16.5, 121.3], 'Cuba': [21.6, -78.5], 'Égypte': [26.5, 29.5], 'Namibie': [-21, 17], 'Zambie': [-14.5, 26.5], 'Inde': [22, 79], 'Pakistan': [29, 68.5], 'Népal': [28.3, 84], 'Tchad': [15, 18.6], 'Mali': [18, -2], 'Niger': [17.5, 9.5] };
  const PAYS = window.MONDE.map(([nom, cont, anneaux]) => {
    let x0 = 999, x1 = -999, y0 = 999, y1 = -999, sy = 0, n = 0;
    const rings = anneaux.map(a => {
      const m = a.length / 2, ll = new Float32Array(a.length), v = new Float32Array(m * 3);
      let suivi = a[0] / 10;
      for (let i = 0; i < m; i++) {
        let lon = a[2 * i] / 10; const lat = a[2 * i + 1] / 10, p = vec(lat, lon);
        v[3 * i] = p[0]; v[3 * i + 1] = p[1]; v[3 * i + 2] = p[2];
        // pour savoir si un point est dans le pays : l'Antarctique se teste vu du pôle, les autres anneaux sont « déroulés »
        // (la Russie et les Fidji passent le 180e méridien sans coupure)
        if (nom === 'Antarctique') { ll[2 * i] = (90 + lat) * Math.cos(lon * D); ll[2 * i + 1] = (90 + lat) * Math.sin(lon * D); lon = 0; }
        else { while (lon - suivi > 180) lon -= 360; while (lon - suivi < -180) lon += 360; suivi = lon; ll[2 * i] = lon; ll[2 * i + 1] = lat; }
        if (lon < x0) x0 = lon; if (lon > x1) x1 = lon; if (lat < y0) y0 = lat; if (lat > y1) y1 = lat; sy += lat; n++;
      }
      return { ll, v };
    });
    const moy = sy / n;
    const biome = NEIGE.has(nom) ? 'neige' : TAIGA.has(nom) ? 'taiga' : SABLE.has(nom) ? 'sable' : Math.abs(moy) < 23 ? 'tropique' : 'pre';
    // où écrire le nom : au centre du plus grand morceau du pays (sauf exceptions, ETIQUETTES) ; « taille » en degrés
    let aire = 0, cxl = 0, cyl = 0;
    if (nom !== 'Antarctique') for (const { ll } of rings) {
      let a = 0, gx = 0, gy = 0;
      for (let i = 0, j = ll.length - 2; i < ll.length; j = i, i += 2) { const k = ll[j] * ll[i + 1] - ll[i] * ll[j + 1]; a += k; gx += (ll[j] + ll[i]) * k; gy += (ll[j + 1] + ll[i + 1]) * k; }
      if (Math.abs(a) > Math.abs(aire)) { aire = a; cxl = gx / (3 * a); cyl = gy / (3 * a); }
    }
    const ici = ETIQUETTES[nom] || [cyl, cxl], taille = nom === 'Antarctique' ? 40 : Math.sqrt(Math.abs(aire) / 2 * Math.cos(cyl * D));
    // un pays à cheval sur deux continents (la Russie) : ses contours coupés au 60e méridien, comme dans continentDe(), pour n'éclairer que la bonne moitié
    const moitie = (ll, est) => {
      const o = [];
      for (let i = 0, j = ll.length - 2; i < ll.length; j = i, i += 2) {
        const a = ll[j] > 60 === est, b = ll[i] > 60 === est;
        if (a !== b) o.push(...vec(ll[j + 1] + (ll[i + 1] - ll[j + 1]) * (60 - ll[j]) / (ll[i] - ll[j]), 60));
        if (b) o.push(...vec(ll[i + 1], ll[i]));
      }
      return new Float32Array(o);
    };
    const moities = cont === 'EU+AS' ? { EU: rings.map(r => moitie(r.ll, false)), AS: rings.map(r => moitie(r.ll, true)) } : null;
    return { nom, cont, rings, moities, bbox: [x0, x1, y0, y1], biome, court: COURTS[nom] || nom, v: vec(ici[0], ici[1]), taille };
  });
  const PAR_TAILLE = PAYS.filter(p => p.court).sort((a, b) => b.taille - a.taille);
  const enVecteurs = a => { const v = new Float32Array(a.length / 2 * 3); for (let i = 0; i < a.length / 2; i++) { const p = vec(a[2 * i + 1] / 10, a[2 * i] / 10); v[3 * i] = p[0]; v[3 * i + 1] = p[1]; v[3 * i + 2] = p[2]; } return v; };
  const RELIEF = window.RELIEF || {};      // relief.js peut manquer : le globe retrouve alors ses aplats
  const LACS = (RELIEF.lacs || []).map(enVecteurs);
  const FLEUVES = (RELIEF.fleuves || []).map(a => Array.from({ length: a.length / 2 }, (_, i) => vec(a[2 * i + 1] / 10, a[2 * i] / 10)));
  const NOMS_MERS = [['ATL', 31, -42], ['ATL', -24, -14], ['PAC', 22, -158], ['PAC', -26, -128], ['PAC', 14, 158], ['IND', -24, 78], ['ARC', 82, -160], ['AUS', -57, -115], ['AUS', -56, 85]]
    .map(([code, lat, lon]) => ({ code, v: vec(lat, lon) }));
  const dansAnneau = (ll, x, y) => {
    let c = false;
    for (let i = 0, j = ll.length - 2; i < ll.length; j = i, i += 2) {
      const xi = ll[i], yi = ll[i + 1], xj = ll[j], yj = ll[j + 1];
      if ((yi > y) !== (yj > y) && x < (xj - xi) * (y - yi) / (yj - yi) + xi) c = !c;
    }
    return c;
  };
  const paysEn = (lat, lon) => {
    for (const p of PAYS) {
      const b = p.bbox; if (lat < b[2] || lat > b[3]) continue;
      if (p.nom === 'Antarctique') { for (const r of p.rings) if (dansAnneau(r.ll, (90 + lat) * Math.cos(lon * D), (90 + lat) * Math.sin(lon * D))) return p; continue; }
      for (const x of [lon, lon + 360, lon - 360]) {
        if (x < b[0] || x > b[1]) continue;
        for (const r of p.rings) if (dansAnneau(r.ll, x, lat)) return p;
      }
    }
    return null;
  };
  // « la Pologne », « le Mexique », « l'Inde », « les Philippines », « Cuba » : l'article qui va devant un nom de pays
  const SANS_ARTICLE = new Set(['Cuba', 'Haïti', 'Israël', 'Madagascar', 'Oman', 'Chypre', 'Taïwan', 'Porto Rico', 'Djibouti', 'Trinité-et-Tobago', 'Fidji', 'Vanuatu', 'Brunei']);
  const MASCULINS_EN_E = new Set(['Mexique', 'Mozambique', 'Cambodge', 'Zimbabwe', 'Belize', 'Suriname', 'Royaume-Uni']);
  const avecArticle = nom => {
    if (SANS_ARTICLE.has(nom)) return nom;
    if (/^(Îles|États|Émirats|Philippines|Pays-Bas|Bahamas|Terres)/.test(nom)) return 'les ' + nom;
    if (/^[AEIOUÉÈÎ]/.test(nom)) return "l'" + nom;
    return (nom === 'Sierra Leone' || /e$/.test(nom.split(/[ -]/)[0]) && !MASCULINS_EN_E.has(nom) ? 'la ' : 'le ') + nom;
  };
  const continentDe = (p, lon) => p.cont === 'EU+AS' ? (lon < 60 && lon > 0 ? 'EU' : 'AS') : p.cont;
  // à quel(s) océan(s) appartient ce point d'eau ? Les mers bordières douteuses répondent à deux noms, les mers fermées à aucun.
  const oceansEn = (lat, lon) => {
    if (lat > 66) return ['ARC'];
    if (lat < -60) return ['AUS'];
    if (lat > 30) {
      if (lon > -6 && lon < 60 && lat < 48 && !(lon < 0 && lat > 43.3)) return [];   // Méditerranée, mer Noire, Caspienne (mais pas le golfe de Gascogne)
      if (lon > -96 && lon < -75 && lat > 50) return ['ATL', 'ARC'];         // baie d'Hudson
      return lon > -100 && lon < 60 ? ['ATL'] : ['PAC'];
    }
    if (lon >= 20 && lon < 100) return ['IND'];
    if (lon >= 100 && lon < 147) return lat < -10 ? (lon > 142 && lat > -30 ? ['PAC'] : ['IND']) : ['IND', 'PAC'];  // mers d'Asie du Sud-Est ; mer de Corail
    if (lat < 0) return lon > -70 && lon < 20 ? ['ATL'] : ['PAC'];
    const bord = lat < 8 ? -77 : lat < 18 ? -77 - (lat - 8) * 2.1 : -100;     // l'isthme d'Amérique centrale
    return lon > bord && lon < 20 ? ['ATL'] : ['PAC'];
  };

  /* ======================= Le globe ======================= */
  const zone = $('#globe-zone'), cv = $('#globe'), ctx = cv.getContext('2d');
  const vue = { lam: 5, phi: 28, zoom: 1, w: 0, h: 0, R0: 100, cx: 0, cy: 0, dpr: 1 };
  let sale = true, base = null;
  const trajets = [];            // [{a, b, t}] : les étapes déjà volées
  let surligne = null;           // { pays:Set | cont:code, depuis }
  let eclair = null;             // { pays, depuis } : le pays touché à l'instant
  const visites = new Set();     // noms des pays déjà visités (7 ans)
  let clavier = false;

  function mesurer() {
    const r = zone.getBoundingClientRect();
    vue.dpr = Math.min(window.devicePixelRatio || 1, 2);
    vue.w = r.width; vue.h = r.height; vue.cx = r.width / 2; vue.cy = r.height / 2;
    vue.R0 = Math.max(50, Math.min(r.width, r.height) / 2 * 0.87);
    cv.width = Math.round(r.width * vue.dpr); cv.height = Math.round(r.height * vue.dpr);
    sale = true;
  }
  function repere() {
    const cl = Math.cos(vue.lam * D), sl = Math.sin(vue.lam * D), cp = Math.cos(vue.phi * D), sp = Math.sin(vue.phi * D);
    base = { e: [-sl, cl, 0], n: [-sp * cl, -sp * sl, cp], c: [cp * cl, cp * sl, sp], R: vue.R0 * vue.zoom };
  }
  const projeter = (lat, lon) => projeterV(vec(lat, lon));
  function projeterV(p) {
    const { e, n, c, R } = base;
    return { x: vue.cx + R * (p[0] * e[0] + p[1] * e[1]), y: vue.cy - R * (p[0] * n[0] + p[1] * n[1] + p[2] * n[2]), z: p[0] * c[0] + p[1] * c[1] + p[2] * c[2] };
  }
  function ecranVersGeo(px, py) {
    const { e, n, c, R } = base, x = (px - vue.cx) / R, y = -(py - vue.cy) / R, q = x * x + y * y;
    if (q > 1) return null;
    const z = Math.sqrt(1 - q);
    return geo([x * e[0] + y * n[0] + z * c[0], x * e[1] + y * n[1] + z * c[1], y * n[2] + z * c[2]]);
  }

  /* ----- le relief : deux images (terres, mers) plaquées sur la sphère, point par point, dans deux petites toiles qu'on agrandit ----- */
  const relief = { pret: false, terre: null, mer: null, tw: 0, th: 0, cT: document.createElement('canvas'), cM: document.createElement('canvas'), xT: null, xM: null, dT: null, dM: null,
    cle: '', fin: false, rythme: 16, tAvant: 0, leger: false, simple: false, budget: 52000, x0: 0, y0: 0, lw: 0, lh: 0 };
  (function chargerRelief() {
    if (!RELIEF.terre || !RELIEF.mer) return;
    let n = 0;
    for (const cle of ['terre', 'mer']) {
      const im = new Image();
      im.onload = () => {
        try {
          const c = document.createElement('canvas'); c.width = im.width; c.height = im.height;
          const x = c.getContext('2d', { willReadFrequently: true }); x.drawImage(im, 0, 0);
          relief[cle] = new Uint32Array(x.getImageData(0, 0, im.width, im.height).data.buffer); relief.tw = im.width; relief.th = im.height;
          if (++n === 2) { relief.pret = true; sale = true; }
        } catch (e) { /* toile illisible : on garde les aplats */ }
      };
      im.src = RELIEF[cle];
    }
  })();
  function peindreRelief(fin) {
    const { e, n, c, R } = base, { cx, cy, w, h } = vue, r = relief;
    const x0 = Math.max(0, Math.floor(cx - R - 2)), y0 = Math.max(0, Math.floor(cy - R - 2)), x1 = Math.min(w, Math.ceil(cx + R + 2)), y1 = Math.min(h, Math.ceil(cy + R + 2));
    if (x1 <= x0 || y1 <= y0) return;
    const pas = Math.max(1, Math.sqrt((x1 - x0) * (y1 - y0) / (fin ? Math.max(150000, r.budget) : r.budget)));
    const bw = Math.ceil((x1 - x0) / pas), bh = Math.ceil((y1 - y0) / pas), t0 = performance.now();
    if (r.cT.width !== bw || r.cT.height !== bh || !r.dT) {
      r.cT.width = r.cM.width = bw; r.cT.height = r.cM.height = bh; r.xT = r.cT.getContext('2d'); r.xM = r.cM.getContext('2d');
      r.dT = r.xT.createImageData(bw, bh); r.dM = r.xM.createImageData(bw, bh);
    }
    const oT = new Uint32Array(r.dT.data.buffer), oM = new Uint32Array(r.dM.data.buffer), tT = r.terre, tM = r.mer, tw = r.tw, th = r.th;
    const lisser = fin && R * Math.PI / th > pas * 1.3;      // un point de l'image couvre plus d'un point de la toile
    const e0 = e[0], e1 = e[1], n0 = n[0], n1 = n[1], n2 = n[2], c0 = c[0], c1 = c[1], c2 = c[2], ku = tw / (2 * Math.PI), kv = th / Math.PI, iR = 1 / R;
    for (let j = 0, o = 0; j < bh; j++) {
      const y = -(y0 + (j + 0.5) * pas - cy) * iR;
      for (let i = 0; i < bw; i++, o++) {
        let x = (x0 + (i + 0.5) * pas - cx) * iR, yy = y, z = 0; const q = x * x + yy * yy;
        if (q > 1) { if (q > 1.1) { oT[o] = oM[o] = 0; continue; } const k = 1 / Math.sqrt(q); x *= k; yy *= k; } else z = Math.sqrt(1 - q);
        const pz = yy * n2 + z * c2;
        const fu = (Math.atan2(x * e1 + yy * n1 + z * c1, x * e0 + yy * n0 + z * c0) + Math.PI) * ku, fv = Math.acos(pz > 1 ? 1 : pz < -1 ? -1 : pz) * kv;
        if (!lisser) { let u = fu | 0, v = fv | 0; if (u >= tw) u = tw - 1; if (v >= th) v = th - 1; const k = v * tw + u; oT[o] = tT[k]; oM[o] = tM[k]; continue; }
        // carte agrandie et globe immobile : on mélange les quatre points voisins de l'image, pour ne pas voir de carreaux
        const gu = fu - 0.5, gv = fv - 0.5, u0 = Math.floor(gu), v0 = Math.max(0, Math.floor(gv)), ax = gu - u0, ay = Math.max(0, gv - v0), v1 = Math.min(th - 1, v0 + 1);
        const ua = ((u0 % tw) + tw) % tw, ub = (ua + 1) % tw, k00 = v0 * tw + ua, k01 = v0 * tw + ub, k10 = v1 * tw + ua, k11 = v1 * tw + ub;
        const w00 = (1 - ax) * (1 - ay), w01 = ax * (1 - ay), w10 = (1 - ax) * ay, w11 = ax * ay;
        for (let t = 0; t < 2; t++) {
          const T = t ? tM : tT, a = T[k00], b = T[k01], cc = T[k10], d = T[k11];
          const r = (a & 255) * w00 + (b & 255) * w01 + (cc & 255) * w10 + (d & 255) * w11, gg = (a >> 8 & 255) * w00 + (b >> 8 & 255) * w01 + (cc >> 8 & 255) * w10 + (d >> 8 & 255) * w11,
            bl = (a >> 16 & 255) * w00 + (b >> 16 & 255) * w01 + (cc >> 16 & 255) * w10 + (d >> 16 & 255) * w11;
          (t ? oM : oT)[o] = (255 << 24 | bl << 16 | gg << 8 | r) >>> 0;
        }
      }
    }
    r.xT.putImageData(r.dT, 0, 0); r.xM.putImageData(r.dM, 0, 0);
    r.x0 = x0; r.y0 = y0; r.lw = bw * pas; r.lh = bh * pas;
    // la finesse s'ajuste à l'appareil : on vise quelques millisecondes par image quand le globe bouge
    if (!fin) { const ms = performance.now() - t0; r.budget = Math.max(14000, Math.min(110000, r.budget * (ms > 9 ? 0.8 : ms < 4.5 ? 1.15 : 1))); }
  }

  function tracerAnneau(v) {
    const { e, n, c, R } = base, m = v.length / 3;
    let devant = false;
    for (let i = 0; i < m; i++) if (v[3 * i] * c[0] + v[3 * i + 1] * c[1] + v[3 * i + 2] * c[2] > 0) { devant = true; break; }
    if (!devant) return;
    let derriereAvant = false, aAvant = 0, xDebut = 0, yDebut = 0;
    for (let i = 0; i < m; i++) {
      const px = v[3 * i], py = v[3 * i + 1], pz = v[3 * i + 2];
      let x = px * e[0] + py * e[1], y = -(px * n[0] + py * n[1] + pz * n[2]);
      const derriere = px * c[0] + py * c[1] + pz * c[2] < 0;
      if (derriere) {                                   // un point caché est ramené sur le bord du disque
        const l = Math.hypot(x, y) || 1; x /= l; y /= l;
        const a = Math.atan2(y, x);
        if (derriereAvant) {                            // et on suit le bord en arc entre deux points cachés
          let d = a - aAvant; while (d > Math.PI) d -= 2 * Math.PI; while (d < -Math.PI) d += 2 * Math.PI;
          const k = Math.ceil(Math.abs(d) / 0.12);
          for (let j = 1; j < k; j++) { const t = aAvant + d * j / k; ctx.lineTo(vue.cx + R * Math.cos(t), vue.cy + R * Math.sin(t)); }
        }
        aAvant = a;
      }
      derriereAvant = derriere;
      if (i) ctx.lineTo(vue.cx + R * x, vue.cy + R * y); else ctx.moveTo(xDebut = vue.cx + R * x, yDebut = vue.cy + R * y);
    }
    // on referme en revenant au premier point : même dessin que closePath() (les bouts de trait sont ronds), mais closePath()
    // coûte très cher dans un chemin de plusieurs milliers de points (environ 3 ms par image du globe, mesurés)
    ctx.lineTo(xDebut, yDebut);
  }
  function ligne(points, ferme) {                       // une ligne tracée seulement sur la face visible
    let leve = true;
    for (const p of points) {
      const q = projeterV(p);
      if (q.z < 0.02) { leve = true; continue; }
      if (leve) ctx.moveTo(q.x, q.y); else ctx.lineTo(q.x, q.y);
      leve = false;
    }
  }
  const PARALLELES = [-60, -30, 0, 30, 60].map(lat => Array.from({ length: 73 }, (_, i) => vec(lat, i * 5)));
  const MERIDIENS = Array.from({ length: 12 }, (_, k) => Array.from({ length: 35 }, (_, i) => vec(-85 + i * 5, k * 30)));

  function dessiner(temps) {
    repere();
    const { w, h, dpr, cx, cy } = vue, R = base.R;
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    ctx.clearRect(0, 0, w, h);
    // la lueur de l'atmosphère
    let g = ctx.createRadialGradient(cx, cy, R * 0.92, cx, cy, R * 1.145);
    g.addColorStop(0, 'rgba(125,230,255,.55)'); g.addColorStop(0.35, 'rgba(110,200,255,.2)'); g.addColorStop(1, 'rgba(110,200,255,0)');
    ctx.fillStyle = g; ctx.beginPath(); ctx.arc(cx, cy, R * 1.145, 0, 7); ctx.fill();
    // l'océan
    g = ctx.createRadialGradient(cx - R * 0.35, cy - R * 0.4, R * 0.05, cx, cy, R * 1.05);
    g.addColorStop(0, '#63bdf0'); g.addColorStop(0.5, '#2f86d1'); g.addColorStop(1, '#174a96');
    ctx.beginPath(); ctx.arc(cx, cy, R, 0, 7); ctx.fillStyle = g; ctx.fill();
    ctx.save(); ctx.clip();
    ctx.lineJoin = 'round'; ctx.lineCap = 'round';
    const sept = etat.age === 7, avecRelief = relief.pret;
    if (avecRelief) {
      const cle = [vue.lam.toFixed(3), vue.phi.toFixed(3), R.toFixed(1), w, h].join();
      const bouge = cle !== relief.cle;
      if (bouge) { peindreRelief(false); relief.cle = cle; relief.fin = false; sale = true; }                // le globe bouge : relief rapide…
      else if (!relief.fin) { peindreRelief(true); relief.fin = true; }                                        // … il s'arrête : relief fin
      // sur un appareil lent, les traits fins (liseré des côtes, frontières, fleuves) attendent que le globe s'arrête
      if (bouge) { relief.rythme = relief.rythme * 0.9 + Math.min(120, temps - relief.tAvant) * 0.1; relief.leger = relief.rythme > (relief.leger ? 30 : 45); }
      relief.tAvant = temps; relief.simple = bouge && relief.leger;
      ctx.imageSmoothingEnabled = true; ctx.imageSmoothingQuality = 'high';
      ctx.drawImage(relief.cM, relief.x0, relief.y0, relief.lw, relief.lh);
    }
    ctx.beginPath(); PARALLELES.forEach(l => ligne(l)); MERIDIENS.forEach(l => ligne(l));
    ctx.strokeStyle = avecRelief ? 'rgba(255,255,255,.1)' : 'rgba(255,255,255,.13)'; ctx.lineWidth = 1; ctx.stroke();
    if (avecRelief) {
      // les terres : un liseré clair sur l'eau le long des côtes, puis le relief découpé par les contours des pays
      ctx.beginPath(); for (const p of PAYS) for (const r of p.rings) tracerAnneau(r.v);
      if (!relief.simple) { ctx.strokeStyle = 'rgba(225,246,255,.5)'; ctx.lineWidth = 4.5; ctx.stroke(); }
      ctx.save(); ctx.clip(); ctx.drawImage(relief.cT, relief.x0, relief.y0, relief.lw, relief.lh); ctx.restore();
      if (LACS.length) { ctx.beginPath(); for (const l of LACS) tracerAnneau(l); ctx.fillStyle = '#4fa9e6'; ctx.fill(); ctx.strokeStyle = 'rgba(232,248,255,.5)'; ctx.lineWidth = 1; ctx.stroke(); }
      if (FLEUVES.length && !relief.simple) { ctx.beginPath(); for (const f of FLEUVES) ligne(f); ctx.strokeStyle = '#3f9be0'; ctx.lineWidth = Math.min(3, 1.1 + 0.6 * vue.zoom); ctx.stroke(); }
      if (sept && !relief.simple) { ctx.beginPath(); for (const p of PAYS) for (const r of p.rings) tracerAnneau(r.v); ctx.strokeStyle = 'rgba(36,48,92,.6)'; ctx.lineWidth = 1; ctx.stroke(); }
    } else for (const biome in TEINTES) {                // sans relief.js : les aplats d'origine
      ctx.beginPath();
      for (const p of PAYS) if (p.biome === biome && !visites.has(p.nom)) for (const r of p.rings) tracerAnneau(r.v);
      ctx.fillStyle = TEINTES[biome]; ctx.fill();
      ctx.strokeStyle = sept ? 'rgba(29,35,64,.3)' : TEINTES[biome]; ctx.lineWidth = sept ? 0.9 : 1.2; ctx.stroke();
    }
    if (visites.size) {
      ctx.beginPath(); for (const p of PAYS) if (visites.has(p.nom)) for (const r of p.rings) tracerAnneau(r.v);
      ctx.fillStyle = avecRelief ? 'rgba(255,200,70,.72)' : '#ffcf6b'; ctx.fill(); ctx.strokeStyle = '#b9801c'; ctx.lineWidth = 1.4; ctx.stroke();
    }
    if (eclair) {                                       // le pays qu'on vient de toucher s'éclaire un instant
      const k = (temps - eclair.depuis) / 900;
      if (k >= 1) eclair = null;
      else { ctx.beginPath(); for (const r of eclair.pays.rings) tracerAnneau(r.v); ctx.fillStyle = `rgba(255,255,255,${(0.6 * (1 - k)).toFixed(3)})`; ctx.fill(); ctx.strokeStyle = `rgba(255,255,255,${(1 - k).toFixed(3)})`; ctx.lineWidth = 2; ctx.stroke(); sale = true; }
    }
    if (surligne) {
      const a = reduit ? 0.8 : 0.55 + 0.35 * Math.sin((temps - surligne.depuis) / 160);
      ctx.beginPath();
      for (const p of PAYS) if (surligne.pays ? surligne.pays.has(p.nom) : p.cont.includes(surligne.cont)) { if (surligne.cont && p.moities) for (const v of p.moities[surligne.cont]) tracerAnneau(v); else for (const r of p.rings) tracerAnneau(r.v); }
      ctx.fillStyle = `rgba(255,196,46,${a})`; ctx.fill(); ctx.strokeStyle = '#fff'; ctx.lineWidth = 2.5; ctx.stroke();
    }
    if (sept) {                                         // l'équateur, pour parler des saisons
      ctx.beginPath(); ligne(PARALLELES[2]); ctx.setLineDash([7, 7]); ctx.strokeStyle = 'rgba(255,255,255,.85)'; ctx.lineWidth = 2; ctx.stroke(); ctx.setLineDash([]);
      const q = projeter(0, vue.lam - 24);
      if (q.z > 0.3) { ctx.font = `800 ${Math.max(12, Math.min(17, R * 0.045))}px "Baloo 2", sans-serif`; ctx.fillStyle = 'rgba(255,255,255,.92)'; ctx.textAlign = 'center'; ctx.fillText('équateur', q.x, q.y - 6); }
    }
    if (etat.q && etat.q.x && etat.q.x.grille) quadriller(R);
    // la route déjà parcourue, en pointillés d'or
    if (trajets.length) {
      ctx.beginPath();
      for (const t of trajets) {
        if (t.points) { ligne(t.points); continue; }      // une étape finie ne change plus : ses points sont gardés, pas recalculés à chaque image
        const a = vec(t.a.lat, t.a.lon), b = vec(t.b.lat, t.b.lon), k = Math.max(2, Math.ceil(angle(a, b) / 0.05));
        const points = Array.from({ length: Math.floor(k * t.t) + 1 }, (_, i) => slerp(a, b, i / k));
        if (t.t === 1) t.points = points;
        ligne(points);
      }
      ctx.setLineDash([2, 9]); ctx.strokeStyle = '#fff'; ctx.lineWidth = 6; ctx.stroke();
      ctx.strokeStyle = '#f6a81f'; ctx.lineWidth = 3.5; ctx.stroke(); ctx.setLineDash([]);
    }
    if (sept) ecrireNoms(R);
    ctx.restore();
    // l'ombre et le reflet de la sphère
    g = ctx.createRadialGradient(cx - R * 0.3, cy - R * 0.35, R * 0.2, cx, cy, R);
    g.addColorStop(0, 'rgba(255,255,255,.12)'); g.addColorStop(0.55, 'rgba(255,255,255,0)'); g.addColorStop(0.82, 'rgba(8,14,50,.12)'); g.addColorStop(1, 'rgba(8,14,50,.5)');
    ctx.fillStyle = g; ctx.beginPath(); ctx.arc(cx, cy, R, 0, 7); ctx.fill();
    ctx.strokeStyle = 'rgba(200,240,255,.7)'; ctx.lineWidth = 2; ctx.stroke();
    if (clavier && document.activeElement === cv) {
      ctx.strokeStyle = '#1d2340'; ctx.lineWidth = 3; ctx.beginPath(); ctx.arc(cx, cy, 12, 0, 7); ctx.moveTo(cx - 20, cy); ctx.lineTo(cx + 20, cy); ctx.moveTo(cx, cy - 20); ctx.lineTo(cx, cy + 20); ctx.stroke();
    }
    placerCalque();
  }

  /* ----- le quadrillage de l'étape « Latitude et longitude » : une ligne tous les 10 degrés, chiffrée ----- */
  const DIZAINES = { p: [], m: [] }; for (let a = -80; a <= 80; a += 10) DIZAINES.p.push([a, Array.from({ length: 73 }, (_, i) => vec(a, i * 5))]); for (let o = -170; o <= 180; o += 10) DIZAINES.m.push([o, Array.from({ length: 35 }, (_, i) => vec(-85 + i * 5, o))]);
  function quadriller(R) {
    const tous = DIZAINES.p.concat(DIZAINES.m), gros = Math.max(12, Math.min(16, R * 0.05)), pas = R > 260 ? 10 : R > 200 ? 20 : 30;
    ctx.beginPath(); tous.forEach(([a, l]) => { if (a % 30) ligne(l); }); ctx.strokeStyle = 'rgba(255,255,255,.4)'; ctx.lineWidth = 1; ctx.stroke();
    ctx.beginPath(); tous.forEach(([a, l]) => { if (!(a % 30)) ligne(l); }); ctx.strokeStyle = 'rgba(255,255,255,.75)'; ctx.lineWidth = 1.6; ctx.stroke();
    ctx.beginPath(); ligne(DIZAINES.p[8][1]); ligne(DIZAINES.m[17][1]); ctx.strokeStyle = '#ffd23f'; ctx.lineWidth = 3; ctx.stroke();
    ctx.font = `800 ${gros}px "Baloo 2", sans-serif`; ctx.textAlign = 'center'; ctx.lineJoin = 'round'; ctx.lineWidth = 4; ctx.strokeStyle = 'rgba(16,30,80,.85)'; ctx.fillStyle = '#fff';
    const ecrit = (t, q) => { if (q.z < 0.25) return; ctx.strokeText(t, q.x, q.y + gros * 0.35); ctx.fillText(t, q.x, q.y + gros * 0.35); };
    const lam = Math.round((vue.lam - 45) / 10) * 10 + 5, phi = -15;       // les latitudes en colonne à gauche, les longitudes en rangée sous l'équateur
    DIZAINES.p.forEach(([a]) => { if (!(a % pas)) ecrit(Math.abs(a) + '°' + (a > 0 ? ' N' : a < 0 ? ' S' : ''), projeter(a, lam)); });
    DIZAINES.m.forEach(([o]) => { if (!(o % pas)) ecrit(Math.abs(o) + '°' + (o > 0 && o < 180 ? ' E' : o < 0 ? (anglais() ? ' W' : ' O') : ''), projeter(phi, o)); });
  }

  /* ----- les noms sur la carte (7 ans) : tous les pays assez grands à l'écran, sauf celui qu'on cherche ; les océans, sauf quand on en cherche un ----- */
  const largeurs = new Map(), vignettes = new Map();
  // un nom déjà écrit est gardé en image : le recoller coûte bien moins cher que de le retracer à chaque image du globe
  function nomEnImage(texte, t, genre, POLICE) {
    const cle = texte + '|' + t + '|' + genre + '|' + vue.dpr; let v = vignettes.get(cle);
    if (!v) {
      if (vignettes.size > 600) vignettes.clear();
      const c = document.createElement('canvas'), x = c.getContext('2d'), mer = genre === 'mer', police = `${mer ? 600 : 800} ${t}px ${POLICE}`;
      x.font = police; try { x.letterSpacing = mer ? '1.5px' : '0px'; } catch (e) { /* vieux navigateur */ }
      const l = Math.ceil(x.measureText(texte).width) + 10, h = Math.ceil(t * 1.5) + 6;
      c.width = l * vue.dpr; c.height = h * vue.dpr; x.scale(vue.dpr, vue.dpr);
      x.font = police; try { x.letterSpacing = mer ? '1.5px' : '0px'; } catch (e) { /* idem */ }
      x.textAlign = 'center'; x.textBaseline = 'middle'; x.lineJoin = 'round';
      x.lineWidth = mer ? 3 : 3.2; x.strokeStyle = mer ? 'rgba(20,60,130,.45)' : genre === 'vu' ? 'rgba(255,244,214,.95)' : 'rgba(255,255,255,.88)'; x.fillStyle = mer ? 'rgba(232,247,255,.94)' : genre === 'vu' ? '#7a4a00' : '#1d2340';
      x.strokeText(texte, l / 2, h / 2); x.fillText(texte, l / 2, h / 2);
      v = { c, l, h }; vignettes.set(cle, v);
    }
    return v;
  }
  function ecrireNoms(R) {
    const q = etat.q, cache = q && q.type === 'pays' && !etat.occupe && !etat.lu && !(q.x && q.x.grille) ? q.c.pays : null, pris = [], POLICE = '"Baloo 2", system-ui, sans-serif';
    const libre = (x, y, l, hh) => { for (const b of pris) if (x - l < b[1] && x + l > b[0] && y - hh < b[3] && y + hh > b[2]) return false; pris.push([x - l, x + l, y - hh, y + hh]); return true; };
    // le ballon, la bulle et l'étiquette passent avant les noms
    const veh = projeter(etat.pos.lat, etat.pos.lon); if (veh.z > 0) pris.push([veh.x - 34, veh.x + 34, veh.y - 80, veh.y + 12]);
    ctx.textAlign = 'center'; ctx.textBaseline = 'middle'; ctx.lineJoin = 'round';
    if (!q || q.type !== 'ocean') {
      const t = Math.round(Math.max(13, Math.min(21, R * 0.05)));
      for (const m of NOMS_MERS) {
        const p = projeterV(m.v); if (p.z < 0.45) continue;
        const v = nomEnImage('Océan ' + OCEANS[m.code].nom.slice(6), t, 'mer', POLICE), l = v.l / 2;
        if (p.x - l < 4 || p.x + l > vue.w - 4 || !libre(p.x, p.y, l, t * 0.6)) continue;
        ctx.drawImage(v.c, Math.round(p.x - l), Math.round(p.y - v.h / 2), v.l, v.h);
      }
    }
    for (const pays of PAR_TAILLE) {
      if (pays.nom === cache) continue;
      const p = projeterV(pays.v); if (p.z < 0.32 || p.x < -20 || p.x > vue.w + 20 || p.y < -20 || p.y > vue.h + 20) continue;
      const px = pays.taille * D * R * p.z;                       // la place qu'occupe le pays à l'écran
      let l1 = largeurs.get(pays.court); if (l1 === undefined) { ctx.font = `800 10px ${POLICE}`; l1 = ctx.measureText(pays.court).width / 10; largeurs.set(pays.court, l1); }
      const t = Math.round(Math.max(11.5, Math.min(19, px * 1.25 / l1 / 1.6))), l = l1 * t / 2;
      if (l * 2 > px * 1.25 + 6) continue;                          // le nom déborderait trop : on attend que l'enfant zoome
      if (!libre(p.x, p.y, l + 2, t * 0.55)) continue;
      const v = nomEnImage(pays.court, t, visites.has(pays.nom) ? 'vu' : 'pays', POLICE);
      ctx.drawImage(v.c, Math.round(p.x - v.l / 2), Math.round(p.y - v.h / 2), v.l, v.h);
    }
    ctx.textBaseline = 'alphabetic';
  }

  /* ----- ce qui est posé sur le globe : pastilles, véhicule, halo, flèche, bulle, étiquette ----- */
  const elVeh = $('#vehicule'), elHalo = $('#halo'), elFleche = $('#fleche'), elBulle = $('#bulle'), elEtiq = $('#etiquette'), elPastilles = $('#pastilles');
  const pastilles = [];          // [{el, lat, lon}]
  let cible = null;              // { lat, lon } de la cible à montrer (halo + flèche)
  let bulle = null, etiq = null, sensVeh = 1;
  const poser = (el, q, extra = '') => { el.style.transform = `translate(${q.x.toFixed(1)}px,${q.y.toFixed(1)}px)${extra}`; };
  function placerCalque() {
    for (const p of pastilles) {
      const q = projeter(p.lat, p.lon), vis = q.z > 0.16;
      p.el.style.opacity = vis ? 1 : 0; p.el.style.pointerEvents = vis ? 'auto' : 'none'; p.el.tabIndex = vis ? 0 : -1;
      if (vis) poser(p.el, q, ` scale(${(0.7 + 0.3 * q.z).toFixed(3)})`);
    }
    if (!elVeh.hidden) {
      const q = projeter(etat.pos.lat, etat.pos.lon);
      elVeh.style.opacity = q.z > 0.05 ? 1 : 0;
      poser(elVeh, q, ` scale(${(sensVeh * (0.7 + 0.3 * Math.max(0, q.z))).toFixed(3)},${(0.7 + 0.3 * Math.max(0, q.z)).toFixed(3)})`);
    }
    if (cible) {
      const q = projeter(cible.lat, cible.lon), vis = q.z > 0.16;
      elHalo.hidden = !vis || !cible.halo; elFleche.hidden = vis;
      if (vis) poser(elHalo, q);
      else {                                            // la cible est de l'autre côté : une flèche au bord dit par où tourner
        // (jamais « par-dessus le pôle » : le globe tourne surtout de gauche à droite)
        const versEst = dLon(vue.lam, cible.lon) > 0, pente = Math.max(-0.6, Math.min(0.6, (vue.phi - cible.lat) / 90));
        const a = versEst ? pente : Math.PI - pente, r = Math.min(base.R, Math.min(vue.w, vue.h) / 2) - 38;
        poser(elFleche, { x: vue.cx + r * Math.cos(a), y: vue.cy + r * Math.sin(a) }, ` rotate(${(a / D + 90).toFixed(1)}deg)`);
      }
    } else { elHalo.hidden = true; elFleche.hidden = true; }
    for (const [el, o] of [[elBulle, bulle], [elEtiq, etiq]]) {
      if (!o) { el.hidden = true; continue; }
      const q = projeter(o.lat, o.lon);
      el.hidden = q.z < 0.05;
      poser(el, { x: Math.max(110, Math.min(vue.w - 110, q.x)), y: Math.max(el === elBulle ? 110 : 20, q.y) });
    }
  }
  let minuteurBulle = 0, minuteurEtiq = 0;
  function montrerBulle(html, lat, lon, ms = 4200) {
    elBulle.innerHTML = html; bulle = { lat, lon }; sale = true;
    clearTimeout(minuteurBulle); minuteurBulle = setTimeout(() => { bulle = null; sale = true; }, ms);
  }
  function montrerEtiquette(texte, lat, lon, ms = 2600) {
    elEtiq.textContent = texte; etiq = { lat, lon }; sale = true;
    clearTimeout(minuteurEtiq); minuteurEtiq = setTimeout(() => { etiq = null; sale = true; }, ms);
  }

  /* ----- animations ----- */
  const lisse = t => t < 0.5 ? 4 * t * t * t : 1 - Math.pow(-2 * t + 2, 3) / 2;
  const attendre = ms => new Promise(r => setTimeout(r, ms));
  const anims = new Set();
  function animer(ms, pas) {
    if (reduit || ms <= 0) { pas(1); sale = true; return attendre(reduit ? 120 : 0); }
    return new Promise(fin => { const a = { t0: performance.now(), ms, pas, fin }; anims.add(a); });
  }
  let camAnim = 0, zoomVoulu = null;     // zoomVoulu : la molette et la pince s'en approchent en douceur
  function tourner(lat, lon, zoom, ms = 1100) {
    zoomVoulu = null;
    const moi = ++camAnim, l0 = vue.lam, p0 = vue.phi, z0 = vue.zoom, dl = dLon(l0, lon), p1 = Math.max(-72, Math.min(72, lat)), z1 = zoom || z0;
    vit.x = vit.y = 0;
    return animer(ms, t => { if (moi !== camAnim) return; const k = lisse(t); vue.lam = l0 + dl * k; vue.phi = p0 + (p1 - p0) * k; vue.zoom = z0 + (z1 - z0) * k; });
  }

  /* ----- le doigt, la souris, le clavier ----- */
  const doigts = new Map(), vit = { x: 0, y: 0 };
  let geste = null, pince = 0, aGlisse = false;      // aGlisse : le doigt posé sur une pastille a fait tourner le globe, ce n'est pas une réponse
  const zoomMax = () => etat.age === 7 ? 3 : 1.5;
  const borner = () => { vue.phi = Math.max(-78, Math.min(78, vue.phi)); vue.zoom = Math.max(1, Math.min(zoomMax(), vue.zoom)); vue.lam = ((vue.lam + 540) % 360) - 180; sale = true; };
  const local = ev => { const r = cv.getBoundingClientRect(); return { x: ev.clientX - r.left, y: ev.clientY - r.top }; };
  const appuyer = ev => {
    if (ecran !== 'jeu') return;
    (ev.target.closest('.pastille') || cv).setPointerCapture(ev.pointerId); clavier = false; aGlisse = false;
    const p = local(ev); doigts.set(ev.pointerId, p);
    if (doigts.size === 1) { geste = { x0: p.x, y0: p.y, t0: performance.now(), tEv: ev.timeStamp, chemin: 0 }; vit.x = vit.y = 0; camAnim++; }
    else if (doigts.size === 2) { const [a, b] = [...doigts.values()]; pince = Math.hypot(a.x - b.x, a.y - b.y); geste = null; }
  };
  const glisser = ev => {
    const avant = doigts.get(ev.pointerId); if (!avant) return;
    const p = local(ev); doigts.set(ev.pointerId, p);
    if (doigts.size === 2) {
      const [a, b] = [...doigts.values()], d = Math.hypot(a.x - b.x, a.y - b.y);
      if (pince) { zoomVoulu = null; vue.zoom *= d / pince; borner(); } pince = d; return;
    }
    if (etat.occupe) return;
    const dx = p.x - avant.x, dy = p.y - avant.y, k = 1 / (base.R * D);
    if (geste) geste.chemin += Math.abs(dx) + Math.abs(dy);
    // l'élan se compte en pixels par soixantième de seconde : sur un appareil lent, les mouvements du doigt arrivent groupés (un seul
    // événement pour plusieurs images) et le globe repartait bien plus vite que le doigt
    const v60 = geste ? 16.7 / Math.max(4, ev.timeStamp - geste.tEv) : 1; if (geste) geste.tEv = ev.timeStamp;
    vue.lam -= dx * k; vue.phi += dy * k; vit.x = vit.x * 0.4 + dx * v60 * 0.6; vit.y = vit.y * 0.4 + dy * v60 * 0.6; geste && (geste.tMove = performance.now()); borner();
    if (geste && geste.chemin > 40) $('#geste').hidden = true;
    if (geste && geste.chemin >= 24 && ev.currentTarget !== cv) aGlisse = true;
  };
  const lever = ev => {
    if (!doigts.has(ev.pointerId)) return;
    if (aGlisse) setTimeout(() => { aGlisse = false; }, 0);      // le « click » éventuel de la souris passe avant
    const p = doigts.get(ev.pointerId); doigts.delete(ev.pointerId); pince = 0;
    if (geste && doigts.size === 0) {
      const g = geste; geste = null;
      if (g.chemin < 12 && performance.now() - g.t0 < 700 && ev.type === 'pointerup') { vit.x = vit.y = 0; if (ev.currentTarget === cv) toucherGlobe(p.x, p.y); }
      else if (!g.tMove || performance.now() - g.tMove > 90) vit.x = vit.y = 0;      // doigt arrêté avant d'être levé : pas d'élan
    }
  };
  // les pastilles des animaux recouvrent le globe : un doigt qui glisse en partant de l'une d'elles le fait tourner aussi
  for (const el of [cv, elPastilles]) { el.addEventListener('pointerdown', appuyer); el.addEventListener('pointermove', glisser); el.addEventListener('pointerup', lever); el.addEventListener('pointercancel', lever); }
  cv.addEventListener('wheel', ev => { if (ecran !== 'jeu') return; ev.preventDefault(); camAnim++; zoomVoulu = Math.max(1, Math.min(zoomMax(), (zoomVoulu || vue.zoom) * Math.exp(-Math.max(-120, Math.min(120, ev.deltaY)) * 0.0022))); sale = true; }, { passive: false });
  cv.tabIndex = 0;
  cv.addEventListener('keydown', ev => {
    if (ecran !== 'jeu') return;
    const pas = 8 / vue.zoom; let pris = true;
    if (ev.key === 'ArrowLeft') vue.lam -= pas; else if (ev.key === 'ArrowRight') vue.lam += pas;
    else if (ev.key === 'ArrowUp') vue.phi += pas; else if (ev.key === 'ArrowDown') vue.phi -= pas;
    else if (ev.key === '+' || ev.key === '=') zoomVoulu = Math.min(zoomMax(), (zoomVoulu || vue.zoom) * 1.3); else if (ev.key === '-') zoomVoulu = Math.max(1, (zoomVoulu || vue.zoom) / 1.3);
    else if (ev.key === 'Enter' || ev.key === ' ') toucherGlobe(vue.cx, vue.cy);
    else pris = false;
    if (pris) { ev.preventDefault(); clavier = true; camAnim++; borner(); }
  });
  $('#zoom-plus').onclick = () => { tourner(vue.phi, vue.lam, Math.min(zoomMax(), vue.zoom * 1.4), 300); };
  $('#zoom-moins').onclick = () => { tourner(vue.phi, vue.lam, Math.max(1, vue.zoom / 1.4), 300); };

  /* ======================= Les sons ======================= */
  let ac = null, muet = false;
  const audio = () => { if (!ac) { const A = window.AudioContext || window.webkitAudioContext; if (!A) return null; ac = new A(); } if (ac.state === 'suspended') ac.resume(); return ac; };
  function ton(f, quand, duree, type = 'sine', vol = 0.16, f2) {
    const a = audio(); if (!a || muet) return;
    const o = a.createOscillator(), g = a.createGain(), t = a.currentTime + quand;
    o.type = type; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g).connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  const cloche = (f, quand, vol = 0.15, duree = 0.9) => { ton(f, quand, duree, 'sine', vol); ton(f * 2.76, quand, duree * 0.5, 'sine', vol * 0.35); ton(f * 5.4, quand, duree * 0.25, 'sine', vol * 0.15); };
  function souffle(quand, duree, f0, f1, vol = 0.12) {
    const a = audio(); if (!a || muet) return;
    const n = Math.floor(a.sampleRate * duree), buf = a.createBuffer(1, n, a.sampleRate), d = buf.getChannelData(0);
    for (let i = 0; i < n; i++) d[i] = Math.random() * 2 - 1;
    const s = a.createBufferSource(), filtre = a.createBiquadFilter(), g = a.createGain(), t = a.currentTime + quand;
    s.buffer = buf; filtre.type = 'bandpass'; filtre.Q.value = 1.2; filtre.frequency.setValueAtTime(f0, t); filtre.frequency.exponentialRampToValueAtTime(f1, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + duree * 0.3); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    s.connect(filtre).connect(g).connect(a.destination); s.start(t);
  }
  const sons = {
    clic: () => ton(660, 0, 0.08, 'triangle', 0.08),
    bon: () => [523, 659, 784, 1047].forEach((f, i) => cloche(f, i * 0.09, 0.13)),
    presque: () => { ton(392, 0, 0.16, 'sine', 0.1); ton(330, 0.14, 0.24, 'sine', 0.1); },      // doux : ni buzzer ni reproche
    vol: d => { souffle(0, d, 300, 1400, 0.09); [0, 0.3, 0.6].forEach(q => cloche(1568 + q * 400, q * d * 0.6, 0.04, 0.4)); },
    tampon: () => { ton(150, 0, 0.18, 'sine', 0.3, 50); souffle(0, 0.07, 2000, 800, 0.1); cloche(1319, 0.12, 0.08, 0.5); },
    fete: () => {
      const n = { E: 659, G: 784, C: 523, D: 587, F: 698 }, air = 'E1 E1 E2 E1 E1 E2 E1 G1 C1 D1 E4 F1 F1 F1 F1 F1 E1 E1 E1 G1 G1 F1 D1 C4'.split(' ');
      let t = 0.2; for (const x of air) { const d = +x[1] * 0.2; cloche(n[x[0]], t, 0.13, d + 0.5); souffle(t, 0.05, 6000, 5000, 0.03); t += d; }
    },
  };
  let voixFr = null;
  const chercherVoix = () => { try { const v = speechSynthesis.getVoices(); voixFr = v.find(x => /^fr[-_]FR/i.test(x.lang)) || v.find(x => /^fr/i.test(x.lang)) || null; } catch (e) { /* pas de synthèse */ } };
  if ('speechSynthesis' in window) { chercherVoix(); speechSynthesis.addEventListener && speechSynthesis.addEventListener('voiceschanged', chercherVoix); }
  // ce que joueurs/langues.js laisse passer, faute d'un vrai mot : l'heure seule (« 17 h ») et le O de l'ouest
  const anglais = () => !!(window.Langues && window.Langues.active && window.Langues.langue === 'en');
  const ecrit = t => anglais() ? String(t).replace(/^(\d+)\sh$/, '$1:00') : t;
  const boussole = () => anglais() ? divers.boussole.replace('>O</text>', '>W</text>') : divers.boussole;
  // les noms étrangers, au milieu d'une phrase française : la voix française les lit dans une écriture qui la guide, et prévient que c'est à peu près
  const NOMS_ETRANGERS = [[/Papai Noel/g, 'Papaï Noël'], [/Genna/g, 'Guénna'], [/Simbang Gabi/g, 'Simmbang Gabi'], [/\bparols?\b/g, 'parol'], [/fanous/g, 'fanousse'], [/Diwali/g, 'Diwali'], [/\bdiyas?\b/g, 'diya'], [/Las Posadas/g, 'Lass Possadass'], [/piñata/g, 'pignata']];
  const pourLaVoix = t => { const u = NOMS_ETRANGERS.reduce((x, [mot, dit]) => x.replace(mot, dit), t); return NOMS_ETRANGERS.some(([mot]) => t.search(mot) >= 0) ? u + ' Ma voix dit les mots étrangers à peu près.' : u; };
  let prevenu = false;   // l'avertissement se dit une seule fois par visite
  function dire(html) {
    dernierDit = html.replace(/<[^>]+>/g, '').replace(/&nbsp;/g, ' ').replace(/\s+/g, ' ').trim();
    if (muet || !('speechSynthesis' in window)) return;
    try {
      speechSynthesis.cancel();
      const u = new SpeechSynthesisUtterance(pourLaVoix(dernierDit).replace(prevenu ? / Ma voix dit les mots étrangers à peu près\.$/ : /$^/, '')); if (/ à peu près\.$/.test(u.text)) prevenu = true; u.lang = 'fr-FR'; u.rate = etat.age === 4 ? 0.88 : 0.96; if (voixFr) u.voice = voixFr;
      speechSynthesis.speak(u);
    } catch (e) { /* tant pis : la consigne reste écrite et dessinée */ }
  }
  let dernierDit = '';

  /* ======================= L'état et la sauvegarde ======================= */
  const etat = { serie: null, timbres: new Set(), montre: false, age: null, veh: 'ballon', pos: { ...DEPART }, questions: [], iq: 0, q: null, erreurs: 0, nbIndices: 1, occupe: false, faits: 0 };
  let ecran = 'accueil';
  let partie = 0;                // change à chaque départ et à chaque retour à l'accueil : une réponse encore en vol ne continue pas dans la partie suivante
  const CLE = 'noel-autour-du-monde';
  const lire = () => { try { const o = JSON.parse(localStorage.getItem(CLE)); return o && typeof o === 'object' && !Array.isArray(o) ? o : {}; } catch (e) { return {}; } };
  const ecrire = o => { try { localStorage.setItem(CLE, JSON.stringify({ ...lire(), ...o })); } catch (e) { /* navigation privée : on joue sans mémoire */ } };
  const voyage = () => VOYAGES[etat.serie || etat.age || 7];

  /* ----- le bon départ : le voyage et l'étape suivent le niveau du joueur (joueurs/joueurs.js) ; sans joueur, rien ne change -----
   * Quatre voyages : 3 (premiers pas), 4, 7, et 9 (le grand tour). L'accueil n'a que deux portes, 4 et 7 : etat.age garde la présentation (4 ou 7), etat.serie le voyage. */
  const J = window.Joueurs && window.Joueurs.difficulte && window.Joueurs.avance && window.Joueurs.resultat ? window.Joueurs : null;
  const niveau = () => { try { return J ? J.difficulte() : null; } catch (e) { return null; } };
  const joueur = () => { try { return J && J.actif ? J.actif() : null; } catch (e) { return null; } };
  const neLitPas = () => { const j = joueur(); return !!j && (J.age ? J.age(j) : +j.age) < 6; };
  let demandee = null;           // le voyage demandé avec le petit bouton de l'accueil
  // le grand tour s'ouvre à 8,8 ; une fois commencé, une petite baisse ne le referme pas
  const grandOuvert = (d, s) => d >= 8.8 || !!s.fini7 || !!s.v9 && d >= 8;
  function serieDe(porte) {
    const d = niveau(), s = lire(); if (d === null || !G.VOYAGE9.length) return porte;
    if (demandee && (demandee < 5) === (porte === 4)) return demandee;
    return porte === 4 ? (d < 4 && !s.fini3 ? 3 : 4) : (grandOuvert(d, s) ? 9 : 7);
  }
  // l'autre voyage de la même porte ; le grand tour ne se propose qu'à un niveau qui le demande
  const autreSerie = serie => { const d = niveau(); if (d === null || !G.VOYAGE9.length) return 0; return serie === 7 ? (grandOuvert(d, lire()) || lire().v9 ? 9 : 0) : { 3: 4, 4: 3, 9: 7 }[serie] || 0; };
  // combien d'étapes sont ouvertes d'avance. Les deux voyages d'une même porte vont dans une seule liste : Joueurs.avance() n'a qu'une mémoire par porte
  function avance(serie) {
    if (niveau() === null || !G.VOYAGE9.length) return 0;
    const n3 = G.VOYAGE3.map(s => s.niveau), n9 = G.VOYAGE9.map(s => s.niveau), avant = serie === 4 ? n3.length : serie === 9 ? G.NIVEAUX[7].length : 0;
    try { return Math.max(0, Math.min(VOYAGES[serie].length - 1, J.avance(serie < 5 ? n3.concat(G.NIVEAUX[4]) : G.NIVEAUX[7].concat(n9)) - avant)); } catch (e) { return 0; }
  }
  // une question réussie se dit au moteur une seule fois, et seulement si son étape n'avait jamais été finie
  function compter(q) {
    if (!J || !q || q.compte || q.etape >= voyage().length) return; q.compte = true;
    const s = lire(); if (s['fini' + etat.serie] || (s['v' + etat.serie] || {})[voyage()[q.etape].id]) return;
    try { J.resultat(etat.erreurs === 0 && !etat.montre); } catch (e) { /* le niveau ne doit jamais gêner le jeu */ }
  }

  /* ======================= Le déroulé ======================= */
  function construireQuestions() {
    const qs = [];
    if (etat.serie === 9) voyage().forEach((s, i) => { tirer(s, i).forEach(x => qs.push(enQuestion(x, i, s))); qs.push({ type: 'pays', etape: i, s, c: s, enigme: true, x: { t: s.enigme, aide: '' } }); });
    else voyage().forEach((s, i) => {
      if (etat.serie === 3) qs.push({ type: 'paire', etape: i, s });
      if (etat.age === 4) qs.push({ type: 'animal', etape: i, s });
      else { (s.avant || []).forEach(([type, code]) => qs.push({ type, code, etape: i, s })); qs.push({ type: 'pays', etape: i, s, c: s }); }
    });
    if (etat.age === 4) qs.push({ type: 'maison', etape: voyage().length });
    else qs.push({ type: 'ocean', code: 'ATL', etape: voyage().length, retour: true });
    return qs;
  }

  /* ----- le grand tour : les questions d'une étape ----- */
  const melanger = l => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [l[i], l[j]] = [l[j], l[i]]; } return l; };
  function tirer(s, i) {
    if (!s.tire) { const l = melanger(s.questions).slice(0, 3); if (s.defi) for (const e of melanger(G.VOYAGE9.slice(0, i)).slice(0, s.defi)) l.push(melanger(e.questions)[0]); return l; }
    return Object.keys(s.tire).reduce((l, lot) => l.concat(melanger(s.questions.filter(q => q.lot === lot)).slice(0, s.tire[lot])), []);
  }
  function enQuestion(x, etape, s) {
    const q = { type: x.type, x, etape, s };
    if (x.type === 'lieu') {
      q.type = x.pays ? 'pays' : x.continent ? 'continent' : 'ocean'; q.code = x.continent || x.ocean;
      if (x.pays) { const l = geo(PAYS.find(p => p.nom === x.pays && p.taille).v), le = avecArticle(x.pays); q.c = { pays: x.pays, le, sont: le.startsWith('les '), lat: x.point ? x.point[0] : l.lat, lon: x.point ? x.point[1] : l.lon }; }
    }
    return q;
  }
  // une figure : un tableau ou des barres, écrits dans grands.js
  function figure(f) {
    if (!f) return '';
    if (f.type === 'barres') { const m = Math.max(...f.lignes.map(l => l[1])); return `<b>${f.titre}</b><div class="barres">${f.lignes.map(l => `<span>${l[0]}</span><i><u style="width:${(100 * l[1] / m).toFixed(1)}%"></u></i><em>${nombre(l[1])}</em>`).join('')}</div>`; }
    return `<b>${f.titre}</b><table><tr>${f.tete.map(t => `<th>${t}</th>`).join('')}</tr>${f.lignes.map(l => `<tr>${l.map((c, i) => i ? `<td>${ecrit(c)}</td>` : `<th scope="row">${c}</th>`).join('')}</tr>`).join('')}</table>`;
  }
  const nombre = n => String(n).replace(/\B(?=(\d{3})+$)/g, '\u00a0');
  const figureDite = f => !f ? '' : f.titre + '. ' + f.lignes.map(l => l[0] + ' : ' + l.slice(1).map((c, i) => (f.tete && f.tete.length > 2 ? f.tete[i + 1] + ', ' : '') + c).join(' ; ')).join('. ') + '.';
  const choixDits = q => q.choix ? ' ' + (q.x.type === 'suite' ? q.choix.join(', ') : q.choix.join(', ou ')) + '.' : '';

  function demarrer(serie, reprendre = true) {
    const age = serie < 5 ? 4 : 7; etat.serie = serie; document.body.dataset.serie = serie;
    partie++; elVeh.classList.remove('vole'); sensVeh = 1; carteEnCours = null; $('#voile-carte').hidden = true;
    const deja = lire(); if (!deja['v' + serie] && deja['p' + serie] > 0) ecrire({ ['v' + serie]: Object.fromEntries(voyage().slice(0, +deja['p' + serie]).map(s => [s.id, 1])) });      // une partie d'avant cette mémoire : ses étapes finies comptent
    etat.age = age; document.body.dataset.age = age; document.body.dataset.ecran = ecran = 'jeu';
    $('#accueil').hidden = true; $('#final').hidden = true; arreterFeux();
    const sauve = lire(); etat.faits = reprendre ? Math.max(0, Math.min(Math.floor(+sauve['p' + serie]) || 0, voyage().length)) : 0;      // une mémoire abîmée repart du début
    const t = sauve['t' + serie]; etat.timbres = new Set(!reprendre ? [] : Array.isArray(t) ? t.filter(i => Number.isInteger(i) && i >= 0 && i < voyage().length) : Array.from({ length: etat.faits }, (_, i) => i));
    if (reprendre && !sauve['fini' + serie]) etat.faits = Math.max(etat.faits, avance(serie));
    if (!reprendre) ecrire({ ['p' + serie]: 0, ['t' + serie]: [] });
    etat.questions = construireQuestions();
    etat.iq = etat.questions.findIndex(q => q.etape >= etat.faits);
    trajets.length = 0; visites.clear(); surligne = null; cible = null; bulle = etiq = null;
    let p = { ...DEPART };
    voyage().filter((_, i) => etat.timbres.has(i)).forEach(s => { const b = { lat: s.lat, lon: s.lon }; trajets.push({ a: p, b, t: 1 }); p = b; if (s.pays) visites.add(s.pays); });
    etat.pos = { ...p };
    // les pastilles d'animaux (4 ans)
    elPastilles.innerHTML = ''; pastilles.length = 0;
    if (serie === 4) VOYAGE4.forEach((s, i) => ajouterPastille(s.animal, s.lat, s.lon, s.fond, s.le, () => toucherAnimal(s, pastilles[i]), etat.timbres.has(i)));
    $('#zoom').hidden = age !== 7;
    elVeh.hidden = false; $('#vehicule-dessin').innerHTML = vehicules[etat.veh];
    $('#progres').innerHTML = Array.from({ length: voyage().length + 1 }, () => '<li></li>').join('');
    majAlbum();
    poserQuestion(true);
    requestAnimationFrame(() => { mesurer(); vue.zoom = 1; tourner(etat.pos.lat * 0.8, etat.pos.lon, etat.q && etat.q.type === 'pays' ? 1.5 : 1, 900).then(() => { if (etat.faits === 0 && ecran === 'jeu' && serie !== 3 && !['mots', 'suite'].includes((etat.q || {}).type)) $('#geste').hidden = false; }); });
  }
  function ajouterPastille(dessin, lat, lon, fond, nom, action, vu) {
    const b = document.createElement('button');
    b.type = 'button'; b.className = 'pastille' + (vu ? ' vu' : ''); b.style.setProperty('--fond', fond); b.setAttribute('aria-label', nom);
    b.innerHTML = `<span>${animaux[dessin]}</span>`; b.onclick = () => { if (aGlisse) aGlisse = false; else action(); };
    elPastilles.appendChild(b); const p = { el: b, lat, lon, dessin }; pastilles.push(p); sale = true; return p;
  }

  function majProgres() {
    const lis = $('#progres').children, e = etat.q ? etat.q.etape : etat.faits;
    for (let i = 0; i < lis.length; i++) { lis[i].classList.toggle('fait', etat.timbres.has(i)); lis[i].classList.toggle('ici', i === e && !etat.timbres.has(i)); }
  }

  function poserQuestion(premiere) {
    const q = etat.q = etat.questions[etat.iq];
    etat.erreurs = 0; etat.montre = false; etat.lu = false; etat.nbIndices = 1; bulle = null; cible = null; surligne = null; sale = true;
    pastilles.forEach(p => p.el.classList.remove('cible'));
    majProgres();
    const total = voyage().length;
    $('#etape').textContent = q.etape < total ? `Étape ${q.etape + 1} sur ${total}` : 'Le retour';
    const vig = $('#vignette'); let consigne, parle;
    if (etat.serie === 9 && q.etape < total) $('#etape').textContent = `${q.etape + 1}. ${q.s.titre}`;
    const enMots = q.type === 'mots' || q.type === 'suite'; document.body.dataset.q = enMots ? 'mots' : q.type === 'paire' ? 'paire' : 'globe';
    const fig = q.x && G.FIGURES[q.x.fig]; $('#figure').hidden = !fig; $('#figure').innerHTML = figure(fig);
    q.choix = enMots ? melanger(q.x.c) : null; q.rang = 0; dessinerChoix(q);
    if (etat.serie === 3) placerDuo(q);
    if (q.x) {
      vig.innerHTML = q.enigme ? boussole() : q.type === 'ocean' ? divers.vague : divers.globe;
      consigne = q.x.t; parle = (q.enigme ? 'Pays mystère. ' : '') + q.x.t + (neLitPas() ? ' ' + figureDite(fig) + choixDits(q) : '');
      if (q.type === 'pays' && vue.zoom < 1.3 && !premiere && !q.x.grille) tourner(vue.phi, vue.lam, 1.4, 600);
      else if (vue.zoom > 1.05 && q.type !== 'pays') tourner(vue.phi, vue.lam, 1, 500);
      if (q.x.grille) tourner(q.x.point && q.type === 'pays' ? 10 * Math.sign(q.x.point[0]) : 0, 0, 1, 900);
    } else if (q.type === 'paire') {
      vig.innerHTML = ''; consigne = parle = q.s.paire.t;
    } else if (q.type === 'animal') {
      vig.innerHTML = `<div class="pastille-fixe" style="--fond:${q.s.fond}">${animaux[q.s.animal]}</div>`;
      consigne = `Trouve <em>${q.s.le}</em>&nbsp;!`;
      parle = (premiere && etat.faits === 0 && etat.serie !== 3 ? 'Fais tourner le globe avec ton doigt. ' : '') + `Trouve ${q.s.le} !`;
    } else if (q.type === 'maison') {
      if (etat.serie !== 3 && !pastilles.some(p => p.dessin === 'maison')) ajouterPastille('maison', DEPART.lat, DEPART.lon, '#ffe9b8', 'la maison', toucherMaison, false);
      vig.innerHTML = `<div class="pastille-fixe" style="--fond:#ffe9b8">${animaux.maison}</div>`;
      consigne = 'On rentre ! Trouve <em>la maison</em>.'; parle = 'Quel grand voyage ! Maintenant, on rentre. Trouve la maison !';
    } else if (q.type === 'continent') {
      vig.innerHTML = divers.globe; const c = CONTINENTS[q.code];
      if (vue.zoom > 1.05) tourner(vue.phi, vue.lam, 1, 500);
      consigne = `${q.s.le[0].toUpperCase() + q.s.le.slice(1)} ${q.s.sont ? 'sont' : 'est'} en ${c.nom}. Touche <em>${c.le}</em>&nbsp;!`;
      parle = consigne;
    } else if (q.type === 'ocean') {
      vig.innerHTML = divers.vague; const o = OCEANS[q.code];
      if (vue.zoom > 1.05) tourner(vue.phi, vue.lam, 1, 500);
      consigne = q.retour ? `Pour rentrer en France, il reste un océan à traverser. Touche <em>${o.le}</em>&nbsp;!` : `En route, nous survolons ${o.le}. Touche <em>${o.le}</em>&nbsp;!`;
      parle = consigne;
    } else {
      vig.innerHTML = boussole();
      consigne = `Trouve <em>${q.s.le}</em>&nbsp;!`; parle = consigne + ' ' + q.s.indices[0];
      if (vue.zoom < 1.45 && !premiere) tourner(vue.phi, vue.lam, 1.5, 600);
    }
    $('#consigne').innerHTML = consigne;
    majIndices();
    dire(parle);
  }

  /* ----- les réponses à toucher dans le carnet : quatre mots (grand tour) ou deux images (premiers pas) ----- */
  function dessinerChoix(q) {
    const z = $('#reponses'); z.hidden = q.type !== 'paire' && !q.choix; z.innerHTML = ''; if (z.hidden) return;
    z.className = 'reponses' + (q.type === 'paire' ? ' images' : '');
    const ajouter = (html, nom, juste) => { const b = document.createElement('button'); b.type = 'button'; b.innerHTML = html; b.dataset.nom = nom; b.setAttribute('aria-label', nom); b.onclick = () => repondre(b, juste); z.appendChild(b); };
    if (q.type === 'paire') for (const n of melanger([q.s.animal, q.s.paire.autre])) ajouter(animaux[n], LE[n], () => n === q.s.animal);
    else for (const m of q.choix) ajouter(`<span>${ecrit(m)}</span>`, m, () => m === q.x.c[q.rang]);
  }
  const LE = Object.fromEntries(VOYAGE4.map(s => [s.animal, s.le]));
  async function repondre(b, juste) {
    const q = etat.q; if (etat.occupe || !q || etat.lu || b.disabled) return; audio();
    if (!juste()) {
      etat.erreurs++; sons.presque(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non');
      if (q.type === 'paire') { dire(`Ça, c'est ${b.dataset.nom}. ${q.s.paire.t}`); montrerChoix(q); return; }
      if (q.type === 'mots') b.disabled = true;
      etat.nbIndices = 2; majIndices(); dire('Pas encore. ' + q.x.aide); return;
    }
    if (q.type === 'suite') {
      q.rang++; b.classList.remove('cible'); b.classList.add('pris'); b.dataset.n = q.rang; b.disabled = true; sons.clic(); if (q.rang < q.x.c.length) { if (etat.montre) montrerChoix(q); return; }
    } else b.classList.add('bon');
    if (q.type === 'paire') {
      etat.occupe = true; sons.bon(); compter(q); dire('Oui ! ' + b.dataset.nom + ' !'); const moi = partie;
      await attendre(reduit ? 400 : 1500); if (moi !== partie) return; etat.iq++; etat.occupe = false; return poserQuestion();
    }
    expliquer(q);
  }
  function montrerChoix(q) { const bon = q.type === 'paire' ? LE[q.s.animal] : q.x.c[q.rang]; [...$('#reponses').children].forEach(b => b.classList.toggle('cible', b.dataset.nom === bon)); }
  // question réussie, dans le grand tour : l'explication reste affichée jusqu'à « Suivant »
  function expliquer(q) {
    compter(q); etat.lu = true; bulle = null; cible = null; sons.bon(); etat.nbIndices = 2; $('#reponses').classList.add('fini'); majIndices(); dire('Bravo ! ' + q.x.aide);
  }
  function suivant() { surligne = null; etiq = null; etat.lu = false; etat.occupe = false; etat.iq++; try { speechSynthesis.cancel(); } catch (e) { /* rien */ } poserQuestion(); }
  // premiers pas : deux pastilles seulement, et le globe se tourne tout seul pour qu'on les voie toutes les deux
  function placerDuo(q) {
    elPastilles.innerHTML = ''; pastilles.length = 0; if (q.type === 'paire') { tourner(q.s.lat * 0.6, q.s.lon, 1, 900); return; }
    const maison = q.type === 'maison', s = maison ? null : q.s, b = VOYAGE4.find(x => x.animal === (maison ? 'renne' : s.avec)), ici = maison ? DEPART : s;
    if (maison) ajouterPastille('maison', DEPART.lat, DEPART.lon, '#ffe9b8', 'la maison', toucherMaison, false); else { const p = ajouterPastille(s.animal, s.lat, s.lon, s.fond, s.le, () => toucherAnimal(s, p), false); }
    const p2 = ajouterPastille(b.animal, b.lat, b.lon, b.fond, b.le, () => toucherAnimal(b, p2), false);
    const m = geo(slerp(vec(ici.lat, ici.lon), vec(b.lat, b.lon), 0.5)); tourner(m.lat, m.lon, 1, 900);
  }

  function indicesDe(q) {
    if (q.x) return q.x.aide ? [q.x.aide] : [`La boussole dit : cap <b>${vent(cap(etat.pos, q.c))[1]}</b>.`];
    if (q.type === 'pays') {
      const v = vent(cap(etat.pos, q.s));
      return [`La boussole dit : cap <b>${v[1]}</b>.`, ...q.s.indices];
    }
    if (q.type === 'continent') return [CONTINENTS[q.code].indice];
    if (q.type === 'ocean') return [OCEANS[q.code].indice];
    return [];
  }
  function majIndices() {
    const q = etat.q, liste = indicesDe(q), ul = $('#indices'), libre = q.type === 'pays' && !q.x;
    const n = libre ? Math.min(liste.length, etat.nbIndices + 1) : Math.min(liste.length, etat.nbIndices - 1);
    ul.innerHTML = liste.slice(0, n).map((t, i) => `<li data-n="${q.x ? (etat.lu ? '✓' : q.enigme ? '➤' : '!') : libre && i === 0 ? '➤' : (libre ? i : i + 1)}"${libre && q.s.saison === i - 1 ? ' class="saison"' : ''}><span>${t}</span></li>`).join('');
    if (q.type === 'pays') { const a = ul.parentElement.querySelector('.aiguille'); if (a) a.style.transform = `rotate(${cap(etat.pos, q.c).toFixed(0)}deg)`; }
    const reste = n < liste.length, quatre = etat.age === 4;
    $('#txt-aide').textContent = etat.lu ? 'Suivant' : quatre || !reste ? 'Montre-moi' : 'Un indice'; $('#ico-aide').hidden = etat.lu;
    $('#btn-aide').dataset.mode = etat.lu ? 'suivant' : quatre || !reste ? 'montrer' : 'indice';
  }

  const lieuCible = q => q.type === 'continent' ? { lat: CONTINENTS[q.code].ref[0], lon: CONTINENTS[q.code].ref[1] }
    : q.type === 'ocean' ? { lat: OCEANS[q.code].ref[0], lon: OCEANS[q.code].ref[1] }
    : q.type === 'maison' ? DEPART : q.type === 'pays' ? { lat: q.c.lat, lon: q.c.lon } : { lat: q.s.lat, lon: q.s.lon };

  // l'aide visuelle : le globe tourne vers la bonne réponse et elle s'illumine
  function montrer() {
    const q = etat.q; etat.montre = true; if (q.type === 'paire' || q.choix) return montrerChoix(q);
    const l = lieuCible(q); bulle = null;     // le globe s'en va : la bulle de l'erreur sortirait de l'écran avec lui
    if (q.type === 'animal' || q.type === 'maison') {
      cible = { ...l, halo: true };
      const p = pastilles.find(x => x.dessin === (q.type === 'maison' ? 'maison' : q.s.animal)); if (p) p.el.classList.add('cible');
      tourner(l.lat * 0.85, l.lon, vue.zoom, 1300);
    } else if (q.type === 'pays') {
      surligne = { pays: new Set([q.c.pays]), depuis: performance.now() }; cible = { ...l, halo: false };
      tourner(l.lat, l.lon, Math.max(vue.zoom, 1.7), 1300);
    } else if (q.type === 'continent') {
      surligne = { cont: q.code, depuis: performance.now() }; cible = { ...l, halo: false };
      tourner(l.lat, l.lon, 1, 1300);
    } else {
      cible = { ...l, halo: true }; montrerEtiquette(OCEANS[q.code].nom, l.lat, l.lon, 6000);
      tourner(l.lat, l.lon, 1, 1300);
    }
    sale = true;
  }
  $('#btn-aide').onclick = () => {
    if (etat.lu) { sons.clic(); return suivant(); }
    if (etat.occupe || !etat.q) return; sons.clic();
    if ($('#btn-aide').dataset.mode === 'indice') { if (etat.q.x && etat.q.x.aide) etat.montre = true; etat.nbIndices++; majIndices(); const l = indicesDe(etat.q); dire(l[Math.min(l.length - 1, etat.q.type === 'pays' && !etat.q.x ? etat.nbIndices : etat.nbIndices - 2)]); }
    else montrer();
  };
  $('#btn-dire').onclick = () => { audio(); const s = muet; muet = false; dire($('#consigne').textContent + ' ' + (etat.q && etat.q.x ? figureDite(G.FIGURES[etat.q.x.fig]) + choixDits(etat.q) + ' ' : '') + [...$('#indices').children].map(li => li.textContent).join(' ')); muet = s; };

  /* ----- 4 ans : on touche les pastilles ----- */
  async function toucherAnimal(s, p) {
    const q = etat.q; if (etat.occupe || !q) return;
    audio();
    if (q.type !== 'animal' || q.s !== s) {
      const voulu = q.type === 'maison' ? 'la maison' : q.s.le;
      sons.presque(); p.el.classList.remove('non'); void p.el.offsetWidth; p.el.classList.add('non');
      etat.erreurs++;
      dire(`Ça, c'est ${s.le}. Cherche ${voulu} !`);
      montrerBulle(`C'est <b>${s.le}</b>.`, s.lat, s.lon, 2600);
      setTimeout(() => { if (etat.q === q && !etat.occupe) montrer(); }, reduit ? 300 : 1500);
      return;
    }
    etat.occupe = true; compter(q); $('#geste').hidden = true; cible = null; p.el.classList.remove('cible');
    const moi = partie;
    sons.bon(); dire('Oui ! ' + s.le + ' !');
    await attendre(reduit ? 200 : 600); if (moi !== partie) return;
    await voler(s); if (moi !== partie) return;
    p.el.classList.add('vu');
    ouvrirCarte(s, false);
  }
  async function toucherMaison() {
    const q = etat.q; if (etat.occupe || !q || q.type !== 'maison') return;
    etat.occupe = true; cible = null; sons.bon(); dire('Oui ! À la maison !');
    const moi = partie;
    await attendre(reduit ? 200 : 500); if (moi !== partie) return;
    await voler(DEPART); if (moi !== partie) return;
    finDuVoyage();
  }

  /* ----- 7 ans : on touche la carte ----- */
  function toucherGlobe(px, py) {
    const q = etat.q; if (etat.occupe || etat.lu || !q || ecran !== 'jeu') return;
    if (q.choix || q.type === 'paire') return;            // la réponse est dans le carnet
    audio(); repere();
    const g = ecranVersGeo(px, py); if (!g) return;
    if (q.type === 'animal' || q.type === 'maison') {     // à 4 ans la carte ne juge pas : elle rappelle seulement quoi chercher
      sons.clic(); return;
    }
    const autour = [[0, 0]]; for (let k = 0; k < 8; k++) autour.push([14 * Math.cos(k * Math.PI / 4), 14 * Math.sin(k * Math.PI / 4)]);
    const lieux = autour.map(([dx, dy]) => ecranVersGeo(px + dx, py + dy)).filter(Boolean).map(l => ({ ...l, pays: paysEn(l.lat, l.lon) }));
    const centre = lieux[0];
    let ok = false, ici = '';
    if (centre.pays) ici = q.type === 'continent' ? CONTINENTS[continentDe(centre.pays, centre.lon)].le : avecArticle(centre.pays.nom);
    else { const o = oceansEn(g.lat, g.lon); ici = o.length ? OCEANS[o[0]].le : 'une mer'; }
    if (q.type === 'pays') ok = lieux.some(l => l.pays && l.pays.nom === q.c.pays);
    else if (q.type === 'continent') ok = centre.pays ? continentDe(centre.pays, centre.lon) === q.code : lieux.filter(l => l.pays && continentDe(l.pays, l.lon) === q.code).length >= 3;
    else ok = !centre.pays && oceansEn(g.lat, g.lon).includes(q.code);
    if (ok) return reussir(q, g);
    // pas encore : on dit où l'on est, dans quelle direction chercher, et l'indice suivant arrive
    etat.erreurs++; sons.presque();
    if (centre.pays) { eclair = { pays: centre.pays, depuis: performance.now() }; sale = true; }
    const l = lieuCible(q), nomCible = q.type === 'pays' ? q.c.le : q.type === 'continent' ? CONTINENTS[q.code].le : OCEANS[q.code].le;
    const pres = angle(vec(g.lat, g.lon), vec(l.lat, l.lon)) < (q.type === 'pays' ? 9 : 0) * D;
    const sens = vent(cap(g, l))[1], Nom = nomCible[0].toUpperCase() + nomCible.slice(1), verbe = q.type === 'pays' && q.c.sont ? 'sont' : 'est';
    const phrase = `${pres ? 'Tu y es presque ! ' : ''}Ici, ${ici.startsWith('les ') ? 'ce sont' : "c'est"} <b>${ici}</b>. ${q.x ? `Cherche ${pres ? 'juste à côté, ' : 'plus '}${sens}.` : `${Nom} ${verbe} ${pres ? 'juste ' : 'plus '}${sens}.`}`;      // le grand tour ne dit pas le nom : c'est lui qu'on cherche
    montrerBulle(phrase, g.lat, g.lon, 5200); dire(phrase);
    const liste = indicesDe(q), max = q.type === 'pays' && !q.x ? liste.length - 1 : liste.length + 1;
    if (etat.nbIndices < max) { etat.nbIndices++; majIndices(); }
    else setTimeout(() => { if (etat.q === q && !etat.occupe) montrer(); }, reduit ? 300 : 1400);
  }
  async function reussir(q, g) {
    if (q.x && !q.enigme) {                              // une question du grand tour : on ne part pas encore
      if (q.type === 'pays') { surligne = { pays: new Set([q.c.pays]), depuis: performance.now() }; montrerEtiquette(q.c.pays, q.c.lat, q.c.lon, 5000); }
      else if (q.type === 'continent') { surligne = { cont: q.code, depuis: performance.now() }; montrerEtiquette(CONTINENTS[q.code].nom, CONTINENTS[q.code].ref[0], CONTINENTS[q.code].ref[1], 5000); }
      else montrerEtiquette(OCEANS[q.code].nom, g.lat, g.lon, 5000);
      $('#geste').hidden = true; return expliquer(q);
    }
    compter(q); etat.occupe = true; $('#geste').hidden = true; cible = null; bulle = null; sons.bon();
    const moi = partie;
    if (q.type === 'pays') {
      surligne = { pays: new Set([q.s.pays]), depuis: performance.now() };
      montrerEtiquette(q.s.pays, q.s.lat, q.s.lon, 3000); dire(`Bravo ! Voici ${q.s.le}.`);
      await attendre(reduit ? 300 : 900); if (moi !== partie) return;
      await voler(q.s); if (moi !== partie) return;
      visites.add(q.s.pays); surligne = null;
      ouvrirCarte(q.s, false);
      return;
    }
    if (q.type === 'continent') { surligne = { cont: q.code, depuis: performance.now() }; const c = CONTINENTS[q.code]; montrerEtiquette(c.nom, c.ref[0], c.ref[1], 2400); dire(`Oui ! C'est ${c.le}.`); }
    else { const o = OCEANS[q.code]; montrerEtiquette(o.nom, g.lat, g.lon, 2400); dire(`Oui ! C'est ${o.le}.`); }
    await attendre(reduit ? 500 : 1700); if (moi !== partie) return;
    if (q.retour) { await tourner(40, -20, 1, 800); if (moi !== partie) return; await voler(DEPART); if (moi !== partie) return; return finDuVoyage(); }
    etat.iq++; etat.occupe = false; poserQuestion();
  }

  /* ----- le vol ----- */
  async function voler(dest) {
    const a = vec(etat.pos.lat, etat.pos.lon), b = vec(dest.lat, dest.lon), w = angle(a, b), moi = partie;
    const trajet = { a: { ...etat.pos }, b: { lat: dest.lat, lon: dest.lon }, t: 0 }; trajets.push(trajet);
    const duree = 1500 + w * 1500, l0 = vue.lam, p0 = vue.phi, z0 = vue.zoom, zVol = Math.min(z0, 1.15);
    sensVeh = dLon(etat.pos.lon, dest.lon) < 0 && etat.veh === 'traineau' ? -1 : 1;
    elVeh.classList.add('vole'); sons.vol(reduit ? 0.3 : duree / 1000); camAnim++;
    await animer(duree, t => {
      if (moi !== partie) return;
      const k = lisse(t), p = geo(slerp(a, b, k)), suit = Math.min(1, t * 3), s = suit * suit * (3 - 2 * suit);
      etat.pos = p; trajet.t = k;
      vue.lam = l0 + dLon(l0, p.lon) * s; vue.phi = p0 + (Math.max(-70, Math.min(70, p.lat * 0.85)) - p0) * s; vue.zoom = z0 + (zVol - z0) * s;
    });
    if (moi !== partie) return;
    etat.pos = { lat: dest.lat, lon: dest.lon }; trajet.t = 1; elVeh.classList.remove('vole'); sensVeh = 1; sale = true;
  }

  /* ======================= Carte de découverte et album ======================= */
  const timbre = (s, cls = '') => `<span class="timbre ${cls}" style="--teinte:${s.teinte}">${objets[s.objet]}</span>`;
  let carteEnCours = null;
  function ouvrirCarte(s, revoir) {
    carteEnCours = { s, revoir };
    $('#carte-timbre').style.setProperty('--teinte', s.teinte); $('#carte-timbre').innerHTML = objets[s.objet];
    $('#carte-objet').textContent = s.nomObjet;
    $('#carte-genre').textContent = GENRES[s.genre]; $('#carte-genre').dataset.genre = s.genre;
    $('#carte-titre').textContent = s.pays || s.lieu; $('#carte-fete').textContent = s.fete; $('#carte-recit').textContent = s.recit;
    $('#carte-ok').textContent = revoir ? 'Fermer' : "Dans l'album !";
    $('#voile-carte').hidden = false; $('#carte-ok').focus({ preventScroll: true });
    if (!revoir) { sons.tampon(); }
    dire(`${s.pays || s.lieu}. ${s.recit}` + (etat.age === 4 && !revoir && etat.timbres.size === 0 ? ' Touche le bouton rouge pour coller le timbre dans ton album.' : ''));
  }
  const boutonCarte = () => etat.age !== 4 || !carteEnCours ? '' : carteEnCours.revoir ? ' Touche le bouton rouge pour fermer.' : ' Touche le bouton rouge pour coller le timbre dans ton album.';   // à 4 ans on ne lit pas le bouton
  $('#carte-dire').onclick = () => { const m = muet; muet = false; dire(`${$('#carte-titre').textContent}. ${$('#carte-fete').textContent}. ${$('#carte-recit').textContent}${boutonCarte()}`); muet = m; };
  $('#carte-ok').onclick = async () => {
    if (!carteEnCours) return;
    const { revoir } = carteEnCours; carteEnCours = null;
    try { speechSynthesis.cancel(); } catch (e) { /* rien */ }
    if (revoir) { $('#voile-carte').hidden = true; if (revoir === 'album') $('#voile-album').hidden = false; return; }
    // le timbre s'envole vers l'album
    const de = $('#carte-timbre').getBoundingClientRect(), vers = $('#btn-album').getBoundingClientRect();
    if (!reduit) {
      const f = document.createElement('div'); f.className = 'envol timbre'; f.style.cssText = `left:${de.left}px;top:${de.top}px;width:${de.width}px;--teinte:${$('#carte-timbre').style.getPropertyValue('--teinte')}`;
      f.innerHTML = $('#carte-timbre').innerHTML; document.body.appendChild(f);
      requestAnimationFrame(() => { f.style.transform = `translate(${vers.left + vers.width / 2 - de.left - de.width / 2}px,${vers.top + vers.height / 2 - de.top - de.height / 2}px) scale(.12) rotate(40deg)`; f.style.opacity = '.3'; });
      setTimeout(() => f.remove(), 850);
    }
    $('#voile-carte').hidden = true; sons.tampon();
    const fini = etat.q ? etat.q.etape : etat.faits; etat.timbres.add(fini); if (fini >= etat.faits) etat.faits = fini + 1;
    ecrire({ ['p' + etat.serie]: etat.faits, ['t' + etat.serie]: [...etat.timbres], ['v' + etat.serie]: { ...lire()['v' + etat.serie], [voyage()[fini].id]: 1 } });
    setTimeout(() => { majAlbum(); const b = $('#btn-album'); b.classList.remove('saute'); void b.offsetWidth; b.classList.add('saute'); }, reduit ? 0 : 700);
    etat.iq = etat.questions.findIndex(q => q.etape >= etat.faits); etat.occupe = false; poserQuestion();
  };
  function majAlbum() {
    $('#compte-album').textContent = etat.timbres.size;
    $('#album-timbres').innerHTML = voyage().map((s, i) => etat.timbres.has(i)
      ? `<li><button type="button" data-i="${i}" aria-label="Revoir ${s.pays || s.lieu}">${timbre(s)}</button>${s.pays || s.lieu}<small>${s.nomObjet}</small></li>`
      : i < etat.faits ? `<li><button type="button" class="vide" data-aller="${i}" aria-label="Aller à l'étape ${i + 1}">?</button><small>${s.titre || `Étape ${i + 1}`}</small></li>`      // une étape sautée au départ : on peut y aller
      : `<li><span class="vide">?</span><small>Étape ${i + 1}</small></li>`).join('');
  }
  $('#album-timbres').onclick = ev => { const v = ev.target.closest('button[data-aller]'); if (v) return allerA(+v.dataset.aller); const b = ev.target.closest('button[data-i]'); if (!b) return; $('#voile-album').hidden = true; ouvrirCarte(voyage()[+b.dataset.i], 'album'); };
  function allerA(i) { if (etat.occupe && !etat.lu) return; $('#voile-album').hidden = true; etat.occupe = false; surligne = null; etiq = null; etat.iq = etat.questions.findIndex(q => q.etape === i); poserQuestion(); }
  const ditAlbum = () => 'Voici ton album. ' + (etat.timbres.size ? (etat.timbres.size > 1 ? `Tu as ${etat.timbres.size} timbres. Touche un timbre pour le revoir.` : 'Tu as un timbre. Touche-le pour le revoir.') : 'Il est encore vide.') + ' Pour fermer, touche la croix.';
  const fermerAlbum = () => { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } $('#voile-album').hidden = true; };
  $('#btn-album').onclick = () => { if (ecran !== 'jeu') return; sons.clic(); majAlbum(); $('#voile-album').hidden = false; $('#album-fermer').focus({ preventScroll: true }); if (etat.age === 4 || neLitPas()) dire(ditAlbum()); };
  $('#album-dire').onclick = () => { const m = muet; muet = false; dire(ditAlbum()); muet = m; };
  $('#album-fermer').onclick = fermerAlbum;
  $('#voile-album').onclick = ev => { if (ev.target === ev.currentTarget) fermerAlbum(); };
  $('#album-recommencer').onclick = () => { $('#voile-album').hidden = true; etat.occupe = false; demarrer(etat.serie, false); };
  $('#album-accueil').onclick = () => { $('#voile-album').hidden = true; versAccueil(); };
  document.addEventListener('keydown', ev => { if (ev.key === 'Escape') { if (!$('#voile-album').hidden) fermerAlbum(); else if (carteEnCours && carteEnCours.revoir) $('#carte-ok').click(); } });

  /* ======================= La fin du voyage ======================= */
  function finDuVoyage() {
    const v = voyage().filter((_, i) => etat.timbres.has(i)); let km = 0, p = DEPART;
    [...v, DEPART].forEach(s => { km += angle(vec(p.lat, p.lon), vec(s.lat, s.lon)) * 6371; p = s; });
    const milliers = Math.round(km / 1000);
    ecran = 'final'; document.body.dataset.ecran = 'final'; etat.occupe = false; etat.q = null;
    ecrire({ ['p' + etat.serie]: 0, ['t' + etat.serie]: [], ['fini' + etat.serie]: true });
    $('#final-chiffres').innerHTML = etat.age === 4
      ? `<b>${v.length}</b> animaux retrouvés · <b>${v.length}</b> timbres · environ <b>${milliers} 000</b> kilomètres`
      : etat.serie === 9 ? `<b>${v.length}</b> pays mystères · environ <b>${milliers} 000</b> kilomètres`
      : `<b>${v.length}</b> pays · <b>6</b> continents · <b>3</b> océans · environ <b>${milliers} 000</b> kilomètres`;
    const retour = { teinte: '#d9f5c9', objet: 'sapin' };
    $('#final-timbres').innerHTML = [...v, retour].map((s, i) => `<li style="--d:${(0.5 + i * 0.16).toFixed(2)}s">${timbre(s)}${s.pays || s.lieu || 'La maison'}</li>`).join('');
    const mot = etat.age === 4
      ? etat.serie === 3 ? 'Bravo ! Tu as trouvé tous les animaux. Quel beau voyage !' : "Bravo ! Tu as fait le tour de la Terre. Partout, les enfants font la fête : parfois dans la neige, parfois au soleil. Pas toujours la même fête, pas toujours le même jour. Et c'est ça qui est beau !"
      : etat.serie === 9 ? "Tu as fait le grand tour ! Tu sais garder un cap, lire un tableau, calculer une distance, une densité ou une heure à l'autre bout du monde. Et tu as vu que chaque peuple a sa façon de fêter la fin de l'année."
      : "Tu as fait le tour de la Terre ! Noël en hiver ou en été, Genna, Diwali, l'Aïd, le Nouvel An chinois ou japonais… et ailleurs encore Hanoukka, la fête juive des lumières. Chaque famille a ses fêtes, ses dates et ses lumières : toutes comptent autant.";
    $('#final-mot').textContent = mot;
    $('#guirlande').innerHTML = Array.from({ length: 16 }, (_, i) => `<i style="--c:${['#ff5f5f', '#ffd23f', '#3ddbb4', '#7fb6ff', '#ff8fd0'][i % 5]};--d:${(i % 4) * 0.4}s;--y:${[20, 14, 8, 14][i % 4]}px"></i>`).join('');
    $('#final-veh').innerHTML = vehicules[etat.veh]; $('#final-maison').innerHTML = animaux.maison;
    // un paquet de Cartes des sciences pour un voyage terminé : un par âge et par jour, pas plus (la raison empêche d'en regagner en boucle)
    let adresse = '';
    try { const j = new Date(), jour = [j.getFullYear(), j.getMonth() + 1, j.getDate()].join('-'); adresse = window.Paquet ? window.Paquet.donner(String(etat.age), `tour-du-monde-${etat.serie}-${jour}`) : ''; } catch (e) { /* pas de cartes : le voyage se fête quand même */ }
    $('#final-paquet').hidden = !adresse; if (adresse) $('#final-paquet').href = adresse;
    $('#final').hidden = false; $('#final-rejouer').focus({ preventScroll: true });
    sons.fete(); lancerFeux(); setTimeout(() => { if (ecran === 'final') dire(mot + boutonFinal()); }, 5200);
    if (!reduit) v.forEach((_, i) => setTimeout(() => { if (ecran === 'final') ton(880 + i * 40, 0, 0.08, 'triangle', 0.04); }, 500 + i * 160));
  }
  $('#final-dire').onclick = () => { const m = muet; muet = false; dire($('#final-mot').textContent + boutonFinal()); muet = m; };
  function boutonFinal() { return etat.age === 4 ? ' Pour repartir en voyage, touche le grand bouton jaune.' : ''; }
  $('#final-rejouer').onclick = () => versAccueil();
  function versAccueil() {
    try { speechSynthesis.cancel(); } catch (e) { /* rien */ }
    partie++; elVeh.classList.remove('vole'); sensVeh = 1; carteEnCours = null; $('#voile-carte').hidden = true;
    arreterFeux(); ecran = 'accueil'; document.body.dataset.ecran = 'accueil'; delete document.body.dataset.age; delete document.body.dataset.serie; delete document.body.dataset.q;
    etat.age = etat.serie = null; etat.q = null; etat.occupe = etat.lu = false;
    $('#final').hidden = true; $('#accueil').hidden = false; elVeh.hidden = true; elPastilles.innerHTML = ''; pastilles.length = 0;
    trajets.length = 0; visites.clear(); surligne = null; cible = null; bulle = etiq = null; $('#geste').hidden = true; $('#zoom').hidden = true;
    vue.zoom = 1; majAccueil(); requestAnimationFrame(mesurer);
  }

  /* ----- feux d'artifice de la fin ----- */
  const feux = { on: false, parts: [], prochain: 0 };
  function lancerFeux() { if (reduit) return; feux.on = true; feux.parts = []; feux.prochain = 0; }
  function arreterFeux() { feux.on = false; const c = $('#feux'); c.getContext('2d').clearRect(0, 0, c.width, c.height); }
  function animerFeux(t, dt) {
    const c = $('#feux'), x = c.getContext('2d'), w = c.clientWidth, h = c.clientHeight;
    if (c.width !== w || c.height !== h) { c.width = w; c.height = h; }
    x.globalCompositeOperation = 'destination-out'; x.fillStyle = 'rgba(0,0,0,.16)'; x.fillRect(0, 0, w, h);   // les traînées s'effacent doucement
    if (t > feux.prochain) {
      feux.prochain = t + 350 + Math.random() * 800;
      const bord = Math.random() < 0.5, cx = w * (bord ? 0.04 + Math.random() * 0.2 : 0.76 + Math.random() * 0.2), cy = h * (0.1 + Math.random() * 0.5);
      const coul = ['#ffd23f', '#ff5fa2', '#7fe3ff', '#3ddbb4', '#ff8f3f', '#fff'][Math.floor(Math.random() * 6)], n = 44, force = Math.min(w, h) * (0.16 + Math.random() * 0.12);
      for (let i = 0; i < n; i++) { const a = i / n * 6.283, v = force * (i % 2 ? 1 : 0.55) * (0.9 + Math.random() * 0.2); feux.parts.push({ x: cx, y: cy, vx: Math.cos(a) * v, vy: Math.sin(a) * v, vie: 1, coul }); }
      if (!muet && ac) souffle(0, 0.5, 900, 200, 0.035);
    }
    x.globalCompositeOperation = 'lighter';
    feux.parts = feux.parts.filter(p => p.vie > 0);
    for (const p of feux.parts) {
      p.x += p.vx * dt; p.y += p.vy * dt; p.vy += 60 * dt; p.vx *= 0.975; p.vy *= 0.975; p.vie -= dt * 0.55;
      x.globalAlpha = Math.max(0, p.vie); x.fillStyle = p.coul; x.beginPath(); x.arc(p.x, p.y, 1.5 + 2.5 * p.vie, 0, 7); x.fill();
    }
    x.globalAlpha = 1; x.globalCompositeOperation = 'source-over';
  }

  /* ======================= Le ciel : étoiles et neige ======================= */
  const cn = $('#neige'), xn = cn.getContext('2d');
  let etoiles = [], flocons = [];
  function semer() {
    const w = cn.clientWidth, h = cn.clientHeight; cn.width = w; cn.height = h;
    const hasard = (() => { let s = 7; return () => (s = (s * 16807) % 2147483647) / 2147483647; })();
    etoiles = Array.from({ length: Math.round(w * h / 9000) }, () => ({ x: hasard() * w, y: hasard() * h, r: 0.5 + hasard() * 1.4, p: hasard() * 6.28 }));
    flocons = Array.from({ length: Math.round(w / 22) }, () => ({ x: Math.random() * w, y: Math.random() * h, r: 1.5 + Math.random() * 3, v: 14 + Math.random() * 26, p: Math.random() * 6.28 }));
    dessinerCiel(0, 0);
  }
  function dessinerCiel(t, dt) {
    const w = cn.width, h = cn.height; xn.clearRect(0, 0, w, h);
    for (const e of etoiles) { xn.globalAlpha = reduit ? 0.7 : 0.45 + 0.4 * Math.sin(t / 900 + e.p); xn.fillStyle = '#fff'; xn.beginPath(); xn.arc(e.x, e.y, e.r, 0, 7); xn.fill(); }
    if (reduit) { xn.globalAlpha = 1; return; }
    xn.globalAlpha = 0.85; xn.fillStyle = '#fff';
    for (const f of flocons) {
      f.y += f.v * dt; f.x += Math.sin(t / 1300 + f.p) * 9 * dt; if (f.y > h + 5) { f.y = -5; f.x = Math.random() * w; }
      xn.beginPath(); xn.arc(f.x, f.y, f.r, 0, 7); xn.fill();
    }
    xn.globalAlpha = 1;
  }

  /* ======================= La boucle ======================= */
  let avant = performance.now();
  function boucle(t) {
    const dt = Math.min(0.05, (t - avant) / 1000); avant = t;
    for (const a of [...anims]) { const k = Math.min(1, (t - a.t0) / a.ms); a.pas(k); sale = true; if (k >= 1) { anims.delete(a); a.fin(); } }
    if (ecran === 'accueil' && !reduit) { vue.lam += 5 * dt; sale = true; }
    if (!doigts.size && (Math.abs(vit.x) > 0.2 || Math.abs(vit.y) > 0.2) && !reduit && base) {   // l'élan du globe
      const k = 1 / (base.R * D), f = dt * 60; vue.lam -= vit.x * k * f; vue.phi += vit.y * k * f; vit.x *= Math.pow(0.94, f); vit.y *= Math.pow(0.94, f); borner();
    }
    if (zoomVoulu !== null) {
      if (reduit || Math.abs(zoomVoulu - vue.zoom) < 0.004) { vue.zoom = zoomVoulu; zoomVoulu = null; } else vue.zoom += (zoomVoulu - vue.zoom) * Math.min(1, dt * 11);
      borner();
    }
    if (surligne && !reduit) sale = true;
    if (sale) { sale = false; dessiner(t); }
    if (!reduit && ecran !== 'final') dessinerCiel(t, dt);      // l'écran final, opaque, cache le ciel : inutile de le repeindre dessous
    if (feux.on) animerFeux(t, dt);
    requestAnimationFrame(boucle);
  }

  /* ======================= L'accueil ======================= */
  let ageChoisi = null;
  const NOMS_VOYAGES = { 3: 'Mes premiers animaux', 4: 'Les animaux du monde', 7: 'Les pays et les océans', 9: 'Le grand tour du monde' };
  function majAccueil() {
    const s = lire();
    document.querySelectorAll('.choix-age').forEach(b => {
      const a = +b.dataset.age; b.setAttribute('aria-pressed', a === ageChoisi);
    });
    document.querySelectorAll('.veh').forEach(b => b.setAttribute('aria-pressed', b.dataset.veh === etat.veh));
    const bp = $('#btn-partir'); bp.disabled = !ageChoisi;
    bp.textContent = !ageChoisi ? 'Choisis ton voyage' : (s['p' + serieDe(ageChoisi)] > 0 ? 'Continuer le voyage' : 'Décoller !');
    const autre = ageChoisi ? autreSerie(serieDe(ageChoisi)) : 0, ba = $('#autre-voyage'); ba.hidden = !autre; ba.textContent = autre > serieDe(ageChoisi || 7) ? 'Le voyage suivant' : "Le voyage d'avant"; ba.dataset.serie = autre;
    if (niveau() !== null) document.querySelectorAll('.choix-age').forEach(b => { b.querySelector('span:last-child').textContent = NOMS_VOYAGES[serieDe(+b.dataset.age)]; });
  }
  $('#choix-4').innerHTML = animaux.manchot; $('#choix-7').innerHTML = divers.globe;
  document.querySelectorAll('.veh').forEach(b => { b.innerHTML = vehicules[b.dataset.veh]; b.onclick = () => { audio(); sons.clic(); etat.veh = b.dataset.veh; ecrire({ veh: etat.veh }); majAccueil(); }; });
  document.querySelectorAll('.choix-age').forEach(b => { b.onclick = () => { audio(); sons.clic(); ageChoisi = +b.dataset.age; majAccueil(); dire(b.querySelector('span:last-child').textContent + (ageChoisi === 4 ? '. Touche le bouton rouge pour partir !' : '')); }; });
  $('#btn-partir').onclick = () => { if (!ageChoisi) return; audio(); sons.bon(); demarrer(serieDe(ageChoisi)); };
  $('#autre-voyage').onclick = () => { audio(); sons.clic(); demandee = +$('#autre-voyage').dataset.serie; majAccueil(); dire(NOMS_VOYAGES[demandee]); };
  const majSon = () => { $('#btn-son').innerHTML = muet ? divers.muet : divers.hautParleur; $('#btn-son').setAttribute('aria-pressed', muet); $('#btn-son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); };
  $('#btn-son').onclick = () => { muet = !muet; ecrire({ muet }); if (muet) { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } } else { audio(); sons.clic(); } majSon(); };
  $('#ico-album').innerHTML = divers.album; $('#ico-aide').innerHTML = divers.aide; $('#fleche').innerHTML = divers.fleche;
  $('#cachet').innerHTML = `<svg viewBox="0 0 120 120" aria-hidden="true"><defs><path id="rond-cachet" d="M60 60m-42 0a42 42 0 1 1 84 0a42 42 0 1 1-84 0"/></defs>
    <g fill="none" stroke="#1d2340" stroke-width="3"><circle cx="60" cy="60" r="55"/><circle cx="60" cy="60" r="30"/><path d="M36 54q6-6 12 0t12 0 12 0 12 0M36 66q6-6 12 0t12 0 12 0 12 0" stroke-width="2.500"/></g>
    <text font-family="Baloo 2,sans-serif" font-weight="800" font-size="11.5" letter-spacing="1" fill="#1d2340"><textPath href="#rond-cachet" textLength="258" lengthAdjust="spacingAndGlyphs">TOUR DU MONDE ★ DÉCEMBRE ★ PAR AVION ★</textPath></text></svg>`;
  for (const id of ['btn-dire', 'carte-dire', 'album-dire', 'final-dire']) $('#' + id).innerHTML = divers.hautParleur;

  /* ----- vérification des positions : chaque étape doit tomber dans le pays annoncé ----- */
  function verifier() {
    const soucis = [];
    VOYAGE7.forEach(s => { const p = paysEn(s.lat, s.lon); if (!p || p.nom !== s.pays) soucis.push(`${s.pays} → ${p ? p.nom : 'mer'}`); });
    G.VOYAGE9.forEach(s => { const p = paysEn(s.lat, s.lon); if (!p || p.nom !== s.pays) soucis.push(`${s.id} → ${p ? p.nom : 'mer'}`); });
    VOYAGE4.concat(G.VOYAGE3).forEach(s => { const p = paysEn(s.lat, s.lon); if ((p ? p.nom : null) !== s.dans) soucis.push(`${s.id} → ${p ? p.nom : 'mer'}`); });
    const f = paysEn(DEPART.lat, DEPART.lon); if (!f || f.nom !== 'France') soucis.push('départ');
    if (soucis.length) console.error('Positions à corriger :', soucis.join(' ; '));
    return soucis;
  }

  /* ======================= Mise en route ======================= */
  const s0 = lire(); muet = !!s0.muet; if (s0.veh && vehicules[s0.veh]) etat.veh = s0.veh;
  majSon(); majAccueil(); verifier();
  mesurer(); semer(); repere();
  new ResizeObserver(() => { mesurer(); }).observe(zone);
  addEventListener('resize', semer);
  document.addEventListener('visibilitychange', () => { if (document.hidden) { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } } });
  document.addEventListener('visibilitychange', () => { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  requestAnimationFrame(boucle);
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(() => { vignettes.clear(); largeurs.clear(); sale = true; });

  // pour les essais automatiques (aucun effet sur le jeu)
  window.__jeu = { toutes: () => { etat.questions = G.VOYAGE9.flatMap((v, i) => v.questions.map(x => enQuestion(x, i, v)).concat({ type: 'pays', etape: i, s: v, c: v, enigme: true, x: { t: v.enigme, aide: '' } })); return etat.questions.length; }, poser: i => { etat.iq = i; etat.occupe = etat.lu = false; poserQuestion(); }, indicer: () => { etat.nbIndices = 2; majIndices(); }, finir: () => { etat.lu = true; etat.nbIndices = 2; majIndices(); }, etat, vue, forcer: () => { sale = true; }, relief, projeter: (lat, lon) => { repere(); return projeter(lat, lon); }, verifier, cap, vent, paysEn, oceansEn, VOYAGE4, VOYAGE7, VOYAGES, LE, tourner, DEPART, lieuCible, avecArticle, PAYS, dernier: () => dernierDit };
})();
