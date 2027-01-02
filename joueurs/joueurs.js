/* Les joueurs : un prénom, un personnage, des points. Chargé dans <head> par tous les jeux, l'île, le sommaire et les cartes :
 *   <script src="../joueurs/joueurs.js"></script>
 * Sans joueur créé, ce fichier ne change rien. S'il manque, les jeux marchent quand même.
 *
 * Où c'est gardé (tout reste sur l'appareil) :
 *   joueurs-v1            { actif, courant, repris, liste: [{ id, nom, perso, couleur, age, grand, pays, cree, tenue, tete, academia }] }
 *                         « courant » (toujours égal à « actif »), « cree » et « tete » viennent des personnages des cartes, réunis ici
 *                         le 24/12/2026 (voir « reprendre les personnages des cartes ») ; « age » est celui du jour « cree », il avance seul
 *   cartes-album-ID       l'album de cartes du joueur ; savoir-ID ce qu'il sait dans les cartes ; partitions-points-ID son carnet de piano
 *   joueurs-compte-ID     le livre de comptes du joueur : { report, lignes } (voir « comptabilité »)
 *   joueurs-sac-ID:CLE    les parties des joueurs qui ne jouent pas en ce moment ; celles du joueur actif gardent leur nom habituel,
 *                         les jeux n'ont donc rien à savoir : changer de joueur range les unes et sort les autres
 *   cookie joueur_ID      une copie du personnage et de son solde, gardée 400 jours (le plus long permis) et renouvelée à chaque
 *                         visite ; elle ne part que vers le dossier joueurs/. Elle sert si la mémoire des jeux a été effacée.
 *
 *   joueurs-corps         la 3D en pied du joueur actif, une image : l'accueil la montre en attendant la vraie (scene.js)
 *   joueurs-image-ID      le portrait en 3D du joueur, fabriqué par la page des joueurs (scene.js) ; sans lui, on montre le dessin plat
 *   joueurs-savoirs-ID    ce que le joueur sait déjà en calcul (calcul.js)
 *   joueurs-francais-ID   ce que le joueur sait déjà en français (francais.js)
 *   joueurs-acquis-ID     ce que ses jeux ont déjà payé (voir « gagner des points en jouant »)
 *   joueurs-liens         { « academia:ID » ou « ile-aux-mots:p7 » : ID } le joueur qui reçoit les points de cet enfant (ailleurs.js)
 *   joueurs-missions-ID   ses missions dans la vraie vie et sa boutique (missions.js)
 *   joueurs-crans-ID      le niveau de l'enfant, jeu par jeu (voir « le niveau »)
 *   joueurs-agenda-ID     le programme de la journée réglé par un parent, et ses rappels (agenda.js)
 *   joueurs-langue-ID     la langue de l'enfant, { l: 'en' } ; joueurs-langue celle de l'appareil tant que personne n'est choisi ; absente, le français (langues.js)
 *   joueurs-decor-ID      le décor qu'il a choisi pour les jeux, 0, 1 ou 2 ; absent, le décor suit le niveau (ton.js)
 *
 * Au-delà de 12 ans, « age » reste à 12, que tous les jeux connaissent, et l'âge vrai va dans « grand » (13 et plus ; 25 et plus : adulte, toujours choisi). « pays » (F, L ou rien) est facultatif.
 * Les deux ne changent que l'allure des pages (cahier/cahier.js) et le départ ; ils ne quittent pas l'appareil : jamais dans le cookie, que le navigateur envoie au site.
 * L'âge se choisit et ne sert qu'à commencer : ensuite, le niveau suit les réussites (voir « le niveau »). Le joueur entre directement dans la série qui convient à son niveau.
 * Une caution prêtée (louer, rendreCaution) n'est ni une dépense ni un gain : sa ligne porte u: 'caution' et s'annule au retour.
 * Les points : une réussite nouvelle dans un jeu = 2, 3 ou 5 selon l'effort qu'elle demande (EFFORT, plus bas), une seule fois même si le jeu recommence à zéro, et moins si elle est trop facile pour le joueur (voir valeur) ; une étoile de plus = 1 ; une mission refaite = 1, une fois par jour, trois fois par mois et par jeu. Les calculs et le français ont leur propre règle (calcul.js, francais.js). */
(function () {
  'use strict';
  var CLE = 'joueurs-v1', COMPTE = 'joueurs-compte-', SAC = 'joueurs-sac-', SAVOIRS = 'joueurs-savoirs-', FRANCAIS = 'joueurs-francais-', IMAGE = 'joueurs-image-', ACQUIS = 'joueurs-acquis-', TRANSIT = 'joueurs-transit', CRANS = 'joueurs-crans-', NIVEAU_MAX = 14, compteFin = false, montrerEntree = null, deuxSeries = false, JOURS = 400;
  var REFAIT = 1, REFAIT_MAX = 1, REFAIT_MOIS = 3, AGE_MIN = 3, AGE_MAX = 12, ADULTE = 25, PAYS = { F: 'France', L: 'Luxembourg' }, SEUIL = 6, LIGNES_MAX = 3000;
  // les parties à ranger quand on change de joueur : la clé de chaque jeu, seule ou suivie de « -quelque chose ». Rien d'autre sur le site n'est
  // touché (Académia et l'Île aux Mots ont déjà leurs propres enfants). Un nouveau jeu s'ajoute ici ; verifier.js signale un oubli.
  var PARTIES = {}; ('briques-v1 zoom-v1 liseur-chinois-v1 ville quantique argent persuasion saveurs chances sommeil plante-v1 frigo-v1 cabine-v1 luxembourg-v1 tour-secrets-v1 parthenon-v1 notredame-v1 pays-v1 baignade-v1 braille-v1 coulisses-v1 habiter-v1 sorties-v1 grandes-cartes-v1 village-v1 films-v1 defis-v1 raconter-v1 notes-v1 origines-v1 philo-v1 frise-v1 gazette-v1 terre-v1 riviere-v1 recits-v1 musiques-v1 oeuvres-v1 scene-v1 ensemble-v1 decouvertes-v1 regards-v1 musee-v1 pomme-v1 enquetes-v1 foire-v1 atelier-robot-v1 algebre-v1 chimie-v1 mythes-v1 sons-v1 vivant-v1 aeroport-v1 atelier-du-peintre-1 atelier-du-peintre-dessins atelier-du-peintre-feuille atelier-formes cahier-ecole cahier-ecriture dojo-karate studio-danse carnet-spectacles carnet-musique instruments-v1 cristaux-v1 tour-sports-v1 notions-v1 calendrier-avent cartes-age'
    + ' chasse-aux-mots chateau-fort circuits-atelier cirque-mots course-dragons-1 cubes-architecte-v1 echecs-royaume ecole-des-lettres ecole-langues-v1 engrenages-atelier fabrique-flocons-v1'
    + ' fabrique-syllabes ferme-quatre-saisons-1 fiesta-des-mots-espagnol fractions-v1 france-progres gardiens-planete hasard-v1 horloge-reveillon-v1 internet-malin-v1'
    + ' jardin-enigmes jeu-3d-abeilles jeu-3d-chantier jeu-3d-egypte jeu-3d-globe jeu-3d-ocean jeu-3d-volcan jeu-artistes jeu-codes jeu-corps jeu-emotions jeu-foret-v1'
    + ' jeu-histoire-v1 jeu-histoires-v1 jeu-monnaie jeu-moulin-v1 jeu-potager-v1 jeu-tresor jeux-age jeux-creuser jeux-derniers jeux-plan jeux-tri labo-couleurs labo-maison labo-matiere ludotheque maison-v1'
    + ' marche-noel-v1 melodies-v1 mesures-v1 meteo-progres metiers-progres metro-v1 microscope-magique-1 mission-fusee musee-dinos noel-autour-du-monde oiseaux-sur-le-fil'
    + ' olympiades-v1 orchestre-lutins-v1 patisserie-v1 petit-train-allemand petits-chefs phare-lumiere pinceau-panda-v1 pixel-atelier planetes-journal planetes-muet'
    + ' questions-v1 planetes-progres pompiers-v1 ponts-progres poste-v1 robot-progres ronde-du-temps route-progres rythmes-v1 safari-3d sante-progres sentier-calculs studio-v1 tables-progres'
    + ' tournee-traineau-v1 train-muet train-voyage voyage-corps voyage-en-ballon-anglais').split(' ').forEach(function (k) { PARTIES[k] = 1; });
  function partie(k) { while (k) { if (Object.prototype.hasOwnProperty.call(PARTIES, k)) return true; var i = k.lastIndexOf('-'); k = i > 0 ? k.slice(0, i) : ''; } return false; }
  var source = document.currentScript ? document.currentScript.src : '', ICI = source.replace(/joueurs\.js.*$/, '') || '../joueurs/';
  var CHEMIN = ICI.replace(/^[a-z]+:\/\/[^\/]*/, '') || '/', S = null;
  try { S = window.localStorage; S.getItem(CLE); } catch (e) { S = null; }      // mémoire refusée : pas de joueurs, les jeux marchent
  var ecrireBrut = S && Storage.prototype.setItem;
  function lire(k, d) { try { var v = JSON.parse(S.getItem(k)); return v && typeof v === 'object' ? v : d; } catch (e) { return d; } }
  function ecrire(k, v) { try { ecrireBrut.call(S, k, typeof v === 'string' ? v : JSON.stringify(v)); return true; } catch (e) { return false; } }
  function entier(x) { x = Math.round(+x); return isFinite(x) ? x : 0; }

  /* ---------- les personnages ---------- */
  var PERSOS = [['renard', 'Le renard'], ['chat', 'Le chat'], ['lapin', 'Le lapin'], ['ours', 'L’ours'], ['panda', 'Le panda'], ['grenouille', 'La grenouille'], ['lion', 'Le lion'], ['hibou', 'Le hibou']];
  var COULEURS = ['#e2543b', '#f2a52b', '#3fa66a', '#2f8fd0', '#7a5bd0', '#e0669c'];
  // un habit par niveau : niveau, points gagnés en tout, identifiant, nom, place (une seule chose par place)
  var HABITS = [[2, 50, 'noeud', 'le nœud papillon', 'cou'], [3, 120, 'casquette', 'la casquette', 'tete'], [4, 220, 'lunettes', 'les lunettes', 'yeux'], [5, 350, 'echarpe', 'l’écharpe', 'cou'], [6, 520, 'cape', 'la cape', 'dos'],
    [7, 750, 'magicien', 'le chapeau de magicien', 'tete'], [8, 1050, 'medaille', 'la médaille', 'cou'], [9, 1400, 'ailes', 'les ailes', 'dos'], [10, 2000, 'couronne', 'la couronne', 'tete']];
  function niveau(gagne) {
    var n = 1, bas = 0, haut = null;
    HABITS.forEach(function (h) { if (gagne >= h[1]) { n = h[0]; bas = h[1]; } else if (haut === null) haut = h; });
    return { n: n, bas: bas, suivant: haut ? { points: haut[1], reste: haut[1] - gagne, id: haut[2], nom: haut[3] } : null };
  }
  function el(cx, cy, rx, ry, c, plus) { return '<ellipse cx="' + cx + '" cy="' + cy + '" rx="' + rx + '" ry="' + ry + '" fill="' + c + '"' + (plus || '') + '/>'; }
  function tr(d, c, plus) { return '<path d="' + d + '" fill="' + c + '"' + (plus || '') + '/>'; }
  var TRAIT = ' stroke="#1d2340" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"', FIL = ' fill="none" stroke="#1d2340" stroke-width="4.500" stroke-linecap="round" stroke-linejoin="round"';
  // l'animal : pelage, ventre et museau, puis ses oreilles et ses marques
  var ANIMAUX = {
    renard: ['#ee7f33', '#fff3e2', tr('M44 62 34 12 82 38Z', '#ee7f33', TRAIT) + tr('M156 62 166 12 118 38Z', '#ee7f33', TRAIT) + tr('M50 48 44 28 64 40ZM150 48 156 28 136 40Z', '#5b2f22'), tr('M38 82Q58 78 84 98 92 118 100 122 108 118 116 98 142 78 162 82 158 128 100 132 42 128 38 82Z', '#fff3e2')],
    chat: ['#8b93a7', '#f3f4f8', tr('M46 58 42 12 84 36Z', '#8b93a7', TRAIT) + tr('M154 58 158 12 116 36Z', '#8b93a7', TRAIT) + tr('M54 44 51 26 68 37ZM146 44 149 26 132 37Z', '#f2a6b8'), el(100, 108, 30, 20, '#f3f4f8') + '<path d="M92 34v14M100 32v18M108 34v14M34 96l24 4M34 112l24-3M166 96l-24 4M166 112l-24-3"' + FIL + '/>'],
    lapin: ['#f2ebe3', '#ffffff', '<g transform="rotate(-9 74 40)">' + el(74, 22, 15, 38, '#f2ebe3', TRAIT) + el(74, 24, 7, 26, '#f5b3c0') + '</g><g transform="rotate(9 126 40)">' + el(126, 22, 15, 38, '#f2ebe3', TRAIT) + el(126, 24, 7, 26, '#f5b3c0') + '</g>', el(100, 110, 27, 18, '#fff') + '<path d="M94 118h12v11H94z" fill="#fff" stroke="#1d2340" stroke-width="3"/>'],
    ours: ['#a06a3f', '#f0d3ab', el(52, 40, 19, 19, '#a06a3f', TRAIT) + el(148, 40, 19, 19, '#a06a3f', TRAIT) + el(52, 41, 9, 9, '#f0d3ab') + el(148, 41, 9, 9, '#f0d3ab'), el(100, 108, 32, 23, '#f0d3ab')],
    panda: ['#ffffff', '#ffffff', el(50, 40, 19, 19, '#2a2d3a', TRAIT) + el(150, 40, 19, 19, '#2a2d3a', TRAIT), '<g transform="rotate(24 72 86)">' + el(72, 86, 17, 22, '#2a2d3a') + '</g><g transform="rotate(-24 128 86)">' + el(128, 86, 17, 22, '#2a2d3a') + '</g>'],
    grenouille: ['#62b84c', '#e6f5c4', el(62, 42, 24, 24, '#62b84c', TRAIT) + el(138, 42, 24, 24, '#62b84c', TRAIT), el(48, 104, 9, 6, '#f19aa0') + el(152, 104, 9, 6, '#f19aa0')],
    lion: ['#f4b942', '#fff0cd', tr('M100 8Q118 6 126 18 146 14 152 32 172 36 170 56 186 70 176 88 184 108 166 118 162 138 142 138 128 152 100 148 72 152 58 138 38 138 34 118 16 108 24 88 14 70 30 56 28 36 48 32 54 14 74 18 82 6 100 8Z', '#b8602a', TRAIT) + el(50, 46, 14, 14, '#f4b942', TRAIT) + el(150, 46, 14, 14, '#f4b942', TRAIT), el(100, 110, 29, 20, '#fff0cd')],
    hibou: ['#8a6bb0', '#efe3f7', tr('M50 50 42 14 82 34ZM150 50 158 14 118 34Z', '#8a6bb0', TRAIT), el(73, 84, 27, 27, '#efe3f7') + el(127, 84, 27, 27, '#efe3f7')]
  };
  function habit(id, c) {
    if (id === 'cape') return tr('M66 142Q26 176 24 232 60 244 100 236 140 244 176 232 174 176 134 142Z', c, TRAIT);
    if (id === 'ailes') return tr('M66 158Q26 116 8 134 4 158 18 168 6 180 22 194 26 212 62 202ZM134 158Q174 116 192 134 196 158 182 168 194 180 178 194 174 212 138 202Z', '#e8f4ff', TRAIT);
    if (id === 'noeud') return tr('M100 150 72 137V166ZM100 150 128 137V166Z', c, TRAIT) + el(100, 151, 8, 8, '#fff', TRAIT);
    if (id === 'echarpe') return tr('M58 138Q100 162 142 138L146 154Q132 164 122 166L128 204 104 206 102 170Q76 168 54 154Z', c, TRAIT);
    if (id === 'medaille') return '<path d="M74 142 100 178 126 142" fill="none" stroke="' + c + '" stroke-width="9"/>' + el(100, 186, 15, 15, '#f6c85f', TRAIT) + tr('M100 176l3 7 7 .5-5.500 4.500 2 7-6.500-4-6.500 4 2-7-5.500-4.500 7-.5Z', '#1d2340');
    if (id === 'lunettes') return '<g stroke="#1d2340" stroke-width="6" fill="#fff" fill-opacity=".35">' + '<circle cx="73" cy="86" r="21"/><circle cx="127" cy="86" r="21"/><path d="M94 84q6-5 12 0M52 82 36 76M148 82l16-6" fill="none"/></g>';
    if (id === 'casquette') return tr('M52 54Q54 12 100 12 146 12 148 54Z', c, TRAIT) + tr('M52 54Q92 42 176 60 172 70 146 66 96 58 52 62Z', c, TRAIT) + el(100, 12, 6, 5, '#fff', TRAIT);
    if (id === 'magicien') return tr('M58 54 104-34 142 54Z', c, TRAIT) + tr('M34 56Q100 36 166 56 164 70 100 66 36 70 34 56Z', c, TRAIT) + tr('M100 10l4 9 10 1-7.500 6.500 2 10-8.500-5-8.500 5 2-10L86 20l10-1Z', '#f6c85f');
    if (id === 'couronne') return tr('M54 54 48 8 76 28 100 0 124 28 152 8 146 54Q100 42 54 54Z', '#f6c85f', TRAIT) + el(100, 34, 7, 7, '#e2543b') + el(72, 40, 5, 5, '#2f8fd0') + el(128, 40, 5, 5, '#2f8fd0');
    return '';
  }
  // dessin(joueur, 'tete') : le visage seul, pour les pastilles
  function signature(j) { return [1, j.perso, j.couleur, JSON.stringify(j.tenue || {})].join('|'); }
  function dessin(j, cadre, plat) {
    if (cadre === 'tete' && j.id && !plat && S) { var im = lire(IMAGE + j.id, null); if (im && im.s === signature(j) && /^data:image\/(webp|png);base64,[A-Za-z0-9+\/=]+$/.test(im.u)) return '<img class="portrait" src="' + im.u + '" alt="" style="width:100%;height:100%;object-fit:contain;display:block">'; }
    var a = ANIMAUX[j.perso] || ANIMAUX.renard, c = COULEURS.indexOf(j.couleur) >= 0 ? j.couleur : COULEURS[0], t = j.tenue || {}, p = a[0], tete = cadre === 'tete';
    var ventre = j.perso === 'panda' ? '#2a2d3a' : p, h = '';
    if (!tete) h += habit(t.dos, c) + el(76, 236, 24, 13, ventre, TRAIT) + el(124, 236, 24, 13, ventre, TRAIT) + tr('M62 140Q42 190 58 230 100 246 142 230 158 190 138 140Z', p, TRAIT)
      + tr('M72 178Q100 162 128 178 134 212 122 230 100 236 78 230 66 212 72 178Z', a[1]) + tr('M58 152Q32 170 34 196 46 206 56 192ZM142 152Q168 170 166 196 154 206 144 192Z', ventre, TRAIT);
    h += a[2] + (j.perso === 'lion' ? el(100, 88, 56, 52, p) : el(100, 84, 66, 58, p, TRAIT)) + a[3];
    if (j.perso === 'grenouille') h += el(62, 42, 13, 13, '#fff') + el(138, 42, 13, 13, '#fff') + el(64, 43, 7, 8, '#1d2340') + el(136, 43, 7, 8, '#1d2340') + '<path d="M62 98Q100 132 138 98M94 84v1M106 84v1"' + FIL + '/>';
    else h += el(73, 86, 8, 10, '#1d2340') + el(127, 86, 8, 10, '#1d2340') + el(76, 82, 3, 3.5, '#fff') + el(130, 82, 3, 3.5, '#fff')
      + (j.perso === 'hibou' ? tr('M88 98h24l-12 20Z', '#f2a52b', TRAIT) : el(100, 101, 9, 6.5, '#1d2340') + '<path d="M100 107v5M100 112q-8 10-17 3M100 112q8 10 17 3"' + FIL + '/>');
    h += (j.perso === 'grenouille' && t.yeux ? '<g transform="translate(-23 -47) scale(1.230 1.040)">' + habit(t.yeux, c) + '</g>' : habit(t.yeux, c)) + (tete ? '' : habit(t.cou, c)) + habit(t.tete, c);
    return '<svg viewBox="' + (tete ? '14 -38 172 190' : '0 -38 200 292') + '" aria-hidden="true" focusable="false">' + h + '</svg>';
  }

  /* ---------- la langue : tout reste écrit en français ici et dans les jeux, langues.js traduit ce qui se voit et ce qui se dit ----------
   * langue() : 'fr' ou celle de l'enfant ; langue('en') la retient. L'adresse « ?langue=en » passe avant. */
  var LANGUE = 'joueurs-langue', langueLue = '';
  function langue(v) {
    var j = S && actif(), k = LANGUE + (j ? '-' + j.id : ''), l; if (v) { if (S) ecrire(k, { l: v }); return v; } if (langueLue) return langueLue;
    l = (/[?&]langue=([a-z]{2,3})(?:&|$)/.exec(location.search) || [])[1]; if (l && S && !j) ecrire(k, { l: l });
    if (!l) { l = lire(k, null) || lire(LANGUE, null); l = l && /^[a-z]{2,3}$/.test(l.l) ? l.l : 'fr'; } return langueLue = l;
  }
  function traduit(nom) { return !window.Langues || !window.Langues.active || window.Langues.a(nom); }      // en français, tout est là ; ailleurs, seulement si ces textes sont traduits
  function avecLangues(f) {
    if (window.Langues) { f(window.Langues); return; }
    ['textes/liste.js', 'langues.js'].forEach(function (u, i) { var s = document.createElement('script'); s.async = false; s.src = ICI + u; if (i) s.onload = function () { if (window.Langues) f(window.Langues); }; document.head.appendChild(s); });
  }
  function boutonLangue(classe) {      // le drapeau de la langue du moment : on le touche, on voit tous les autres
    var b = document.createElement('button'), i = document.createElement('i'); b.type = 'button'; b.className = classe || 'langue'; b.setAttribute('aria-label', 'Choisir la langue'); b.style.cssText = 'box-sizing:border-box;width:52px;height:44px;padding:0;border:3px solid #1d2340;border-radius:24px;background:#fff8ec;display:inline-flex;align-items:center;justify-content:center;cursor:pointer;flex:none';
    i.style.cssText = 'display:block;width:30px;height:20px;border-radius:4px;overflow:hidden;box-shadow:0 0 0 1.500px #1d2340;background:linear-gradient(90deg,#23408f 33.300%,#fff 33.300% 66.600%,#d8283c 66.600%)'; b.appendChild(i);
    if (langue() !== 'fr') avecLangues(function (L) { i.innerHTML = L.drapeau(L.langue); var d = i.firstElementChild; if (d) d.style.cssText = 'display:block;width:30px;height:20px'; });
    b.onclick = function () { avecLangues(function (L) { L.choisir(); }); }; return b;
  }

  // une page qui écrit <header data-langue> reçoit le drapeau au bout de son en-tête (data-langue="fr", les paroles d'une chanson, n'en veut pas)
  document.addEventListener('DOMContentLoaded', function () { [].forEach.call(document.querySelectorAll('[data-langue=""]'), function (e) { e.appendChild(boutonLangue()); }); });

  /* ---------- la liste ---------- */
  function propre(nom) { return String(nom == null ? '' : nom).replace(/[<>&"\u0000-\u001f]/g, '').replace(/\s+/g, ' ').trim().slice(0, 14); }
  function ageJuste(a) { a = entier(a) || 4; return String(Math.max(AGE_MIN, Math.min(AGE_MAX, a))); }
  function vraiAge(j) { return j ? +j.grand || +j.age : 0; }
  // « age » pour les jeux, « grand » à côté ; on ne devient pas « adulte » tout seul en vieillissant ici : c'est un choix
  function poserAge(j, a) { a = entier(a); j.age = ageJuste(a); if (a > AGE_MAX) j.grand = Math.min(99, a); else delete j.grand; return j; }
  function vieillir(a, ans) { return a < ADULTE ? Math.min(ADULTE - 1, a + ans) : a + ans; }
  function ditAge(j) { var a = vraiAge(j); return a >= ADULTE ? 'Adulte' : a >= 18 ? '18 ans et plus' : a + ' ans'; }
  // laquelle des deux séries d'un jeu à deux séries convient à ce joueur : d'après son niveau (voir « le niveau »), pas son âge. jeu : dans ce jeu-là ; sans lui, en général
  function palier(j, jeu) {
    if (!j.id || !S) return +j.age < SEUIL ? '4' : '7'; var g = jeu && crans(j).g[jeu], f = force(j, jeu);
    return f >= SEUIL ? '7' : g && g[3] === '7' && f >= SEUIL - 0.6 ? '7' : '4';      // un peu d'élan : on ne redescend pas pour une seule erreur
  }
  var AN = 365.25 * 864e5;
  function tout() {
    var d = S && lire(CLE, null), vus = {};
    if (!d || !Array.isArray(d.liste)) return { actif: '', repris: {}, liste: [] };
    d.liste = d.liste.filter(function (j) { return j && /^[a-z0-9]{3,16}$/.test(j.id) && !vus[j.id] && (vus[j.id] = 1); }).map(function (j) {
      var t = Date.parse(j.cree), ans = t ? Math.max(0, Math.floor((Date.now() - t) / AN)) : 0;      // une année passée est un an de plus
      var x = { id: j.id, nom: propre(j.nom) || 'Joueur', perso: ANIMAUX[j.perso] ? j.perso : 'renard', couleur: COULEURS.indexOf(j.couleur) >= 0 ? j.couleur : COULEURS[0], tenue: j.tenue && typeof j.tenue === 'object' ? j.tenue : {} };
      poserAge(x, vieillir(entier(j.grand) > AGE_MAX ? entier(j.grand) : +ageJuste(j.age), ans)); if (PAYS[j.pays]) x.pays = j.pays;
      x.cree = new Date(t ? t + ans * AN : Date.now()).toISOString(); if (j.tete) x.tete = String(j.tete); if (j.academia) x.academia = j.academia;
      return x;
    });
    if (!vus[d.actif]) d.actif = '';
    return { actif: d.actif, repris: d.repris && typeof d.repris === 'object' ? d.repris : {}, liste: d.liste };
  }
  function garder(d) {
    return ecrire(CLE, { actif: d.actif, courant: d.actif || null, repris: d.repris || {}, liste: d.liste.map(function (j) { var x = {}; Object.keys(j).forEach(function (k) { x[k] = j[k]; }); x.age = +ageJuste(j.age); return x; }) });
  }
  function un(id) { return tout().liste.filter(function (j) { return j.id === id; })[0] || null; }
  function partieDe(id, k) { var a = actif(); return lire(a && a.id === id ? k : SAC + id + ':' + k, null); }      // la partie d'un joueur, qu'il joue en ce moment ou non
  function actif() { var d = tout(); return d.actif ? un(d.actif) : null; }

  /* ---------- la comptabilité ----------
   * Chaque mouvement est une ligne qu'on n'efface jamais : { n numéro, t date, p points (+ ou -), q sorte, m motif, j jeu, s solde après, a ligne annulée }.
   * q : 'jeu' gagné en jouant, 'faute' perdu sur une erreur facile, 'plus' donné par un parent, 'moins' retiré par un parent, 'annule' l'écriture inverse d'une ligne, 'report' retrouvé.
   * Une erreur se corrige par une écriture inverse, comme dans un vrai livre. Le solde ne descend jamais sous zéro.
   * Les plus vieilles lignes (au-delà de 3000) sont additionnées dans « report ». */
  function livre(id) {
    var c = S && lire(COMPTE + id, null), r = c && c.report && typeof c.report === 'object' ? c.report : {};
    return { report: { n: Math.max(0, entier(r.n)), jeu: Math.max(0, entier(r.jeu)), plus: Math.max(0, entier(r.plus)), moins: Math.max(0, entier(r.moins)), faute: Math.max(0, entier(r.faute)) },
      lignes: (c && Array.isArray(c.lignes) ? c.lignes : []).filter(function (l) { return l && isFinite(l.p) && isFinite(l.n); }) };
  }
  function compte(id) {
    var l = livre(id), r = l.report, t = { jeu: r.jeu, plus: r.plus, moins: r.moins, faute: r.faute }, par = {}, s = r.jeu + r.plus - r.moins - r.faute, juste = s >= 0, avant = r.n;
    l.lignes.forEach(function (x) {
      par[x.n] = x; s += x.p;
      if (x.s !== s || x.n !== avant + 1) juste = false; avant = x.n;
      if (x.q === 'annule') { var o = par[x.a]; if (o) { t[o.q === 'report' ? 'plus' : o.q] -= Math.abs(o.p); o.annulee = true; } else juste = false; }
      else if (x.q === 'moins' || x.q === 'faute') t[x.q] -= x.p; else t[x.q === 'jeu' ? 'jeu' : 'plus'] += x.p;
    });
    if (t.jeu + t.plus - t.moins - t.faute !== s) juste = false;
    return { solde: s, jeu: t.jeu, plus: t.plus, moins: t.moins, faute: t.faute, gagne: t.jeu + t.plus, lignes: l.lignes, report: r, juste: juste };
  }
  function mouvement(id, points, sorte, motif, plus) {
    points = entier(points); if (!S || !points || !un(id)) return null;
    var l = livre(id), c = compte(id), d = l.lignes[l.lignes.length - 1];
    if (c.solde + points < 0) points = -c.solde;                                 // on ne retire que ce qu'il y a
    if (!points) return null;
    var x = { n: (d ? d.n : l.report.n) + 1, t: Date.now(), p: points, q: sorte, m: String(motif || '').slice(0, 80), s: c.solde + points };
    if (plus) Object.keys(plus).forEach(function (k) { x[k] = plus[k]; });
    l.lignes.push(x);
    while (l.lignes.length > LIGNES_MAX) archiver(l);
    if (!ecrire(COMPTE + id, l)) return null;
    var h = sorte === 'jeu' && nouvelHabit(c.gagne, c.gagne + points), j = un(id);
    if (h && !j.tenue[h[4]]) { j.tenue[h[4]] = h[2]; modifier(id, { tenue: j.tenue }); }      // un habit gagné se porte tout de suite, si la place est libre : un petit n'a rien à chercher
    copier(id);
    if (h) x.habit = h[0];                                                       // pour l'annonce ; rien de plus dans le livre
    return x;
  }
  function nouvelHabit(avant, apres) { return HABITS.filter(function (h) { return avant < h[1] && apres >= h[1]; }).pop() || null; }
  function archiver(l) {      // on ne range que des lignes qui ne seront plus citées : une annulation part avec sa ligne
    var vieux = l.lignes.splice(0, 500), noms = {}, r = l.report;
    vieux.forEach(function (x) { noms[x.n] = x; });
    l.lignes.forEach(function (x) { if (x.q === 'annule' && noms[x.a]) { noms[x.a].garder = 1; } });
    vieux.forEach(function (x) {
      if (x.q === 'annule') { var o = noms[x.a]; if (o) r[o.q === 'jeu' || o.q === 'moins' || o.q === 'faute' ? o.q : 'plus'] -= Math.abs(o.p); }
      else if (x.q === 'moins' || x.q === 'faute') r[x.q] -= x.p; else r[x.q === 'jeu' ? 'jeu' : 'plus'] += x.p;
      r.n = x.n;
    });
    l.lignes.forEach(function (x) { if (x.q === 'annule' && noms[x.a]) { x.q = noms[x.a].p < 0 ? 'plus' : 'moins'; x.m = 'Correction : ' + x.m; delete x.a; } });
  }
  function annuler(id, n, motif) {
    var c = compte(id), o = c.lignes.filter(function (x) { return x.n === n; })[0];
    if (!o || o.q === 'annule' || o.annulee || c.solde - o.p < 0) return null;
    return mouvement(id, -o.p, 'annule', motif || 'Annule la ligne ' + n, { a: n });
  }
  /* Louer (les voitures en libre-service de jeu-ville) : un prix, dépensé, et une caution, prêtée. Le jeu a montré les deux et l'enfant a dit oui.
   * Deux lignes « moins » : u 'achat' (le prix), u 'caution'. Tout ou rien : s'il manque un point, rien ne bouge. Une seule caution à la fois, jamais de dette.
   * Rendre la caution annule sa ligne : ce n'est pas un gain, faire des tours ne rapporte donc rien. « garde » : ce qui n'est pas rendu, une ligne à part.
   * Une caution oubliée revient entière toute seule après un jour, à la première page ouverte : l'enfant ne perd rien parce qu'il a fermé la page. */
  function caution(id) { return compte(id).lignes.filter(function (x) { return x.u === 'caution' && x.q === 'moins' && !x.annulee; })[0] || null; }
  function louer(id, prix, gage, motif) {
    var a = null, b = null; prix = Math.max(0, entier(prix)); gage = Math.max(0, entier(gage));
    if (!S || !un(id) || !(prix + gage) || caution(id) || compte(id).solde < prix + gage) return null;
    if (prix && !(a = mouvement(id, -prix, 'moins', motif || 'Voiture en libre-service', { u: 'achat', j: JEU }))) return null;
    if (gage && !(b = mouvement(id, -gage, 'moins', 'Caution de la voiture : elle revient au retour', { u: 'caution', j: JEU }))) { if (a) annuler(id, a.n); return null; }
    return { prix: prix, caution: gage, n: b ? b.n : 0, solde: compte(id).solde };
  }
  function retirer(id, n) { return louer(id, n, 0, 'Retrait : dans mon porte-monnaie de Curiopolis'); }      // la banque : des points, vers le porte-monnaie de la ville (1 point = 1 curio) ; ce qui a été gagné en tout ne change pas
  function rendreCaution(id, garde, motif) {      // rend ce qui est revenu, ou null s'il n'y avait pas de caution
    var o = caution(id); if (!o) return null; garde = Math.min(Math.max(0, entier(garde)), -o.p);
    if (!annuler(id, o.n, motif || 'Caution rendue : la voiture est bien rentrée')) return null;
    if (garde) mouvement(id, -garde, 'moins', 'Caution : une partie gardée, des erreurs pas rattrapées', { u: 'gage', j: JEU });
    return -o.p - garde;
  }
  function cautionOubliee(id) { var o = caution(id); if (o && Date.now() - o.t > 864e5) rendreCaution(id, 0, 'Caution rendue : la voiture est rentrée toute seule'); }

  /* ---------- la copie dans un cookie ---------- */
  function cookie(nom, v, jours) { try { document.cookie = nom + '=' + encodeURIComponent(v) + '; path=' + CHEMIN + '; max-age=' + Math.round(jours * 86400) + '; samesite=lax' + (location.protocol === 'https:' ? '; secure' : ''); } catch (e) { /* cookies refusés */ } }
  function copier(id) { var j = un(id), c; if (!j) return; c = compte(id); cookie('joueur_' + id, JSON.stringify([1, j.nom, j.perso, COULEURS.indexOf(j.couleur), j.age, c.jeu, c.plus, c.moins, j.tenue, c.faute]), JOURS); }
  function copierTout() { var d = tout(); d.liste.forEach(function (j) { copier(j.id); }); if (d.liste.length) cookie('joueur_actif', d.actif, JOURS); }
  // ne se lit que dans joueurs/ : si la mémoire est vide et qu'il reste des cookies, les joueurs reviennent avec leur solde
  function retrouver() {
    if (!S || tout().liste.length) return 0;
    var l = [], a = '';
    document.cookie.split('; ').forEach(function (m) {
      var i = m.indexOf('='), nom = m.slice(0, i), v;
      try { v = decodeURIComponent(m.slice(i + 1)); if (nom === 'joueur_actif') { a = v; return; } if (!/^joueur_[a-z0-9]{3,16}$/.test(nom)) return; v = JSON.parse(v); } catch (e) { return; }
      if (!Array.isArray(v) || v[0] !== 1) return;
      l.push({ id: nom.slice(7), nom: v[1], perso: v[2], couleur: COULEURS[v[3]], age: v[4], tenue: v[8], p: [v[5], v[6], v[7], v[9]].map(function (x) { return Math.max(0, entier(x)); }) });
    });
    if (!l.length) return 0;
    l.forEach(function (j) { var p = j.p; delete j.p; if (p[2] + p[3] > p[0] + p[1]) { p[2] = Math.min(p[2], p[0] + p[1]); p[3] = p[0] + p[1] - p[2]; } if (!S.getItem(COMPTE + j.id)) ecrire(COMPTE + j.id, { report: { n: 0, jeu: p[0], plus: p[1], moins: p[2], faute: p[3] }, lignes: [] }); });
    garder({ actif: l.some(function (j) { return j.id === a; }) ? a : l[0].id, liste: l });
    return l.length;
  }

  /* ---------- changer de joueur : chacun retrouve ses parties ---------- */
  function cles() { var l = []; for (var i = 0; i < S.length; i++) l.push(S.key(i)); return l; }
  function bouger(de, vers) { var v = S.getItem(de); if (v === null) return; S.removeItem(de); if (!ecrire(vers, v)) ecrire(de, v); }
  function deplacer(t) {
    var p = SAC + t.vers + ':';
    if (t.de && !t.sorti) { cles().forEach(function (k) { if (partie(k)) bouger(k, SAC + t.de + ':' + k); }); }
    t.sorti = true; ecrire(TRANSIT, t);
    cles().forEach(function (k) { if (k.indexOf(p) === 0) bouger(k, k.slice(p.length)); });
    var d = tout(); d.actif = t.vers; garder(d); S.removeItem(TRANSIT); cookie('joueur_actif', t.vers, JOURS); actifIci = t.vers;
  }
  function choisir(id) {
    var d = tout(); if (!S || !un(id)) return false; if (d.actif === id) return true;
    var t = { de: d.actif, vers: id, sorti: false }; ecrire(TRANSIT, t); deplacer(t);
    accorder(); return true;
  }
  function accorder() { var j = actif(); if (j) ['jeux-age', 'cartes-age', 'partitions-age'].forEach(function (k) { if (S.getItem(k) !== palier(j)) ecrire(k, palier(j)); }); }     // le sommaire et les cartes suivent l'âge du joueur
  function creer(o) {
    if (!S) return null; var d = tout(), id; do id = 'j' + Date.now().toString(36).slice(-6) + Math.floor(Math.random() * 1296).toString(36); while (un(id));
    if (d.liste.length >= 8) return null;
    var j = { id: id, nom: propre(o.nom) || 'Joueur', perso: o.perso, couleur: o.couleur, cree: new Date().toISOString(), tenue: {} }, p = palier({ age: ageJuste(o.age) });
    poserAge(j, o.age); if (PAYS[o.pays]) j.pays = o.pays; if (o.tete) j.tete = o.tete; if (o.academia) j.academia = o.academia;
    if (!d.repris[p] && S.getItem('cartes-album-' + p) !== null && ecrire(album(j), S.getItem('cartes-album-' + p))) d.repris[p] = id;      // l'album d'avant les joueurs, s'il y en a un de cet âge, revient au premier
    d.liste.push(j);
    if (!garder(d)) return null;
    choisir(id); copierTout();                                                  // le premier joueur garde les parties déjà commencées sur l'appareil
    try { if (navigator.storage && navigator.storage.persist) navigator.storage.persist().catch(function () { }); } catch (e) { /* le navigateur décide */ }
    return un(id);
  }
  function modifier(id, o) {
    if (o.age !== undefined) deplacerNiveau(id, depart(poserAge({}, o.age)));
    var d = tout(); d.liste.forEach(function (j) { if (j.id === id) { if (o.age !== undefined && vraiAge(poserAge({}, o.age)) !== vraiAge(j)) { j.cree = new Date().toISOString(); poserAge(j, o.age); } if (o.pays !== undefined) { if (PAYS[o.pays]) j.pays = o.pays; else delete j.pays; } ['nom', 'perso', 'couleur', 'tenue'].forEach(function (k) { if (o[k] !== undefined) j[k] = o[k]; }); } });
    garder(d); copier(id); accorder(); return un(id);
  }
  function supprimer(id) {
    var d = tout(), a = d.actif === id; d.liste = d.liste.filter(function (j) { return j.id !== id; }); if (a) d.actif = '';
    cles().forEach(function (k) { if (k === COMPTE + id || PROPRES.some(function (p) { return k === p + id; }) || k === SAVOIRS + id || k === FRANCAIS + id || k === IMAGE + id || k === 'joueurs-corps' && (lire(k, null) || {}).id === id || k === ACQUIS + id || k === CRANS + id || k === 'joueurs-decor-' + id || k === LANGUE + '-' + id || k === 'joueurs-citations-' + id || k === 'joueurs-briques-' + id || k === 'citations-' + id || k === 'joueurs-missions-' + id || k === 'joueurs-agenda-' + id || k === 'iam-' + id || k.indexOf(SAC + id + ':') === 0 || a && partie(k)) S.removeItem(k); });
    var u = lire('univers-temps', null); if (u && typeof u === 'object') { [id, 'lueurs ' + id, 'vie ' + id].forEach(function (k) { delete u[k]; }); S.setItem('univers-temps', JSON.stringify(u)); }      // « Le temps » : son niveau, ses lumières, son histoire
    garder(d); cookie('joueur_' + id, '', 0); if (a && d.liste.length) choisir(d.liste[0].id); if (!d.liste.length) cookie('joueur_actif', '', 0);
  }

  /* ---------- gagner des points en jouant ----------
   * On regarde ce que le jeu enregistre : une mission, une étoile ou une étape de plus qu'avant, c'est une réussite.
   * Les réglages, les dessins gardés et les compteurs ne comptent pas. */
  var JEU = (/\/(jeu-[\w-]+)\/(?:[\w-]+\.html)?$/.exec(location.pathname) || [])[1] || '', PORTE = /\/(?:index\.html)?$/.test(location.pathname);      // un deuxième écran du jeu (vol.html, records.html…) compte pour ce jeu ; ses portes d'entrée, elles, sont sur sa première page
  var SANS = /^(son|muet|age|prise|serie|series|fois|vu|vus|paquets|recus|jour|date|galerie|dessins|palette|tour|ou|srs|mots|record|metres|robe|libre|biblio|films|flocons|lettre|boucle|airs|boite|brouillon|songs|slot|eye|prenom|cahier|niveau|mode|parties|aveugle|lire|defis|cours|ecrit|photos|album|carnet|boule|qualite|encours)$/;
  var SEUL = { 'labo-couleurs': 'tour', 'ecole-des-lettres': 'pages' };          // ces deux jeux n'ont qu'un endroit qui dise « c'est réussi » ; au labo, trois mélanges en font une aussi (voir trois)
  function trois(b) { var o = b && b.ou || {}, r = {}; [4, 7, 9].forEach(function (g) { r[g] = Math.floor((+o[g] || 0) / 3); }); return r; }
  function neuf(a, b) {        // y a-t-il dans b une réussite qui n'était pas dans a ?
    if (typeof b === 'number') return b > (typeof a === 'number' ? a : 0);
    if (b === true) return !a;
    if (typeof b === 'string') return false;
    if (Array.isArray(b)) {
      a = Array.isArray(a) ? a : [];
      if (b.length > a.length && b.some(function (x) { return x !== 0 && x !== false && x !== null || a.length || b.length === 1; })) return true;
      return b.some(function (x, i) { return typeof x === 'number' && b.length === a.length ? x > a[i] : x && typeof x === 'object' && neuf(a[i], x) || x === true && !a[i]; });
    }
    if (b && typeof b === 'object') { a = a && typeof a === 'object' ? a : {}; return Object.keys(b).some(function (k) { return !SANS.test(k) && neuf(a[k], b[k]); }); }
    return false;
  }
  /* Une réussite n'est payée qu'une fois, même si le jeu remet sa progression à zéro (« Recommencer ») ou compte les fois : joueurs-acquis-ID garde, jeu par jeu,
   * le plus haut déjà atteint, { chemin: nombre }. Un tableau est une liste de réussites (« ~valeur ») s'il s'allonge sans doublon, sinon une case par mission. */
  var COMPTEURS = { 'horloge-reveillon-v1': 'fini', 'pinceau-panda-v1': 'faites', 'cahier-ecriture': 'fait', 'tournee-traineau-v1': 'bonus', 'labo-couleurs': 'tour' };      // champs qui comptent les fois : seule la première est nouvelle
  // ici un nombre dit jusqu'où l'on est allé, chaque pas est nouveau ; ailleurs, ce sont les étoiles d'une mission, et mieux la réussir vaut 1 point
  var ETAPES = /^(circuits-atelier|phare-lumiere|engrenages-atelier|planetes-progres|jeu-3d-ocean|train-voyage|jeu-moulin-v1|labo-couleurs)$/;
  function utile(cle, x) {      // la partie enregistrée, sans les réglages ni les compteurs
    var seul = SEUL[cle], o = {};
    function tailler(x, une) {
      if (Array.isArray(x)) return x.map(function (y) { return tailler(y, une); });
      if (x && typeof x === 'object') { var r = {}; Object.keys(x).forEach(function (k) { if (!SANS.test(k)) r[k] = tailler(x[k], une || k === COMPTEURS[cle]); }); return r; }
      return x === true || une && x ? 1 : x;
    }
    if (!x || typeof x !== 'object') return {}; if (!seul) return tailler(x, false);
    o[seul] = tailler(x[seul], true); if (cle === 'labo-couleurs') o.trois = trois(x); return o;
  }
  function mot40(v) { return '~' + String(v).slice(0, 40); }
  function liste(x) { return x.every(function (y, i) { return (typeof y === 'string' || typeof y === 'number') && x.indexOf(y) === i; }); }
  function sommets(x, c, l) {
    if (typeof x === 'number') { if (x > 0) l[c] = x; } else if (x && typeof x === 'object') { if (Array.isArray(x) && liste(x)) x.forEach(function (y) { l[c + mot40(y)] = 1; }); Object.keys(x).forEach(function (k) { sommets(x[k], c + '.' + k, l); }); }
    return l;
  }
  var lot = '', etoiles = 0;                                                    // de la dernière réussite : la série où elle était, ses étoiles
  function reperer(c, y) { var m = /(?:^|[.~])([47])(?=[.~-]|$)/.exec(c); lot = m ? m[1] : ''; etoiles = y >= 1 && y <= 3 && /etoile|star/i.test(c) || y > 1 && y <= 3 ? y : 0; }
  function acquis(j, cle, avant, apres) {      // ce que « apres » apporte à ce joueur : 2 du jamais fait, 1 du mieux fait, 0 rien ; et on le retient
    var tous = lire(ACQUIS + j.id, {}), a = null, b = utile(cle, JSON.parse(apres)), k = tous[cle], l, neuve = 0; if (Array.isArray(tous)) tous = {}; try { a = utile(cle, JSON.parse(avant)); } catch (e) { /* rien avant */ }
    if (!k || typeof k !== 'object') k = sommets(a, '', {});                   // les parties d'avant ce registre comptent comme déjà payées
    (function comparer(x, y, c) {
      if (Array.isArray(y) && y.length > (Array.isArray(x) ? x.length : 0) && liste(y)) { if (y.some(function (v) { return !k[c + mot40(v)]; })) { neuve = 2; reperer(c, 0); } }
      else if (y && typeof y === 'object') Object.keys(y).forEach(function (i) { comparer(x && x[i], y[i], c + '.' + i); });
      else if (typeof y === 'number' && y > (k[c] || 0)) { neuve = k[c] && !ETAPES.test(cle) ? Math.max(neuve, 1) : 2; reperer(c, ETAPES.test(cle) ? 0 : y); }
    })(a, b, '');
    l = sommets(b, '', {}); Object.keys(l).forEach(function (c) { if (!(k[c] >= l[c])) k[c] = l[c]; });
    tous[cle] = k; ecrire(ACQUIS + j.id, tous); return neuve;
  }
  function pages(a, b, k) { return [4, 7, 9].some(function (g) { var x = a && a[k] && a[k][g], y = b[k] && b[k][g]; return typeof y === 'number' ? y > (x || 0) : !!y && Object.keys(y).some(function (i) { return !(x && x[i]); }); }); }
  function suivie(cle) { return partie(cle) && !/^(cartes-|jeux-|calendrier)|-(son|muet|dessins?|feuille|journal|qualite)\b/.test(cle); }
  function progres(cle, avant, apres) {
    if (!suivie(cle)) return false;
    try { var b = JSON.parse(apres), a = null; if (!b || typeof b !== 'object') return false; try { a = JSON.parse(avant); } catch (e) { return false; } if (SEUL[cle]) return pages(a, b, SEUL[cle]) || cle === 'labo-couleurs' && neuf(trois(a), trois(b)); return neuf(a, b); } catch (e) { return false; }
  }
  /* ---------- reprendre les personnages des cartes ----------
   * Jusqu'au 24/12/2026, cartes/paquet.js gardait ses propres personnages dans joueurs-v1 ({ courant, liste: [{ id, nom, age, tete, cree }] }) et leurs points dans
   * leur album ({ points, jeux: { dossier: { points, paquets, nom } } }). Ils deviennent des joueurs : même nom, même âge, même album, tous leurs points.
   * Cela se refait sans rien compter deux fois (album.verse dit ce qui est déjà au livre) : une page de cartes restée dans l'ancien état ne perd donc rien non plus. */
  var PROPRES = ['cartes-album-', 'savoir-', 'partitions-points-'], TETES = { heros_garcon: 0, heros_fille: 1, heros_3: 2, heros_4: 3, heros_5: 4, heros_6: 5, heros_7: 6 };
  function album(j) { return 'cartes-album-' + j.id; }
  function gardee(k) { return /^joueurs-/.test(k) && k !== TRANSIT || /^cartes-album-/.test(k) || partie(k) || PROPRES.some(function (p) { return k.indexOf(p) === 0; }); }      // ce que la sauvegarde des parents emporte
  function reprendre() {
    var b = lire(CLE, null); if (!b || !Array.isArray(b.liste) || !b.liste.length) return;
    var anciens = b.liste.filter(function (j) { return j && !ANIMAUX[j.perso]; }), tous = anciens.length === b.liste.length, autre = b.courant && b.courant !== b.actif ? b.courant : '';
    if (anciens.length) {
      var pris = b.liste.map(function (j) { return j && j.perso; });
      anciens.forEach(function (j) {      // chacun un animal différent, tant qu'il en reste : on en change quand on veut
        var i = TETES[j.tete] || 0, k = 0; while (k < 8 && pris.indexOf(PERSOS[(i + k) % 8][0]) >= 0) k++;
        j.perso = PERSOS[(i + k) % 8][0]; j.couleur = COULEURS[(i + k) % 6]; pris.push(j.perso);
      });
      if (tous) { b.actif = b.liste.some(function (j) { return j && j.id === b.courant; }) ? b.courant : (b.liste[0] || {}).id; autre = ''; }
      if (!ecrire(CLE, b)) return; garder(tout());
      if (tous) partager(tout());
    }
    tout().liste.forEach(function (j) {
      var a = lire(album(j), null), du = a ? entier(a.points) - entier(a.verse) : 0, reste = du, x; if (du <= 0) return;
      if (!a.verse) Object.keys(a.jeux || {}).forEach(function (d) { var g = a.jeux[d] || {}, n = Math.min(reste, entier(g.points)); if (n > 0) { x = mouvement(j.id, n, 'jeu', String(g.nom || d).split(/ [—–|:·-] /)[0].slice(0, 60), { j: d }); if (x) reste -= n; } });
      if (reste > 0 && mouvement(j.id, reste, 'jeu', 'Points des cartes', { j: 'cartes' })) reste = 0;
      a.verse = entier(a.points) - reste; ecrire(album(j), a);
    });
    if (autre && un(autre)) choisir(autre); else accorder();
  }
  // les parties des jeux étaient communes à tous les personnages : chacun en garde une copie, ses progrès ne disparaissent pas
  function partager(d) {
    var l = cles().filter(function (k) { return partie(k) && !/-(dessins|feuille)$/.test(k) && !/^(cartes|jeux|partitions)-/.test(k); }), place = cles().reduce(function (n, k) { return n + k.length + (S.getItem(k) || '').length; }, 0);
    d.liste.forEach(function (j) { if (j.id !== d.actif) l.forEach(function (k) { var v = S.getItem(k), c = SAC + j.id + ':' + k; if (v.length > 1e5 || place + v.length > 3e6 || S.getItem(c) !== null) return; if (ecrire(c, v)) place += c.length + v.length; }); });
  }
  if (S) { try { reprendre(); } catch (e) { /* une reprise ratée ne doit jamais empêcher de jouer ; elle recommencera à la page suivante */ } }

  /* ---------- ce qu'attendent les cartes et le piano ----------
   * Joueurs.courant() le joueur, avec son âge en nombre ; Joueurs.points(n, motif) lui donne des points et rend son total, points() le lit.
   * n est à l'échelle des cartes, où une bonne réponse vaut 5 et une réussite 20 : au livre, on compte cinq fois moins, comme les autres jeux. */
  function dossier() { return location.pathname.split('/').slice(0, -1).filter(Boolean).pop() || ''; }
  function courant() { var j = actif(); if (j) j.age = +j.age; return j; }
  function points(n, motif) {
    var j = actif(), x; if (!j) return 0;
    var petit = { cartes: 10, partitions: 3 }[dossier()], jour = new Date().toDateString();      // une bonne réponse, une chanson rejouée : un point ou deux, dix fois (trois au piano) par jour
    if (n && n <= 10 && petit && compte(j.id).lignes.filter(function (l) { return l.q === 'jeu' && l.j === dossier() && l.p <= 2 && new Date(l.t).toDateString() === jour; }).length >= petit) n = 0;
    if (n && Math.round(n / 5) && (x = mouvement(j.id, Math.round(n / 5), 'jeu', motif || titre(), { j: dossier() }))) { if (x.habit) annoncer(j, x.p, x.habit); if (document.dispatchEvent && window.Event) document.dispatchEvent(new Event('points')); }
    return compte(j.id).solde;
  }
  /* une réussite dans un jeu qui a ses propres enfants (ailleurs.js). quoi : son nom, payé une seule fois (n points, ou 5, 3 dès 9 ans) ; déjà payé, ou sans nom,
   * c'est une réussite refaite : 1 point, deux fois par jour et par jeu au plus. Avec n, déjà payé ne rapporte plus rien. */
  function recompenser(id, jeu, quoi, motif, n) {
    var j = un(id), tous, k, x, neuve = false; if (!j) return null;
    if (quoi) { tous = lire(ACQUIS + id, {}); if (Array.isArray(tous)) tous = {}; k = tous[jeu] = tous[jeu] && typeof tous[jeu] === 'object' ? tous[jeu] : {}; if (!k[quoi]) { neuve = true; k[quoi] = 1; ecrire(ACQUIS + id, tous); } }
    if (!neuve) {
      if (n || refaits(id, jeu, 0.7) >= 2) return null;
    }
    x = mouvement(id, neuve ? n || valeur(j, jeu) : REFAIT, 'jeu', motif, neuve ? { j: jeu } : { j: jeu, r: 1 }); if (x) annoncer(j, x.p, x.habit || 0); return x;
  }
  // une erreur sur quelque chose de déjà acquis : un point de moins, cinq par jour et par jeu au plus. On ne perd jamais rien en apprenant.
  function faute(id, jeu, motif) {
    var j = un(id), jour = new Date().toDateString(), x; if (!j || compte(id).lignes.filter(function (l) { return l.q === 'faute' && l.j === jeu && new Date(l.t).toDateString() === jour; }).length >= 5) return null;
    x = mouvement(id, -1, 'faute', motif, { j: jeu }); if (x) annoncer(j, x.p, 0); return x;
  }
  function parJeu(id) {      // { dossier: { points, nom } } : ce que chaque jeu a rapporté
    var r = {}; compte(id).lignes.forEach(function (x) { if (x.q !== 'jeu' || !x.j) return; var g = r[x.j] = r[x.j] || { points: 0, nom: '' }; g.points += x.p; if (!g.nom) g.nom = x.m.replace(/ \((refait|mieux réussi|à mi-chemin)\)$/, ''); }); return r;
  }

  var vues = {}, actifIci = tout().actif, dernier = -1e9, attente = 0;
  function titre() { return (document.title || JEU).split(/ [—–|:-] /)[0].slice(0, 60); }
  function gagner(points, motif) {
    var j = actif(); if (!j || j.id !== actifIci) return;
    var x = mouvement(j.id, points, 'jeu', motif, { j: JEU }); if (x) { annoncer(j, points, x.habit || 0); parler(j, points); compterPensee(j); }
  }
  /* Les classes de points, écrites ici et nulle part ailleurs. Pour chaque niveau (4 : la série facile, 7 : les autres), les points d'une réussite nouvelle suivent la longueur d'une mission :
   * 2 points jusqu'à 4 touchers, 3 points de 5 à 9, 5 points dès 10. Mesurer : node outils-jeux/effort.js jeu-…, qui remplit outils-jeux/effort.json.
   * verifier.js refuse un jeu oublié, rangé deux fois, ou dans une autre classe que sa mesure.
   * Rangés sans mesure par niveau : briques (un modèle : 7 à 25 touchers, une quinzaine pour celui du milieu ; une question : 5 à 20 ; tout est ouvert), plante (un malade : 3 touchers ; une visite : 6 à 20 ; tout est ouvert), 3d-luxembourg, 3d-notredame, 3d-parthenon et 3d-tour (neuf étapes, toutes ouvertes : une à cinq minutes, promenade comprise), coulisses (une porte : 5 à 14 gestes, puis 2 à 4 questions), habiter (seize situations, toutes ouvertes : de 4 à 15 gestes, 7 pour celle du milieu), baignade (quinze situations, toutes ouvertes : de 4 à 11 gestes, 7 pour celle du milieu), pays (six voyages de six pas, tous ouverts : de 1 à 19 gestes par pas, une demi-douzaine pour celui du milieu), sorties (une question : 2 ou 3 touchers ; un mur : 15 à 22 gestes ; un carrefour : une dizaine ; tout est ouvert), village (quinze situations, toutes ouvertes : de 6 à 21 gestes, 8 pour celle du milieu), films (sept films, tous ouverts, de deux à trois minutes : 7 ou 8 gestes chacun, dont quatre au moins à réussir soi-même), notes (les cinq expériences de la maison, la règle d’abord : 5 à 11 étapes et de vraies choses à préparer, de 5 à 20 minutes ; la grande échelle, les sons cachés, l’oreille et les histoires : 8 à 16 touchers chez le robot), origines (vingt-six histoires, toutes ouvertes : deviner, puis 1 à 8 touchers, 5 en tout pour celle du milieu), recits (huit récits, tous ouverts : 9 à 21 gestes chacun, trois à six passages d’un moment au suivant, puis la scène à dire, une dizaine de touchers), grandes-oeuvres (onze œuvres, toutes ouvertes : quatre détails à trouver à la loupe et un ressenti, puis deux autres façons d’entrer menées au bout, de 6 à 25 gestes chacune ; et sa propre version, dessinée jusqu’au bout), ensemble (douze morceaux, le chef, un vrai instrument et sept essais, tous ouverts : tenir sa partie du début à la fin, une demi-minute à une minute et vingt touchers ou plus ; un essai demande de 4 à 15 gestes ; classé au milieu exprès, car on peut n’y faire que battre un temps), scene (dix-neuf activités, toutes ouvertes : une danse se fait en trois actes, écouter et répondre, frapper trois tours justes, apprendre quatre pas, une minute et demie à trois minutes ; les autres demandent de 7 à 30 gestes, dont trois ou quatre réussites), decouvertes (onze activités, toutes ouvertes : pour une découverte, un pari, trois à sept mesures bien choisies, un geste à réussir pour six d’entre elles, puis comparer et lire l’histoire, de 20 à 40 touchers ; la bonne expérience : quatre questions), grandes-musiques (dix musiques, toutes ouvertes : une écoute entière d’une demi-minute à une minute, puis trois autres façons d’entrer menées au bout, de 5 à 25 touchers chacune ; et l’air rejoué de mémoire, 7 à 17 notes deux fois), frise (dix-huit étapes, toutes ouvertes : 5 à 8 pas, dont un à trois gestes et une à trois questions, une dizaine de touchers), gazette (douze articles, tous ouverts : 5 à 7 étapes, dont deux ou trois questions, de 7 à 30 touchers comptés chez le robot, 12 ou 13 au milieu), terre (dix-sept expériences, toutes ouvertes : 4 à 7 étapes, dont deux ou trois questions, une dizaine de touchers), pomme (dix-sept expériences, toutes ouvertes : 4 à 7 étapes, dont une à trois questions, de 7 à 12 touchers, 9 pour celle du milieu), danse et karate (6 touchers), spectacle (24), carnet-musique (une séance de cinq minutes, plus de 15), instruments (une phrase de chanson, 6 à 17 notes, puis des chansons entières), cristaux (treize missions, toutes ouvertes : 2 à 16 touchers, 6 en moyenne), sports (vingt-quatre missions, toutes ouvertes : 2 à 15 touchers selon le compte des boutons, environ 7 en moyenne), son (seize expériences, toutes ouvertes : 2 à 6 étapes, une dizaine de touchers), vivant (quinze expériences, toutes ouvertes : 3 à 7 étapes, de 3 à 40 touchers, 8 pour celle du milieu), chimie (seize expériences, toutes ouvertes : 3 à 6 étapes, une dizaine de touchers), foire (dix-sept stands, tous ouverts : 4 à 8 étapes, dont une ou deux questions, une dizaine de touchers), riviere (quatorze escales, toutes ouvertes : 3 à 6 touchers, 4 pour celle du milieu, puis la fiche et la suivante), defi (un défi par jour, tous ouverts : 9 à 11 pas, dont une chose que la page vérifie, une douzaine de touchers et de vrais gestes), philo (dix-sept questions, toutes ouvertes : 7 à 10 étapes, dont deux ou trois qui se vérifient, de 12 à 20 touchers ; les avis ne donnent rien), regards (douze façons de voir et six airs, tous ouverts : 1 à 14 gestes, 4 pour celui du milieu, puis la fiche et le suivant), musee (soixante œuvres, toutes ouvertes : 1 à 17 gestes, 4 pour celle du milieu, puis la fiche et la suivante), enquetes (seize affaires, toutes ouvertes : 4 à 7 étapes, une dizaine de touchers), notions (une question par case), programme (cinq questions par ligne). */
  var EFFORT = {
    4: { 2: '3d-globe codes engrenages flocons foret notions ponts tour-du-monde train ville zoom quantique argent persuasion saveurs chances sommeil',
      3: 'pays frigo baignade habiter village frise pomme terre 3d-abeilles 3d-chateau 3d-corps 3d-cubes 3d-fusee algebre artistes calendrier chimie couleurs coulisses cristaux danse echecs ecriture ensemble films formes france histoire karate musee origines planetes programme regards riviere robot route rythmes son sorties sports vivant',
      5: '3d-chantier 3d-dinos 3d-egypte 3d-notredame 3d-ocean 3d-parthenon 3d-safari 3d-luxembourg 3d-sentier 3d-tour 3d-volcan aeroport allemand anglais atelier-robot braille briques calcul carnet-musique chinois circuits corps cuisine decouvertes defi dessin emotions enquetes espagnol experiences ferme foire fractions gardiens gazette grammaire grandes-musiques grandes-oeuvres hasard histoires horloge instruments internet langues lecture lire-chinois lettres logique ludotheque lumiere maison marche-noel matiere melodies mesures meteo metiers metro microscope monnaie moulin mythes notes olympiades orchestre orthographe patisserie philo pixel plante pompiers poste potager raconter recits sante scene solfege spectacle studio tables tournee-traineau tresor' },
    7: { 2: 'engrenages notions ponts ville zoom quantique argent persuasion saveurs chances sommeil',
      3: 'pays frigo baignade habiter village chimie frise pomme terre coulisses cristaux danse echecs ensemble films flocons foret karate musee origines programme regards riviere robot son sorties sports tour-du-monde vivant',
      5: '3d-abeilles 3d-chantier 3d-chateau 3d-corps 3d-cubes 3d-dinos 3d-egypte 3d-fusee 3d-globe 3d-notredame 3d-ocean 3d-parthenon 3d-safari 3d-luxembourg 3d-sentier 3d-tour 3d-volcan aeroport algebre allemand anglais artistes atelier-robot braille briques calcul calendrier carnet-musique chinois circuits codes corps couleurs cuisine decouvertes defi dessin ecriture emotions enquetes espagnol experiences ferme foire formes fractions france gardiens gazette grammaire grandes-musiques grandes-oeuvres hasard histoire histoires horloge instruments internet langues lecture lire-chinois lettres logique ludotheque lumiere maison marche-noel matiere melodies mesures meteo metiers metro microscope monnaie moulin mythes notes olympiades orchestre orthographe patisserie philo pixel plante planetes pompiers poste potager raconter recits route rythmes sante scene solfege spectacle studio tables tournee-traineau train tresor' }
  };
  function classe(jeu, niveau) { var n = EFFORT[niveau], c = [2, 3, 5].filter(function (p) { return (' ' + n[p] + ' ').indexOf(' ' + String(jeu).replace(/^jeu-/, '') + ' ') >= 0; }); return c[0] || 3; }
  /* Les points valent quelque chose dans la vraie vie : ils récompensent un progrès. Une mission de la série facile rapporte de moins en moins quand l'enfant a dépassé ce niveau,
   * une mission déjà réussie ne paie que trois fois par mois et par jeu, puis plus rien. */
  function valeur(j, jeu, serie) { var f = force(j, jeu), petit = serie === '4'; return Math.min(classe(jeu, petit ? 4 : 7), petit ? f >= 9 ? 1 : f >= 8 ? 2 : f >= 7 ? 3 : 5 : f >= 9 ? 3 : 5); }
  function refaits(id, jeu, jours) { var t = Date.now() - jours * 864e5; return compte(id).lignes.filter(function (l) { return l.q === 'jeu' && l.j === jeu && l.r && l.t > t; }).length; }
  /* Une longue partie qui ne s'enregistre qu'à la fin (soixante touchers) : Joueurs.miChemin('4') en donne une part au milieu, une seule fois par série.
   * La fin paie le reste : le total ne change pas, et un enfant qui s'arrête avant n'est pas venu pour rien. Gardé dans joueurs-acquis-ID : jeu : { "mi~4": déjà donné, 0 une fois déduit }. */
  function miChemin(serie) {
    var j = S && JEU && actif(), n, tous, k, c = 'mi~' + serie, x; if (!j || j.id !== actifIci) return 0;
    tous = lire(ACQUIS + j.id, {}); if (Array.isArray(tous)) tous = {}; k = tous[JEU] = tous[JEU] && typeof tous[JEU] === 'object' ? tous[JEU] : {}; n = Math.floor(valeur(j, JEU, String(serie)) / 2); if (c in k || !n) return 0;
    k[c] = n; if (!ecrire(ACQUIS + j.id, tous)) return 0; x = mouvement(j.id, n, 'jeu', titre() + ' (à mi-chemin)', { j: JEU }); if (x) annoncer(j, x.p, x.habit || 0); return n;
  }
  function dejaDonne(j, serie) { var tous = lire(ACQUIS + j.id, {}), k = tous && tous[JEU], c = 'mi~' + serie, n = k && entier(k[c]) || 0; if (n) { k[c] = 0; ecrire(ACQUIS + j.id, tous); } return n; }
  function serieFinie(j) { var s = lot || serieJouee(j); lot = ''; return s; }
  function reussite(mieux) { var t = Date.now(); clearTimeout(attente); if (t - dernier < 6000) return; dernier = t; var j = actif(), s, e = etoiles; etoiles = 0; if (!j) return; s = serieFinie(j); gagner(mieux ? REFAIT : Math.max(1, valeur(j, JEU, s) - dejaDonne(j, s)), titre() + (mieux ? ' (mieux réussi)' : '')); if (!compteFin && j.id === actifIci) reussir(j, JEU, s, e, mieux); }   // une même réussite s'écrit souvent en deux ou trois fois
  // appelé par cartes/paquet.js à la fin d'une mission : si rien de nouveau ne s'écrit, c'est une mission refaite
  // neuve : la première fois que cette mission donne son paquet ; c'est une réussite entière, même si la partie enregistrée ne le montre pas
  function mission(neuve, serie) {
    if (!JEU || !S) return; clearTimeout(attente);
    attente = setTimeout(function () {
      if (Date.now() - dernier < 6000) return; if (serie) lot = serie; if (neuve) { reussite(); return; } var j = actif(); if (!j) return; if (!compteFin) reussir(j, JEU, serieFinie(j), 0, true);
      var jour = new Date().toDateString(), n = compte(j.id).lignes.filter(function (l) { return l.q === 'jeu' && l.j === JEU && l.r && new Date(l.t).toDateString() === jour; }).length;
      if (n >= REFAIT_MAX || refaits(j.id, JEU, 30) >= REFAIT_MOIS) return; dernier = Date.now();
      var x = mouvement(j.id, REFAIT, 'jeu', titre() + ' (refait)', { j: JEU, r: 1 }); if (x) { annoncer(j, REFAIT, x.habit || 0); parler(j, REFAIT); }
    }, 1500);
  }
  if (S && JEU) {
    Storage.prototype.setItem = function (cle, v) {
      if (this !== S) return ecrireBrut.apply(this, arguments);
      if (actifIci !== tout().actif) return;                                    // on a changé de joueur dans un autre onglet : cette page ne doit plus écrire dans ses parties
      var avant = null; try { avant = S.getItem(cle); } catch (e) { /* illisible */ }
      ecrireBrut.call(S, cle, v);
      try {
        cle = String(cle); if (!actifIci || !suivie(cle)) return; var neuf = progres(cle, avant, String(v)), j = (neuf || !vues[cle]) && actif(); if (!j) return;
        vues[cle] = 1; var plus = /^[{[]/.test(v) ? acquis(j, cle, avant, String(v)) : 0; if (neuf && plus) reussite(plus === 1);      // la première écriture de la page est toujours lue : si elle remet tout à zéro, on aura retenu ce qui était fait
      } catch (e) { /* les points ne doivent jamais gêner un jeu */ }
    };
  }

  /* ---------- le niveau : il suit l'enfant, pas son âge ----------
   * Kezhan, 24/12/2026 : « suivre tout le temps la progression d'un enfant, quel que soit son âge ». L'âge donné à la création est le point de départ, rien de plus ; ensuite, seules
   * les réussites et les erreurs comptent, et un anniversaire ne change rien. Un niveau se lit comme un âge (7,4 = « comme à 7 ans et demi »), de 3 à 14, sans limite autour de l'âge réel.
   * Il y en a un par jeu ; un jeu jamais ouvert commence au niveau général, fait de tous les autres. Aucun jeu ne le montre à l'enfant ; l'espace des parents, oui.
   * Joueurs.force(joueur ou id, jeu) : ce niveau. Joueurs.difficulte() : celui du joueur actif dans ce jeu, ou null sans joueur (le jeu garde alors ses deux séries habituelles).
   * Joueurs.resultat(juste) après chaque exercice : juste du premier coup monte un peu, et de plus en plus vite quand les réussites s'enchaînent ; une erreur baisse trois fois plus qu'une
   *   réussite isolée. On se stabilise donc vers trois réussites sur quatre. Les dix premiers exercices comptent davantage : on cherche vite le bon niveau.
   * Un jeu qui n'appelle pas resultat() monte à chaque mission réussie (reussir) : cinq ou six missions bien réussies ouvrent la série difficile.
   * Joueurs.avance(ages, savoirs) : combien d'étapes du début de la carte sont ouvertes d'avance ; ages[i] est l'âge où l'étape i s'apprend d'habitude (un an de marge),
   *   savoirs[i] (facultatif) un savoir de calcul.js qui l'ouvre aussi dès qu'il est su. Une étape ouverte d'avance ne se referme pas, sauf si un parent baisse l'âge du joueur.
   * Gardé dans joueurs-crans-ID : { "~": départ, jeu: [niveau, exercices, réussites d'affilée, série], "jeu>7": [âge, étapes ouvertes] } ; avant le 24/12/2026, jeu: correction de l'âge. */
  function borne(x) { return Math.round(100 * Math.max(AGE_MIN, Math.min(NIVEAU_MAX, x))) / 100; }
  function depart(j) { return j.grand ? AGE_MAX + 1 : +j.age; }      // 13 : toutes les étapes des grands sont ouvertes ; la nuit (13,5) se gagne ou se choisit
  function crans(j) {      // { d: départ, g: { jeu: [niveau, n, serie, palier] }, o: ce qui est gardé }
    var o = lire(CRANS + j.id, {}), g = {}, d; if (!o || typeof o !== 'object' || Array.isArray(o)) o = {}; d = +o['~'] || depart(j);
    Object.keys(o).forEach(function (k) {
      var x = o[k]; if (k === '~' || k.indexOf('>') >= 0) return;
      if (typeof x === 'number' && isFinite(x)) g[k] = [borne(+j.age + x), 12, 0]; else if (Array.isArray(x) && isFinite(x[0]) && x[0]) g[k] = [borne(+x[0]), Math.max(0, entier(x[1])), Math.max(0, entier(x[2])), x[3]];
    });
    return { d: borne(d), g: g, o: o };
  }
  function garderCrans(j, c) { var o = { '~': c.d }; Object.keys(c.o).forEach(function (k) { if (k.indexOf('>') > 0) o[k] = c.o[k]; }); Object.keys(c.g).forEach(function (k) { o[k] = c.g[k]; }); return ecrire(CRANS + j.id, o); }
  // jeu : un nom de jeu, une liste de jeux du même domaine (le calcul, le français), ou rien pour le niveau général
  function force(j, jeu) {
    if (!j || !j.id) j = un(j); if (!j) return 7; var c = crans(j), n = 0, s = 0; if (typeof jeu === 'string' && c.g[jeu]) return c.g[jeu][0];
    Object.keys(c.g).forEach(function (k) { if (Array.isArray(jeu) && jeu.indexOf(k) < 0) return; var p = Math.min(20, c.g[k][1]); n += p; s += p * (c.g[k][0] - c.d); });
    return borne(c.d + s / (n + 8));
  }
  function ajuster(j, jeu, pas, n, serie, plancher) {      // écrit le nouveau niveau, et fête le passage à la série difficile
    var c = crans(j), avant = palier(j, jeu), x = c.g[jeu] || [force(j, jeu), 0, 0, avant]; x[0] = borne(Math.max(plancher || 0, x[0] + pas)); x[1] += n; x[2] = serie; x[3] = avant; c.g[jeu] = x; garderCrans(j, c);
    var apres = palier(j, jeu); if (apres !== x[3]) { x[3] = apres; garderCrans(j, c); }
    accorder(); if (jeu === JEU && apres !== avant) { if (montrerEntree) montrerEntree(); if (apres === '7' && deuxSeries) setTimeout(function () { annoncer(j, 0, 0, 'Niveau supérieur ! De nouvelles missions t’attendent.'); }, 3200); }
    return x[0];
  }
  function elan(serie) { return serie >= 8 ? 2 : serie >= 4 ? 1.5 : 1; }
  function difficulte(jeu) { var j = S && actif(); return j ? force(j, jeu || JEU) : null; }
  function resultat(juste, jeu, id) {
    var j = S && (id ? un(id) : actif()), x, serie, debut; jeu = jeu || JEU; if (!j || !jeu) return null; if (jeu === JEU) compteFin = true;
    x = crans(j).g[jeu] || [0, 0, 0]; serie = juste ? x[2] + 1 : 0; debut = x[1] < 10 ? 1.5 : 1;
    return ajuster(j, jeu, (juste ? 0.08 * elan(serie) : -0.24) * debut, 1, serie);
  }
  // une mission finie dans un jeu qui ne dit pas ses erreurs. lot : la série jouée ('4' ou '7') ; etoiles : 1 à 3 quand le jeu en donne ; refaite : elle avait déjà été réussie
  function reussir(j, jeu, lot, etoiles, refaite) {
    var x = crans(j).g[jeu] || [0, 0, 0], serie = etoiles === 1 ? 0 : x[2] + 1, pas = etoiles === 1 ? 0 : etoiles === 2 ? 0.15 : refaite ? 0.1 : 0.25;
    if (lot === '4' && force(j, jeu) >= 8) pas = 0;                              // une mission bien trop facile ne prouve plus rien
    return ajuster(j, jeu, pas * elan(serie) * (x[1] < 10 ? 1.4 : 1), 2, serie, lot === '7' && etoiles !== 1 ? SEUIL : 0);
  }
  function situer(id, jeu, niveau, n) { var j = un(id), f; if (!j || !(niveau > 0)) return; f = force(j, jeu); if (niveau > f || !crans(j).g[jeu]) ajuster(j, jeu, Math.max(0, niveau - f), n || 1, 0); }      // un jeu qui a son propre moteur dit où en est l'enfant ; cela ne fait que monter
  function deplacerNiveau(id, age) {      // un parent corrige l'âge : le point de départ change, et tout le reste avec lui
    var j = un(id), c, d; if (!j || age === depart(j)) return; c = crans(j); d = age - depart(j); c.d = borne(c.d + d); Object.keys(c.g).forEach(function (k) { c.g[k][0] = borne(c.g[k][0] + d); });
    if (d < 0) Object.keys(c.o).forEach(function (k) { if (k.indexOf('>') > 0) delete c.o[k]; }); garderCrans(j, c);
  }
  // à la création, le niveau de début part de l'âge, un peu plus bas ou un peu plus haut (de -2 à 2 ans) ; seulement tant que rien n'a été joué
  function debuter(id, ecart) { var j = un(id), c; if (!j || !isFinite(ecart)) return; c = crans(j); if (Object.keys(c.g).length) return; c.d = borne(depart(j) + Math.max(-2, Math.min(2, +ecart))); garderCrans(j, c); accorder(); }
  function avance(ages, savoirs) {      // une série pour les grands (sa première étape s'apprend à 8 ans ou plus) a son propre compte
    var j = S && actif(), n = 0, d, c, k; if (!j) return 0; d = difficulte(); c = crans(j);
    while (n < ages.length - 1 && (ages[n] <= d - 1 || savoirs && savoirs[n] && window.Calcul && Calcul.sait(savoirs[n]) >= 0.8)) n++;
    k = JEU + '>' + serieJouee(j) + (ages[0] >= 8 ? '+' : ''); if (Array.isArray(c.o[k]) && c.o[k][1] > n) return Math.min(ages.length - 1, entier(c.o[k][1]));
    if (n) { c.o[k] = [+j.age, n]; garderCrans(j, c); } return n;
  }
  // l'enfant peut demander plus facile ou plus difficile à l'accueil du jeu : cela vaut jusqu'à la fermeture de l'onglet, et ne change pas son niveau
  function voulu() { try { return sessionStorage.getItem('joueurs-serie:' + JEU + ':' + actifIci); } catch (e) { return null; } }
  function serieJouee(j) { return voulu() || palier(j, JEU); }

  /* ---------- une vidéo de temps en temps (videos/lecteur.js) ----------
   * Une réussite la prépare, sans rien montrer : le jeu n'est jamais couvert. Elle est proposée quand l'enfant sort du jeu, au sommaire, sur l'île ou au village. */
  var CINEMA = 'joueurs-video-attente';
  function preparerVideo(j) { try { sessionStorage.setItem(CINEMA, JSON.stringify({ jeu: JEU, j: j.id, t: Date.now() })); } catch (e) { /* mémoire refusée */ } }
  function proposerVideo() {
    var a = null, j; try { a = JSON.parse(sessionStorage.getItem(CINEMA)); if (!a || S.getItem('joueurs-videos') === 'non') return; } catch (e) { return; }
    if (typeof ecranCourant === 'string' && ecranCourant !== 'monde') { setTimeout(proposerVideo, 3000); return; }      // Académia : seulement au village
    sessionStorage.removeItem(CINEMA); if (!traduit('videos')) return; j = actif(); if (!j || j.id !== a.j || Date.now() - a.t > 36e5) return;
    ['liste.js', 'lecteur.js'].forEach(function (n) { var s = document.createElement('script'); s.async = false; s.src = ICI + '../videos/' + n; if (n === 'lecteur.js') s.onload = function () { function suite() { if (window.Cinema && window.VIDEOS) Cinema.proposer(a.jeu, j, force(j, a.jeu)); } if (window.Langues) window.Langues.avec('videos', suite); else suite(); }; document.head.appendChild(s); });
  }
  if (S && /\/(jeux|ile-des-jeux|academia)\/[^\/]*$/.test(location.pathname)) setTimeout(proposerVideo, /academia/.test(location.pathname) ? 4000 : 1500);

  /* ---------- une phrase pour réfléchir (citations.js) : au retour au sommaire ou à l'île, après trois missions réussies, jamais pendant un jeu ni en même temps qu'une vidéo. À sa place, une fois sur deux au plus, la petite histoire du jeu que l'on quitte (d), ou une année à deviner : c'est citations.js qui choisit, et il n'y a jamais qu'une carte. Avant tout cela, une fois par jour au plus, « Et avec tes briques ? » (briques.js), si le jeu quitté parle de la même idée qu'un essai ---------- */
  var PENSEE = 'joueurs-pensee';
  function pensee() { try { var o = JSON.parse(sessionStorage.getItem(PENSEE)); return o && o.n > 0 ? o : null; } catch (e) { return null; } }
  function compterPensee(j) { var o = pensee(); try { sessionStorage.setItem(PENSEE, JSON.stringify({ j: j.id, n: (o && o.j === j.id ? o.n : 0) + 1, d: JEU })); } catch (e) { /* mémoire refusée */ } }
  function proposerPensee() {
    var o = pensee(), j = actif(), s, cit = traduit('citations'); if (!cit && !traduit('briques') || !o || o.n < 3 || !j || j.id !== o.j || !document.body || document.querySelector('#cinema,#cinema-carte,#joueurs-qui')) return;
    (cit ? ['../jeu-origines/histoires.js', '../jeu-origines/portes.js', '../jeu-frise/liste-annees.js', 'briques.js', 'phrases.js', 'citations.js'] : ['briques.js']).forEach(function (f, i, l) { s = document.createElement('script'); s.async = false; s.src = ICI + f; if (i === l.length - 1) s.onload = function () { function suite() { if (!document.querySelector('#cinema,#cinema-carte') && (window.EssaisBriques && EssaisBriques.proposer(j, o.d) || window.Citations && Citations.proposer(j, o.d))) sessionStorage.removeItem(PENSEE); } if (window.Langues && cit) window.Langues.avec(['citations', 'phrases-celebres'], suite); else suite(); }; document.head.appendChild(s); });
  }
  if (S && /\/(jeux|ile-des-jeux)\/[^\/]*$/.test(location.pathname)) setTimeout(proposerPensee, 3200);

  /* ---------- le petit mot « +10 » : il ne gêne ni les doigts ni la voix ---------- */
  // Une page peut lui garder une place : un élément [data-points] de 44 px de haut. Le mot s'y pose sans rien couvrir, et data-points vaut « oui » tant qu'il est là.
  // Sinon il cherche la sienne au moment de paraître : ni sur un texte à lire, ni sur une chose à toucher, le plus près possible de sa dernière place (la première fois, en haut au milieu).
  // Rien de libre : il se fait plus petit, puis prend la moindre gêne. Contrôle : outils-jeux/bulle.js.
  var mot = null, finMot = 0, suiviMot = 0, placeMot = null, avantMot = [], doigt = null, FORMES = ['', 'petit', 'petit plat'];
  if (S && document.addEventListener) document.addEventListener('pointerdown', function (e) { doigt = [e.clientX, e.clientY]; }, { capture: true, passive: true });
  function montrerMot(ms, sinon) {
    var place = document.querySelector('[data-points]'), p = (mot.shadowRoot || mot).querySelector('p'); clearTimeout(finMot); clearTimeout(suiviMot); mot.hidden = false; p.classList.remove('petit', 'plat');
    if (place) { place.setAttribute('data-points', 'oui'); loger(place, p); p.style.fontSize = ''; if (serre()) p.classList.add('petit'); if (serre()) p.classList.add('plat'); if (serre()) p.style.fontSize = '15px'; if (serre()) { p.style.fontSize = ''; place.setAttribute('data-points', ''); place = null; } }      // trop long pour la place gardée : il en cherche une autre
    if (!place) { loger(document.body, p); if (poser(p, false) > 9000 && sinon) { mot.hidden = true; sinon(); return; } suivre([400, 500, 900, 1500]); }
    finMot = setTimeout(function () { clearTimeout(suiviMot); mot.hidden = true; if (place) place.setAttribute('data-points', ''); }, ms);
    function serre() { return p.scrollHeight > p.clientHeight + 5 || p.scrollWidth > p.clientWidth + 2; }
    function suivre(l) { suiviMot = setTimeout(function () { poser(p, true); if (l.length > 1) suivre(l.slice(1)); }, l[0]); }      // l'écran a répondu entre-temps : le mot ne bouge que s'il gêne
  }
  function loger(ou, p) {
    var pose = ou !== document.body; p.classList.toggle('loge', pose); if (mot.parentNode === ou) return; if (pose) p.style.left = p.style.top = '';
    mot.style.cssText = pose ? 'display:block;height:100%;pointer-events:none' : 'position:fixed;left:0;right:0;top:0;height:0;z-index:2147483000;pointer-events:none;padding:env(safe-area-inset-top) env(safe-area-inset-right) env(safe-area-inset-bottom) env(safe-area-inset-left)'; ou.appendChild(mot);
  }
  // ce que l'écran montre : [gauche, haut, droite, bas, poids]. 400 : la maison, le retour, « Fermer » ; 20 : à lire ou à toucher ; 0.15 : une image, le fond d'un texte
  function genants() {
    var W = innerWidth, H = innerHeight, l = [], plage = document.createRange(), TOUCHE = 'button,a[href],input,select,textarea,summary,label,[role=button],[role=slider],[role=switch],[draggable=true]';
    function couvert(e, x, y) {      // rangé derrière un autre écran
      var c = document.elementFromPoint(x, y), h, s, m; if (!c || c.contains(e) || e.contains(c) || getComputedStyle(e).pointerEvents === 'none') return false; for (h = c; h && !h.contains(e);) h = h.parentElement;
      for (; c && c !== h; c = c.parentElement) { s = getComputedStyle(c); m = (/^rgba\(.*, ?([\d.]+)\)$/.exec(s.backgroundColor) || [0, 1])[1]; if (+m > 0.6 || s.backgroundImage !== 'none') return true; } return false;
    }
    function ajouter(e, r, k, poids) {
      var g = Math.max(r.left, k[0]), t = Math.max(r.top, k[1]), d = Math.min(r.right, k[2]), b = Math.min(r.bottom, k[3]); if (d - g < 3 || b - t < 3 || poids < 1 && (d - g) * (b - t) > W * H * 0.35) return;
      if (poids < 1 || !couvert(e, (g + d) / 2, (t + b) / 2)) l.push([g - 5, t - 5, d + 5, b + 5, poids]);
    }
    (function voir(e, k, main) {
      if (e === mot || /^(SCRIPT|STYLE|NOSCRIPT|TEMPLATE|OPTION)$/.test(e.tagName)) return; var s = getComputedStyle(e), r, vu, n, fond; if (s.display === 'none' || +s.opacity < 0.05) return;
      r = e.getBoundingClientRect(); vu = s.visibility === 'visible'; var doigts = /^(pointer|grab|move)$/.test(s.cursor);
      if (vu && e !== document.body && (e.id === 'joueurs-serie' || e.matches(TOUCHE) || doigts && !main)) { if (r.width * r.height < W * H * 0.08) { ajouter(e, r, k, /maison|retour|accueil|ferme|\bjeux\b/i.test([e.id, e.className, e.getAttribute('aria-label'), e.textContent].join(' ')) ? 400 : 20); return; } ajouter(e, r, k, 0.3); }      // une grande zone se touche à travers le mot : seul compte ce qu'elle montre
      if (e.tagName === 'svg') { if (vu) { ajouter(e, r, k, 0.15); [].forEach.call(e.querySelectorAll('text,a,[role=button]'), function (x) { if (x.checkVisibility && !x.checkVisibility({ opacityProperty: true, visibilityProperty: true })) return; var q = x.getBoundingClientRect(); ajouter(x, q, k, x.tagName !== 'text' && q.width * q.height > W * H * 0.08 ? 0.3 : 20); }); } return; }
      if (s.overflowX !== 'visible' && e !== document.body && e !== document.documentElement) k = [Math.max(k[0], r.left), Math.max(k[1], r.top), Math.min(k[2], r.right), Math.min(k[3], r.bottom)]; if (k[2] - k[0] < 3 || k[3] - k[1] < 3) return;
      fond = /^(IMG|CANVAS|VIDEO)$/.test(e.tagName) || !e.firstElementChild && (s.backgroundImage !== 'none' || !/, ?0\)$/.test(s.backgroundColor));
      for (n = e.firstChild; n; n = n.nextSibling) if (n.nodeType === 1) voir(n, k, doigts); else if (vu && n.nodeType === 3 && n.nodeValue.trim()) { fond = true; plage.selectNodeContents(n); [].forEach.call(plage.getClientRects(), function (q) { ajouter(e, q, k, 20); }); }
      if (vu && fond) ajouter(e, r, k, 0.15);
    })(document.body, [0, 0, W, H], false);
    return l;
  }
  function poser(p, encore) {
    var W = innerWidth, H = innerHeight, l, z = getComputedStyle(mot), g = Math.max(8, parseFloat(z.paddingLeft) || 0), d = W - Math.max(8, parseFloat(z.paddingRight) || 0), t = Math.max(8, parseFloat(z.paddingTop) || 0), b = H - Math.max(8, parseFloat(z.paddingBottom) || 0), mieux = null, r;
    function gene(x, y, w, h) { for (var i = 0, s = [0, 0]; i < l.length; i++) { var o = l[i], a = Math.min(x + w, o[2]) - Math.max(x, o[0]), c = Math.min(y + h, o[3]) - Math.max(y, o[1]); if (a > 0 && c > 0) s[o[4] < 1 ? 1 : 0] += a * c * o[4]; } return s; }
    l = genants(); r = l.filter(function (o) { return o[4] > 1; }).map(function (o) { return o.slice(0, 4).concat(0.3); }); l = avantMot.reduce(function (a, o) { return a.concat(o); }, l); avantMot = avantMot.concat([r]).slice(-4);      // là où il y avait à lire ou à toucher il y a un instant, cela peut revenir
    if (doigt) l.push([doigt[0] - 40, doigt[1] - 40, doigt[0] + 40, doigt[1] + 40, 0.9]);
    if (encore) { r = gene(p.offsetLeft, p.offsetTop, p.offsetWidth, p.offsetHeight)[0]; if (!r) return 0; }
    FORMES.forEach(function (f, rang) {
      if (encore && p.className.indexOf(f) < 0) return; if (!encore) { p.classList.remove('petit', 'plat'); f.split(' ').forEach(function (x) { if (x) p.classList.add(x); }); }
      var w = p.offsetWidth, h = p.offsetHeight, lx = Math.max(0, d - g - w), ly = Math.max(0, b - t - h), x0 = placeMot ? placeMot[0] * lx : lx / 2, y0 = placeMot ? placeMot[1] * ly : Math.min(ly, Math.max(0, 66 - t));
      function essayer(x, y) { var s = gene(g + x, t + y, w, h), n = s[0] + s[1] + rang * 900 + 0.6 * Math.sqrt((x - x0) * (x - x0) + (y - y0) * (y - y0)) + 0.3 * Math.min(y, ly - y) + (x === x0 && y === y0 ? 0 : 60); if (!mieux || n < mieux.n) mieux = { n: n, s: s[0], x: x, y: y, f: f, lx: lx, ly: ly }; }
      essayer(x0, y0); for (var i = 0; i <= 8; i++) for (var y = 0; y < ly + 8; y += 8) essayer(lx * i / 8, Math.min(y, ly));
    });
    if (encore && mieux.s > r / 2) return r;      // pas mieux ailleurs : il reste où il est
    if (!encore) { p.classList.remove('petit', 'plat'); mieux.f.split(' ').forEach(function (x) { if (x) p.classList.add(x); }); }
    p.style.left = Math.round(g + mieux.x) + 'px'; p.style.top = Math.round(t + mieux.y) + 'px'; placeMot = [mieux.lx ? mieux.x / mieux.lx : 0.5, mieux.ly ? mieux.y / mieux.ly : 0];
    if (encore) { p.style.animation = 'none'; void p.offsetWidth; p.style.animation = ''; } return mieux.s;
  }
  function annoncer(j, points, n, texte) {
    if (!document.body) return;
    if (points > 0 && JEU) preparerVideo(j);
    if (points > 0 && j.id) { carteApres(j, points); relierApres(j); }
    if (!mot) {
      mot = document.createElement('div'); mot.id = 'joueurs-mot'; mot.setAttribute('role', 'status');
      (mot.attachShadow ? mot.attachShadow({ mode: 'open' }) : mot).innerHTML = '<style>p{position:absolute;margin:0;display:flex;align-items:center;gap:8px;padding:5px 18px 5px 8px;border-radius:40px;background:#fff8ec;border:3px solid #1d2340;width:max-content;max-width:calc(100vw - 16px);box-sizing:border-box;'
        + 'color:#1d2340;font:800 22px/1.1 "Baloo 2",system-ui,sans-serif;white-space:nowrap;box-shadow:0 8px 22px rgba(29,35,64,.3);animation:v .35s ease-out}i{width:44px;height:48px;display:block;flex:none}svg{width:100%;height:100%}.gagne{white-space:normal;max-width:min(340px,calc(100vw - 24px));border-radius:28px;background:#ffe7ab}.gagne i{width:76px;height:104px}.court i{width:44px;height:48px}.carte{white-space:normal;max-width:min(360px,calc(100vw - 24px));border-radius:24px;padding:7px 18px 7px 8px;font-size:20px}.carte img{flex:none;width:62px;height:62px;object-fit:cover;border-radius:14px;border:3px solid #1d2340;box-sizing:border-box}.carte b{display:block;height:10px;margin-top:7px;border-radius:6px;background:#dcd3c2;overflow:hidden}.carte u{display:block;height:100%;background:#f2a52b}.carte.a-moi{background:#ffe7ab}.carte.a-moi img{width:92px;height:92px}.court span{display:none}small{font-size:18px;font-weight:700}em{font-style:normal}@keyframes v{from{opacity:0;transform:translateY(-8px)}}@media(prefers-reduced-motion:reduce){p{animation:none}}'
        + '.petit{gap:6px;padding:4px 14px 4px 6px;font-size:18px;line-height:1.05}.petit i,.gagne.petit i{width:32px;height:36px}.petit em{display:none}.carte.petit img{width:44px;height:44px;border-width:2px;border-radius:10px}.carte.petit b{height:6px;margin-top:3px}.gagne.petit:not(.loge),.carte.petit:not(.loge){max-width:min(300px,calc(100vw - 16px))}.plat{padding:3px 12px}.plat i,.carte.plat img,.carte.plat b{display:none}.gagne.plat:not(.loge),.carte.plat:not(.loge){max-width:min(620px,calc(100vw - 16px))}'
        + 'p.loge{position:static;animation:none;max-width:100%;margin:0 auto;height:100%;padding:0 12px 0 6px;border-radius:22px;border-width:2px;box-shadow:none;font-size:18px;line-height:1.05;gap:7px;overflow:hidden}.loge i,.gagne.loge i{width:32px;height:36px}.carte.loge img{width:36px;height:36px;border-width:2px;border-radius:9px}.loge.carte b{display:none}.loge.plat{padding:0 9px}.gagne.loge.plat>span,.gagne.loge.plat .niveau{display:none}</style><p></p>';
    }
    var h = HABITS.filter(function (x) { return x[0] === n; })[0], p = (mot.shadowRoot || mot).querySelector('p');
    p.className = h ? 'gagne' : ''; p.innerHTML = '<i>' + (h ? dessin(un(j.id) || j) : dessin(j, 'tete')) + '</i>' + '<span>' + (points < 0 ? '−' + -points : '+' + points) + '</span>' + (h ? '<small><span class="niveau">Niveau ' + n + ' ! </span>Tu gagnes ' + h[3] + '.</small>' : '<small>' + (Math.abs(points) > 1 ? 'points' : 'point') + (j.id ? '<em> · ' + compte(j.id).solde + ' en tout</em>' : '') + '</small>');
    if (!points) p.className = texte ? 'gagne court' : p.className, p.lastChild.textContent = texte || j.nom + ' : ' + compte(j.id).solde + (compte(j.id).solde > 1 ? ' points' : ' point'), p.children[1].textContent = '';
    if (h) parler(j, 0, h);
    montrerMot(h || texte ? 5000 : 2600);
  }

  /* ---------- la voix : ce qui vient d'être gagné, pour qui ne lit pas encore ----------
   * Les points jusqu'à 6 ans, un nouvel habit à tout âge. Le jeu passe toujours avant : on attend son silence sans jamais le couper, et s'il reprend la parole
   * pendant l'annonce, on la redit une fois après lui. Rien si le son du jeu est coupé (partout, le bouton s'appelle alors « Remettre le son »), sans bouton de son, ou onglet caché. */
  var aDire = null, veille = 0, parlee = null;
  function sonOuvert() { var ouvert = false, coupe = false; [].forEach.call(document.querySelectorAll('button[aria-label$=" le son"],button[data-fr$=" le son"]'), function (b) { if (/^Remettre/.test(b.getAttribute('aria-label'))) coupe = true; else ouvert = true; }); return ouvert && !coupe; }
  function parler(j, points, h) {
    if (!h && !(points > 0 && +j.age <= 6) || !window.speechSynthesis || !window.SpeechSynthesisUtterance) return;
    aDire = aDire || { points: 0, habit: null, silence: 0, essais: 0 }; aDire.points += +j.age <= 6 ? points : 0; aDire.habit = h || aDire.habit; aDire.fin = Date.now() + 20000;
    if (!veille) veille = setInterval(guetter, 300);
  }
  function guetter() {
    var s = window.speechSynthesis, d = aDire; if (!d || document.hidden || !sonOuvert() || Date.now() > d.fin) { aDire = null; clearInterval(veille); veille = 0; return; }
    d.silence = s.speaking || s.pending ? 0 : d.silence + 1; if (d.silence < 4) return;      // un peu plus d'une seconde de silence : la consigne a eu le temps de partir
    aDire = null; clearInterval(veille); veille = 0;
    try {
      var u = new SpeechSynthesisUtterance((d.points ? 'Tu gagnes ' + d.points + (d.points > 1 ? ' points' : ' point') + ' ! ' : '') + (d.habit ? 'Un nouvel habit pour ton personnage : ' + d.habit[3] + ' !' : '')), v = s.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
      u.lang = 'fr-FR'; u.rate = 0.95; if (v[0]) u.voice = v[0];
      u.onend = function () { if (parlee === u) parlee = null; }; u.onerror = function () { if (parlee !== u) return; parlee = null; if (d.essais++ || aDire) return; aDire = d; d.silence = 0; if (!veille) veille = setInterval(guetter, 300); };
      parlee = u; s.speak(u);
    } catch (e) { /* pas de voix */ }
  }
  if (S && JEU) { document.addEventListener('visibilitychange', function () { if (document.hidden) finir(); }); window.addEventListener('pagehide', finir); document.addEventListener('click', function () { setTimeout(function () { if (parlee && !sonOuvert()) finir(); }, 0); }); }
  function finir() { aDire = null; if (!parlee) return; parlee = null; try { window.speechSynthesis.cancel(); } catch (e) { /* rien */ } }

  /* ---------- où reprendre (sommaire et île) : les derniers jeux du joueur, puis des jeux de départ pas encore ouverts ----------
   * D : window.ILE_DES_JEUX ; ouvert(dossier) : ce jeu peut-il être proposé ici ? Rend { joues: […], conseils: […] }, ou null si aucun joueur n'est choisi. */
  function reprise(D, ouvert) {
    var j = S && actif(); if (!j) return null; var l = lire('jeux-derniers', []), joues = (Array.isArray(l) ? l : []).filter(function (d, i, t) { return ouvert(d) && t.indexOf(d) === i; }), c = D.depart[palier(j)].slice();
    c.splice(1, 0, 'jeu-3d-sentier'); c = c.concat(D.jeux.map(function (x) { return x.dossier; }));
    return { joues: joues, conseils: c.filter(function (d, i) { return ouvert(d) && joues.indexOf(d) < 0 && c.indexOf(d) === i; }) };
  }

  /* ---------- la carte qu'on approche ou qu'on gagne ----------
   * Même règle que l'album (cartes/dos.js) : 10 points dans un jeu donnent sa première carte, 30 la deuxième, 60 la troisième… La liste vient de cartes/cartes-des-jeux.js, chargée aux premiers points.
   * On ne le dit que trois fois : aux premiers points de la visite, quand la carte est toute proche, quand elle est gagnée. */
  var listeCartes = 0, dites = {}, finCarte = 0;
  function seuilCarte(n) { return 5 * n * (n + 1); }
  function carteDe(id, jeu, points) {      // { carte, nom, manque, part, gagne } ou null
    var L = window.CartesDesJeux, a = lire(album({ id: id }), {}), pts, n, l, k, dues = 0, avant = 0; if (!L || !L.jeux[jeu]) return null; if (!a || typeof a !== 'object' || Array.isArray(a)) a = {};
    pts = (parJeu(id)[jeu] || { points: 0 }).points; n = +(a.dons && a.dons[jeu]) || 0; l = L.jeux[jeu].filter(function (c) { return !(a.cartes && a.cartes[c]); });
    while (seuilCarte(n + dues + 1) <= pts) dues++; while (seuilCarte(n + avant + 1) <= pts - points) avant++;
    k = dues > avant && l[dues - 1] ? dues - 1 : dues; if (!l[k]) return null;
    return { carte: l[k], nom: L.noms[l[k]], gagne: k < dues, manque: seuilCarte(n + k + 1) - pts, part: Math.max(0.06, (pts - seuilCarte(n + k)) / (seuilCarte(n + k + 1) - seuilCarte(n + k))) };
  }
  function carteApres(j, points) {
    var jeu = JEU || dossier(); if (!jeu || jeu === 'cartes' || jeu === 'joueurs' || !document.head) return;
    if (!listeCartes) { listeCartes = 1; var s = document.createElement('script'); s.src = ICI + '../cartes/cartes-des-jeux.js'; s.onload = function () { if (window.Langues) window.Langues.avec('cartes', suite); else suite(); }; document.head.appendChild(s); } else suite();
    function suite() {
      var c = carteDe(j.id, jeu, points), cle; if (!c) return; cle = c.gagne ? 'g' + c.carte : c.manque <= 5 ? 'p' + c.carte : 'debut'; if (dites[cle]) return; dites[cle] = dites.debut = 1;
      var im = new Image(); im.alt = ''; im.onload = function () { clearTimeout(finCarte); finCarte = setTimeout(function montrer() { if (mot && !mot.hidden) { finCarte = setTimeout(montrer, 300); return; } montrerCarte(c, im); }, 2700); }; im.src = ICI + '../cartes/images/' + c.carte + '.webp';
    }
  }
  function montrerCarte(c, im) {
    if (!mot) return; var p = (mot.shadowRoot || mot).querySelector('p'), d = document.createElement('span'); p.className = 'carte' + (c.gagne ? ' a-moi' : ''); p.textContent = ''; p.appendChild(im);
    d.textContent = c.gagne ? 'Carte gagnée\u00a0: ' + c.nom + '\u00a0! Elle t’attend dans ton album.' : 'Encore ' + c.manque + '\u00a0point' + (c.manque > 1 ? 's' : '') + ' pour la carte ' + c.nom;
    if (!c.gagne) { var b = document.createElement('b'); b.innerHTML = '<u style="width:' + Math.round(c.part * 100) + '%"></u>'; d.appendChild(b); } p.appendChild(d);
    p.style.animation = 'none'; void p.offsetWidth; p.style.animation = ''; montrerMot(c.gagne ? 5000 : 3600, c.gagne ? null : function () { delete dites.debut; delete dites['p' + c.carte]; });      // pas de place pour dire « bientôt » : ce sera pour la prochaine fois
  }

  /* ---------- la grande question du jeu (fil.js) : un bouton à l'entrée, et une fois par visite, après la deuxième réussite, le jeu qui continue l'idée ---------- */
  var NOEUDS = '<svg viewBox="0 0 24 24" style="width:28px;height:28px;display:block;fill:none;stroke:#1d2340" fill="none" stroke="#1d2340" stroke-width="2.4" stroke-linecap="round"><path d="M6.500 16.500l3-7M12.500 8.500l3.500 5M8.500 18.500h6.500"/><circle cx="5.500" cy="18.500" r="2.900" fill="#f2a52b"/><circle cx="11" cy="6.500" r="2.900" fill="#5bb5ee"/><circle cx="18" cy="17" r="2.900" fill="#8fd17a"/></svg>', relies = 0, filAttend = null;
  function avecFil(f) {
    if (window.FilDesJeux) { f(window.FilDesJeux); return; } if (filAttend) { filAttend.push(f); return; } filAttend = [f]; if (window.Langues) window.Langues.avec(['jeux'], venir); else venir();
    function venir() { ['../ile-des-jeux/jeux.js', '../jeux/monde.js', 'briques.js', 'fil.js'].forEach(function (u, i) { var s = document.createElement('script'); s.async = false; s.src = ICI + u; if (i === 3) { s.onload = function () { var l = filAttend; filAttend = null; if (window.FilDesJeux) l.forEach(function (g) { g(window.FilDesJeux); }); }; s.onerror = function () { filAttend = null; }; } document.head.appendChild(s); }); }
  }
  function filDuJeu() { avecFil(function (F) { F.ouvrir(JEU, MOI, actif()); }); }
  function boutonFil() { var b = document.createElement('button'); b.type = 'button'; b.className = 'fil'; b.innerHTML = NOEUDS; b.setAttribute('aria-label', 'La grande question de ce jeu'); b.onclick = filDuJeu; return b; }
  function relierApres(j) {
    if (!JEU || !document.head || ++relies !== 2) return; avecFil(function (F) { var n = F.apres(JEU, MOI, j), im; if (!n) return; im = new Image(); im.alt = ''; im.onload = function () { (function montrer() { if (mot && !mot.hidden) { setTimeout(montrer, 400); return; } montrerSuite(n, im); })(); }; setTimeout(function () { im.src = ICI + '../jeux/apercus/' + n.d + '.jpg'; }, 6800); });
  }
  function montrerSuite(n, im) { if (!mot) return; var p = (mot.shadowRoot || mot).querySelector('p'), d = document.createElement('span'), t = document.createElement('small'); p.className = 'carte suite'; p.textContent = ''; p.appendChild(im); t.textContent = 'L’idée continue ailleurs\u00a0:'; t.style.display = 'block'; d.appendChild(t); d.appendChild(document.createTextNode(n.t)); p.appendChild(d); montrerMot(5000); }

  /* ---------- la pastille « qui joue » (sommaire, île) ---------- */
  function pastille(lieu) {
    if (!S || !lieu) return; var a = document.createElement('a'), j = actif();
    a.href = ICI; a.className = 'qui-joue'; a.style.cssText = 'display:inline-flex;align-items:center;gap:8px;min-height:50px;padding:0 16px 0 8px;border:3px solid #1d2340;border-radius:30px;background:#fff8ec;color:#1d2340;font:800 18px/1.1 "Baloo 2",system-ui,sans-serif;text-decoration:none;white-space:nowrap';
    if (j) { accorder(); var s = compte(j.id).solde; a.innerHTML = '<span style="width:38px;height:42px;display:block">' + dessin(j, 'tete') + '</span><span></span>'; a.lastChild.textContent = j.nom + ' · ' + s + (s > 1 ? ' points' : ' point'); a.setAttribute('aria-label', j.nom + ', ' + s + ' points. Changer de joueur'); }
    else { a.style.paddingLeft = '16px'; a.textContent = 'Qui joue ?'; }
    if (j) a.addEventListener('click', function (e) { e.preventDefault(); quiJoue(); });
    lieu.appendChild(a); return a;
  }
  // « Qui joue ? » : tous les visages, un seul geste pour changer, sans quitter la page. Chacun retrouve aussitôt ses parties et ses points.
  function quiJoue() {
    if (!S || !document.body || document.getElementById('joueurs-qui')) return; var v = document.createElement('div'), r, z, a = actif(), avant = document.activeElement; v.id = 'joueurs-qui'; v.style.cssText = 'position:fixed;inset:0;z-index:2147482500';
    function fermer() { document.removeEventListener('keydown', touche, true); v.remove(); if (avant && avant.focus) avant.focus(); } function touche(e) { if (e.key === 'Escape') { e.stopPropagation(); fermer(); } }
    r = v.attachShadow ? v.attachShadow({ mode: 'open' }) : v;
    r.innerHTML = '<style>.f{position:absolute;inset:0;display:flex;align-items:center;justify-content:center;padding:12px;background:rgba(20,24,50,.72);font:800 20px/1.15 "Baloo 2",Nunito,system-ui,sans-serif;color:#1d2340}.b{box-sizing:border-box;max-width:720px;max-height:100%;overflow:auto;padding:18px 20px 20px;border-radius:28px;background:#fff8ec;border:3px solid #1d2340;text-align:center}h2{margin:0 0 12px;font-size:27px}'
      + '.g{display:flex;flex-wrap:wrap;justify-content:center;gap:12px;margin-bottom:14px}button,a{font:inherit;color:inherit;cursor:pointer;min-height:48px;box-sizing:border-box;border:3px solid #1d2340;border-radius:20px;background:#fff;padding:8px 18px;text-decoration:none;display:inline-flex;align-items:center;justify-content:center}.g>*{width:136px;flex-direction:column;padding:10px 6px}.g i{display:block;width:84px;height:92px;font:800 60px/92px "Baloo 2",sans-serif}svg{width:100%;height:100%}small{font-size:16px}'
      + '.g [aria-pressed=true]{background:#ffe08a;box-shadow:0 0 0 4px #f2a52b}.p{display:flex;flex-wrap:wrap;gap:10px;justify-content:center}button:focus-visible,a:focus-visible{outline:4px solid #f2a52b;outline-offset:2px}@media(max-height:430px){.b{padding:10px 14px}h2{font-size:21px;margin-bottom:6px}.g{margin-bottom:8px}.g i{width:52px;height:56px;line-height:56px;font-size:40px}}@media(max-width:420px){.g>*{width:calc(50% - 6px)}}</style>'
      + '<div class="f"><div class="b" role="dialog" aria-modal="true" aria-labelledby="h"><h2 id="h">Qui joue ?</h2><div class="g"></div><div class="p"><a></a><button type="button" class="non">Fermer</button></div></div></div>';
    z = r.querySelector('.g'); tout().liste.forEach(function (j) {
      var b = document.createElement('button'), s = compte(j.id).solde; b.type = 'button'; b.setAttribute('aria-pressed', String(!!a && a.id === j.id)); b.innerHTML = '<i>' + dessin(j, 'tete') + '</i><span></span><small></small><small></small>'; b.children[1].textContent = j.nom; b.children[2].textContent = ditAge(j); b.children[3].textContent = s + (s > 1 ? ' points' : ' point');
      b.onclick = function () { if (a && a.id === j.id) { fermer(); return; } if (choisir(j.id)) location.reload(); }; z.appendChild(b);
    });
    if (tout().liste.length < 8) { var n = document.createElement('a'); n.href = ICI + '?nouveau=1' + (/^jeu-/.test(JEU || '') ? '&jeu=' + JEU : ''); n.innerHTML = '<i>+</i><span>Nouveau</span>'; z.appendChild(n); }
    var m = r.querySelector('.p a'); if (a) { var qu = document.createElement('a'); qu.href = ICI + 'questions.html' + (JEU ? '?jeu=' + JEU : ''); qu.textContent = 'J’ai une question\u00a0!'; qu.className = 'question'; m.parentNode.insertBefore(qu, m); if (/^jeu-/.test(JEU || '')) { var fi = document.createElement('button'); fi.type = 'button'; fi.className = 'fil'; fi.innerHTML = NOEUDS + '<span style="margin-left:8px">La grande question</span>'; fi.onclick = function () { fermer(); filDuJeu(); }; m.parentNode.insertBefore(fi, qu); } } m.parentNode.insertBefore(boutonLangue(), m); m.href = ICI; m.textContent = a ? 'Le personnage de ' + a.nom : 'Mon personnage'; if (a) { var ag = document.createElement('a'); ag.href = ICI + '?age=1'; ag.className = 'age'; ag.textContent = 'Changer l’âge'; m.parentNode.insertBefore(ag, m); } r.querySelector('.non').onclick = fermer; r.querySelector('.f').onclick = function (e) { if (e.target === this) fermer(); };
    document.addEventListener('keydown', touche, true); document.body.appendChild(v); (r.querySelector('[aria-pressed=true]') || r.querySelector('button')).focus();
  }

  /* ---------- l'âge : on entre dans son niveau sans le choisir ----------
   * Avec un joueur, le jeu ne montre que l'entrée qui convient à son âge, avec le mot « Jouer ». Sans joueur (mémoire refusée, lien direct),
   * les deux entrées restent et disent leur vraie étendue : « 3 à 5 ans » et « 6 ans et plus ». */
  var ENTREES = ':is(.ages,.portes,.choix,#ages,#portes)>', GRAND = ':is([data-age="7"],#age7)', PETIT = ':is([data-age="4"],#age4)',
    CENTRE = ':is(.ages,.portes,.choix,#ages,#portes):has(>:is([data-entree],[data-age="7"],#age7,[data-age="4"],#age4))>*{margin-inline:auto!important}';      // seulement les portes : beaucoup de jeux nomment aussi « choix » leurs listes de réponses
  // Sans joueur, on commence par lui : une seule porte, « Jouer », passe par « Qui joue ? » (personnage, âge, niveau de début), qui ramène au jeu. « Jouer sans joueur » garde les deux portes.
  // Les robots d'essai (navigator.webdriver) entrent par les deux portes, sauf avec ?accueil=1.
  function aInviter() { try { return !actif() && !sessionStorage.getItem('joueurs-sans') && (!navigator.webdriver || /[?&]accueil=1/.test(location.search)); } catch (e) { return false; } }
  function inviter() {
    var s = document.createElement('style'), vers = function (e) { var b = e.target.closest && e.target.closest(ENTREES + GRAND); if (!b) return; e.stopImmediatePropagation(); if (e.type === 'click') { e.preventDefault(); location.href = ICI + '?jeu=' + JEU; } };
    s.textContent = ENTREES + PETIT + '{display:none!important}' + CENTRE + ':is(.ages,.portes,.choix,#ages,#portes):has(>[data-entree]){display:flex!important;flex-direction:row!important;align-items:center!important;justify-content:center!important}' + ENTREES + '[data-entree]{flex:0 1 420px!important}'; (document.head || document.documentElement).appendChild(s);
    ['click', 'pointerdown', 'pointerup', 'touchstart', 'touchend', 'mousedown', 'mouseup'].forEach(function (n) { window.addEventListener(n, vers, true); });
  }
  function entrees() {
    var invite = aInviter(), j = actif(), p = j ? serieJouee(j) : '', lieux = [];
    function ecrit(b, a) {
      var large = b.offsetWidth, haut = b.offsetHeight, trop = b.scrollHeight - b.clientHeight, mot = j || invite ? 'Jouer' : a === '4' ? '3 à 5 ans' : '6 ans et plus', l = [], w = document.createTreeWalker(b, 4), n;
      while ((n = w.nextNode())) l.push(n);
      for (var i = 0; i < l.length; i++) {
        var t = l[i].nodeValue.trim(), s = l[i + 1] ? l[i + 1].nodeValue.trim() : '';
        if (t === a + ' ans' || t === a + '\u00a0ans') { l[i].nodeValue = mot; b.setAttribute('data-entree', '1'); tenir(b, l[i], large, haut, trop); return; }
        if (t === a && s === 'ans') { l[i].nodeValue = mot; l[i + 1].nodeValue = ''; b.setAttribute('data-entree', '2'); tenir(b, l[i], large, haut, trop); return; }
      }
    }
    function tenir(b, n, large, haut, trop) {      // le mot est plus long que « 4 » : on le rapetisse s'il dépasse de son bouton ou s'il le fait grandir
      if (!j && !invite && large) for (var k = 0, h = n.parentNode; k < 14 && (b.offsetWidth > large + 2 || b.offsetHeight > haut + 2 || b.scrollWidth > b.clientWidth + 2 || b.scrollHeight - b.clientHeight > Math.max(trop, 0) + 2); k++) h.style.fontSize = Math.max(16, Math.floor(parseFloat(getComputedStyle(h).fontSize) * 0.88)) + 'px';
      var r = document.createRange(), l = b.getBoundingClientRect(), t; r.selectNodeContents(n); t = r.getBoundingClientRect();
      if (n.parentNode === b || !t.width || !b.offsetWidth) return; var z = l.width / b.offsetWidth, place = (l.right - 14 * z - Math.max(t.left, l.left)) , f = (t.left + t.right) / 2 - (l.left + l.right) / 2;
      if (Math.abs(f) < 12) place = l.width - 28 * z; if (t.width > place && n.parentNode.style) n.parentNode.style.fontSize = Math.max(18, Math.floor(parseFloat(getComputedStyle(n.parentNode).fontSize) * place / t.width)) + 'px';
    }
    function faire() { ['4', '7'].forEach(function (a) { [].forEach.call(document.querySelectorAll(ENTREES + (a === '4' ? PETIT : GRAND)), function (b) {
      ecrit(b, a); if (a === '7') deuxSeries = true; var e = b.getAttribute('aria-label'); if (e && /\b[47] ans\b/.test(e)) b.setAttribute('aria-label', e.replace(/(à |niveau |pour (les )?)?[47] ans/, j || invite ? 'à ton niveau' : a === '4' ? 'de 3 à 5 ans' : 'à 6 ans et plus'));
      if (lieux.indexOf(b.parentNode) < 0) { lieux.push(b.parentNode); if (window.MutationObserver) new MutationObserver(faire).observe(b.parentNode, { childList: true, subtree: true }); }
    }); }); }
    if (invite) inviter();
    if (p) {
      var s = document.createElement('style'), change = document.createElement('button'); (document.head || document.documentElement).appendChild(s);
      montrerEntree = function () {
        p = serieJouee(j); document.documentElement.setAttribute('data-palier', p); change.textContent = p === '4' ? 'Plus difficile' : 'Plus facile';
        s.textContent = ENTREES + (p === '4' ? GRAND : PETIT) + '{display:none!important}' + CENTRE + ':is(.ages,.portes,.choix,#ages,#portes):has(>[data-entree]){display:flex!important;flex-direction:row!important;align-items:center!important;justify-content:center!important}' + ENTREES + '[data-entree]{flex:0 1 420px!important}';
      };
      montrerEntree(); changer(change, function () { try { sessionStorage.setItem('joueurs-serie:' + JEU + ':' + j.id, p === '4' ? '7' : '4'); } catch (e) { /* pas de session */ } montrerEntree(); faire(); });
    }
    if (!p) changer(document.createElement('button'), null);      // sans joueur : le drapeau seul
    if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', faire); else faire();
    window.addEventListener('load', function () { faire(); setTimeout(faire, 1500); });
    // l'âge vient du joueur : « Changer d'âge » ne ferait que ramener à l'accueil du jeu, alors il le dit
    if (j) window.addEventListener('DOMContentLoaded', function () { [].forEach.call(document.querySelectorAll('button'), function (b) { for (var w = document.createTreeWalker(b, 4), n; (n = w.nextNode());) n.nodeValue = n.nodeValue.replace(/Changer d[’']âge/, 'Accueil'); }); });
  }
  // le petit bouton « Plus facile / Plus difficile », dans le premier coin libre, tant que l'entrée du jeu est à l'écran
  function changer(b, agir) { window.addEventListener('load', function () {
    var racine = document.createElement('div');
    racine.style.cssText = 'position:fixed;z-index:2147480000;width:max-content;height:44px'; racine.hidden = true; racine.id = 'joueurs-serie'; b.type = 'button'; b.onclick = agir;
    var o = racine.attachShadow ? racine.attachShadow({ mode: 'open' }) : racine; o.innerHTML = '<style>:host{display:flex;gap:8px}i{display:block;width:32px;height:36px}svg{width:100%;height:100%}.moi{display:inline-flex;align-items:center;gap:6px;padding:0 14px 0 6px;max-width:170px}.moi span{overflow:hidden;text-overflow:ellipsis;white-space:nowrap}button{height:44px;padding:0 16px;border:3px solid #1d2340;border-radius:24px;background:#fff8ec;color:#1d2340;font:800 17px/1 "Baloo 2",system-ui,sans-serif;cursor:pointer}button:focus-visible{outline:4px solid #f2a52b}button[hidden]{display:none!important}:host([hidden]){display:none}</style>'; o.appendChild(b);
    var qui = document.createElement('button'), moi = actif(), ask = null, fil = null, lan = boutonLangue(); if (moi) { qui.type = 'button'; qui.className = 'moi'; qui.innerHTML = '<i>' + dessin(moi, 'tete') + '</i><span></span>'; qui.lastChild.textContent = moi.nom; qui.setAttribute('aria-label', moi.nom + '. Changer de joueur'); qui.onclick = quiJoue; o.insertBefore(qui, b); ask = document.createElement('button'); ask.type = 'button'; ask.className = 'ask'; ask.textContent = '?'; ask.style.cssText = 'width:44px;padding:0;font-size:26px;background:#ffe08a'; ask.setAttribute('aria-label', 'J’ai une question !'); ask.onclick = function () { location.href = ICI + 'questions.html?jeu=' + JEU; }; o.insertBefore(ask, b); fil = boutonFil(); fil.style.cssText = 'width:44px;padding:0;display:inline-flex;align-items:center;justify-content:center;background:#fff'; o.insertBefore(fil, b); } if (agir) o.insertBefore(lan, b); else { o.appendChild(lan); b.remove(); }
    function visible(e) { var r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, h = r.width && x > 0 && y > 0 && x < innerWidth && y < innerHeight && document.elementFromPoint(x, y); return !!h && (e.contains(h) || h.contains(e) && !/position:\s*fixed/.test(h.style.cssText)); }
    function libre(x, y, l) {      // rien à toucher ni à lire sous ce rectangle
      for (var i = 0; i <= 6; i++) for (var k = 0; k <= 2; k++) { var e = document.elementFromPoint(x + l * i / 6, y + 22 * k); if (e && e !== racine && (e.closest('button,a,input,select,label,[role=button],h1,h2,h3,p,li') || [].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.nodeValue.trim(); }))) return false; } return true;
    }
    var ou = null;
    function placer() {
      var e = [].filter.call(document.querySelectorAll(ENTREES + '[data-entree]'), visible)[0], q0 = e && e.getBoundingClientRect(), la = e ? [q0.left, q0.top, q0.width, q0.height, innerWidth, innerHeight, b.textContent].map(function (v) { return typeof v === 'number' ? Math.round(v / 4) : v; }).join() : '';
      if (e && la === ou) return; ou = la;      // rien n'a bougé : on n'y touche pas, un doigt est peut-être dessus
      racine.hidden = true; if (!e || !document.body) return; if (!racine.parentNode) document.body.appendChild(racine); racine.hidden = false; if (ask) ask.hidden = fil.hidden = false; lan.style.display = 'inline-flex';
      var c = null, vus = null; [true, false].forEach(function (net) {      // d'abord sans rien couvrir du tout (genants), sinon comme on peut
        if (!c && ask) ask.hidden = fil.hidden = false; if (!c) lan.style.display = 'inline-flex'; c = c || cherche(net); if (!c && moi) { lan.style.display = 'none'; c = cherche(net); } if (!c && ask) { ask.hidden = true; c = cherche(net); } if (!c && fil) { fil.hidden = true; c = cherche(net); }      // trop serré : le drapeau, le « ? », puis la grande question s'effacent, ils restent dans « Qui joue ? »
      });
      function propre(q, l) { vus = vus || genants().filter(function (o) { return o[4] > 1; }); return !vus.some(function (o) { return q[0] < o[2] && q[0] + l > o[0] && q[1] < o[3] && q[1] + 44 > o[1]; }); }
      if (!c) { racine.hidden = true; ou = null; return; } racine.style.left = Math.round(c[0]) + 'px'; racine.style.top = Math.round(c[1]) + 'px'; racine.style.visibility = '';
      function cherche(net) { var l = racine.offsetWidth || 140, w = innerWidth, h = innerHeight, r = e.getBoundingClientRect(), m = r.left + r.width / 2 - l / 2; racine.style.visibility = 'hidden';
      for (var l0 = [], y = r.top - 72; net && y > 56; y -= 20) l0.push([m, y]); if (net) l0.push([w / 2 - l / 2, 8]);      // plus haut, au-dessus de l'entrée, puis dans la barre
      return [[m, r.bottom + 8], [w - l - 10, h - 54], [10, h - 54], [m, h - 54], [m, r.top - 52], [w - l - 10, 74], [10, 74], [r.right + 8, r.top + r.height / 2 - 22], [r.left - l - 8, r.top + r.height / 2 - 22]].concat(l0).filter(function (q) { return q[0] >= 4 && q[1] >= 4 && q[0] + l <= w - 4 && q[1] + 44 <= h - 4 && libre(q[0], q[1], l) && (!net || propre(q, l)); })[0]; }
    }
    document.addEventListener('click', function () { setTimeout(placer, 150); }, true);      // l'entrée vient peut-être de se fermer : le bouton s'efface tout de suite
    setTimeout(placer, 300); setInterval(function () { if (!document.hidden) placer(); }, 1000);
  }); }
  // depuis le sommaire ou l'île : sans joueur, on passe d'abord par « Qui joue ? », qui ouvre ensuite le jeu demandé
  function adresse(url) {
    var d = (/(?:^|\/)(jeu-[\w-]+)\//.exec(url) || [])[1], sans = false; try { sans = !!sessionStorage.getItem('joueurs-sans'); } catch (e) { /* pas de session */ }
    return !S || !d || sans || actif() ? url : ICI + '?jeu=' + d;
  }

  if (S && /\/jeux\/(?:[\w-]+\.html)?$/.test(location.pathname)) document.addEventListener('click', function (e) { var a = e.target.closest && e.target.closest('a[href*="jeu-"]'); if (a) a.href = adresse(a.href); }, true);
  // The games written for teenagers and adults: a younger player is told so before going in, and can still go in with a grown-up.
  var POUR_GRANDS = { 'jeu-quantique': 12, 'jeu-argent': 12, 'jeu-persuasion': 12, 'jeu-saveurs': 12, 'jeu-chances': 12, 'jeu-sommeil': 12 };
  function tropGrand() {
    var j = actif(), v, r, m, CLEG = 'joueurs-grand-' + JEU; if (!j || !POUR_GRANDS[JEU] || +j.age >= POUR_GRANDS[JEU] || !document.body) return; try { if (sessionStorage.getItem(CLEG)) return; } catch (e) { return; }
    v = document.createElement('div'); v.id = 'joueurs-grand'; v.style.cssText = 'position:fixed;inset:0;z-index:2147482400'; r = v.attachShadow ? v.attachShadow({ mode: 'open' }) : v;
    r.innerHTML = '<style>.f{position:absolute;inset:0;display:flex;align-items:center;justify-content:center;padding:14px;background:rgba(20,24,50,.86);font:700 20px/1.3 "Baloo 2",Nunito,system-ui,sans-serif;color:#1d2340}.b{box-sizing:border-box;max-width:460px;max-height:100%;overflow:auto;padding:20px;border-radius:28px;background:#fff8ec;border:3px solid #1d2340;text-align:center}h2{margin:0 0 6px;font-size:27px;line-height:1.15}p{margin:0 0 14px}i{display:block;width:84px;height:92px;margin:0 auto 6px}svg{width:100%;height:100%}.p{display:grid;gap:10px}a,button{font:inherit;font-weight:800;color:inherit;cursor:pointer;min-height:50px;box-sizing:border-box;border:3px solid #1d2340;border-radius:20px;background:#fff;padding:8px 18px;text-decoration:none;display:flex;align-items:center;justify-content:center}.fort{background:#f7c85c}a:focus-visible,button:focus-visible{outline:4px solid #f2a52b;outline-offset:2px}@media(max-height:430px){i{display:none}.b{padding:12px 16px}.p{grid-template-columns:1fr 1fr}}</style>'
      + '<div class="f"><div class="b" role="dialog" aria-modal="true" aria-labelledby="h"><i>' + dessin(j, 'tete') + '</i><h2 id="h">Ce jeu est pour les plus grands</h2><p></p><div class="p"><a class="fort">Un jeu pour mon âge</a><button type="button">J’y vais avec un grand</button><a class="age">Changer mon âge</a></div></div></div>';
    r.querySelector('p').textContent = 'Il commence vers ' + POUR_GRANDS[JEU] + ' ans. Toi, tu as ' + j.age + ' ans' + ' : c’est normal si tu ne comprends pas tout.';
    m = r.querySelectorAll('a'); m[0].href = ICI + '../jeux/'; m[1].href = ICI + '?age=1'; r.querySelector('button').onclick = function () { try { sessionStorage.setItem(CLEG, '1'); } catch (e) { /* pas de session */ } v.remove(); };
    document.body.appendChild(v); m[0].focus();
  }
  if (S && POUR_GRANDS[JEU]) { if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', tropGrand); else tropGrand(); }
  if (S && JEU && PORTE) entrees();
  // venu de la ville ouverte (jeu-ville) : toute sortie vers le sommaire ramène dans la ville, là où l'on était. Au toucher, donc aussi pour un lien créé plus tard ; jeux/retour.js rattrape le reste
  try {
    if (/\/jeux\//.test(location.pathname)) { if (!/\/jeux\/(index\.html|noel\.html)?$/.test(location.pathname)) { sessionStorage.removeItem('ville-retour'); sessionStorage.removeItem('ville-la'); sessionStorage.removeItem('zoom-retour'); } }      // les deux sommaires : jeux/retour.js s'en charge, après avoir regardé d'où l'on vient
    else if (!/\/jeu-(ville|zoom)\//.test(location.pathname) && sessionStorage.getItem('zoom-retour') || !/\/jeu-ville\//.test(location.pathname) && sessionStorage.getItem('ville-retour')) {
      var duZoom = !/\/jeu-(ville|zoom)\//.test(location.pathname) && !!sessionStorage.getItem('zoom-retour');      // parti du grand zoom (jeu-zoom) : on y revient, au même endroit ; c'est lui qui rend ensuite à la ville
      var versJeux = function (a) { return a && /\/jeux\/(index\.html|noel\.html)?$/.test(a.pathname || '') && a.origin === location.origin; }, enVille = function (a) { a.href = ICI + (duZoom ? '../jeu-zoom/' : '../jeu-ville/'); }, prevu = 0;
      document.addEventListener('click', function (e) { var a = e.target.closest && e.target.closest('a[href]'); if (versJeux(a)) enVille(a); }, true);
      var nommer = function () { prevu = 0; document.querySelectorAll('a[href]').forEach(function (a) { if (!versJeux(a)) return; enVille(a); if (a.getAttribute('aria-label')) a.setAttribute('aria-label', duZoom ? (langue() === 'en' ? 'Back to the big zoom' : 'Retour au grand zoom') : langue() === 'en' ? 'Back to the city' : 'Retour à la ville'); (function lire(o) { [].forEach.call(o.childNodes, function (n) { if (n.nodeType === 1) lire(n); else if (n.nodeType === 3 && /[Jj]eux|[Gg]ames/.test(n.data)) n.data = n.data.replace(/[Rr]etour aux (autres )?jeux/, duZoom ? 'Retour au zoom' : 'Retour en ville').replace(/((Tous )?[Ll]es )?(autres )?[Jj]eux|((All )?[Tt]he )?(other )?[Gg]ames/, duZoom ? (langue() === 'en' ? 'The zoom' : 'Le zoom') : langue() === 'en' ? 'The city' : 'La ville'); }); })(a); }); };
      window.addEventListener('load', function () { nommer(); if (window.MutationObserver) new MutationObserver(function () { if (!prevu) prevu = setTimeout(nommer, 250); }).observe(document.body, { childList: true, subtree: true }); });
    }
  } catch (e) { /* mémoire refusée : le chemin habituel */ }
  // un jeu sans porte d'entrée (le dojo, le cahier…) : le visage du joueur se pose à côté du bouton « Jeux »
  if (S && JEU && PORTE) window.addEventListener('load', function () { setTimeout(function () {
    var r = document.getElementById('retour'), j = actif(), b; if (!r || document.querySelector('[data-entree]')) return;
    if (innerWidth >= 700 || !j) { b = boutonLangue(); b.id = 'la-langue'; b.className = ''; r.parentNode.insertBefore(b, r.nextSibling); } if (!j) return;
    b = document.createElement('button'); b.type = 'button'; b.id = 'qui-joue'; b.setAttribute('aria-label', j.nom + '. Changer de joueur'); b.style.cssText = 'flex:none;box-sizing:border-box;width:48px;height:48px;min-width:48px;min-height:48px;padding:3px;border:3px solid #1d2340;border-radius:50%;background:#fff8ec;display:inline-flex;align-items:center;justify-content:center;cursor:pointer';
    b.innerHTML = dessin(j, 'tete').replace('<svg', '<svg style="width:34px;height:36px;display:block;fill:revert;stroke:revert"'); b.onclick = quiJoue; r.parentNode.insertBefore(b, r.nextSibling);
    if (innerWidth >= 700) { var f = boutonFil(); f.id = 'le-fil'; f.className = ''; f.style.cssText = b.style.cssText; b.parentNode.insertBefore(f, b.nextSibling); }      // sur un téléphone, il est dans « Qui joue ? »
  }, 1700); });
  if (S && JEU && actif()) { var suite = lire('jeux-derniers', []); ecrire('jeux-derniers', [JEU].concat((Array.isArray(suite) ? suite : []).filter(function (x) { return x !== JEU; })).slice(0, 9)); }      // d'où qu'on vienne (île, liste, page des joueurs), le sommaire sait où reprendre
  if (S) {
    var reste = lire(TRANSIT, null); if (reste && reste.vers && un(reste.vers)) deplacer(reste);
    var jourCopie = new Date().toDateString(); if (tout().liste.length && S.getItem('joueurs-copie') !== jourCopie) { copierTout(); ecrire('joueurs-copie', jourCopie); if (window.indexedDB) window.addEventListener('load', function () { var s = document.createElement('script'); s.src = ICI + 'sauvegarde.js'; s.onload = function () { Sauvegarde.noter('jour').catch(function () { /* pas de base : le fichier des parents reste */ }); }; document.head.appendChild(s); }); }     // le cookie repart pour 400 jours
    // le programme de la journée : un rappel doux par-dessus n'importe quelle page, seulement si un joueur en a un ; jamais dans une page posée dans une autre
    if (window.top === window && tout().liste.some(function (j) { return S.getItem('joueurs-agenda-' + j.id) !== null; })) window.addEventListener('load', function () { function suite() { if (window.Agenda) window.Agenda.commencer(); } function mots() { if (window.Langues) window.Langues.avec('agenda', suite); else suite(); } if (window.Agenda) return mots(); var s = document.createElement('script'); s.src = ICI + 'agenda.js'; s.onload = mots; document.head.appendChild(s); });
    window.addEventListener('storage', function (e) { if (e.key === CLE && JEU && tout().actif !== actifIci) location.reload(); });
  }
  // le graphisme suit le niveau (ton.js) : 0 les dessins, 1 sobre (vers le collège), 2 la nuit et les courbes (vers le lycée). Un choix du joueur passe avant ; la série facile garde ses dessins
  // TON_SANS : la scène est le jeu (3D, aéroport, maison, métro…), ou le jeu a déjà ses trois tons (notions). TON_NUIT : ses titres sont clairs, son fond uni est donc sombre. TON_COURBES : les seuls où le ton 2 existe ; ailleurs on reste au sobre, car retourner les couleurs y fausserait le sens (les touches d'un piano, un ciel, un jeton jaune)
  var TON_SANS = /^jeu-(3d-.*|lire-chinois|quantique|argent|persuasion|saveurs|chances|sommeil|ville|zoom|briques|notions|aeroport|allemand|anglais|carnet-musique|chinois|danse|ecriture|emotions|espagnol|ferme|foret|gardiens|horloge|karate|maison|marche-noel|meteo|metro|olympiades|orchestre|planetes|ponts|poste|potager|robot|route|spectacle|tour-du-monde|tournee-traineau|train|tresor)$/,
    TON_NUIT = /^jeu-(baignade|braille|circuits|codes|cristaux|decouvertes|defi|engrenages|enquetes|ensemble|films|flocons|grammaire|grandes-musiques|grandes-oeuvres|habiter|histoire|histoires|instruments|internet|lumiere|melodies|microscope|mythes|pays|raconter|recits|regards|scene|sports|tables|village)$/,
    TON_COURBES = /^(jeu-(algebre|atelier-robot|calcul|formes|fractions|mesures|son|circuits|codes|decouvertes|engrenages|grammaire|grandes-musiques|histoire|internet|lumiere|melodies|microscope|tables)|)$/;
  function decor(id, v) { var k = 'joueurs-decor-' + id; if (v === undefined) { v = (lire(k, null) || {}).ton; return v === 0 || v === 1 || v === 2 ? v : null; } if (v === null) S.removeItem(k); else ecrire(k, { ton: v }); }
  function ton(jeu) { var j = S && actif(), c, f; if (!j) return 0; c = decor(j.id); if (c !== null) return c; if (jeu && serieJouee(j) === '4') return 0; f = force(j, jeu); return f >= 13.5 ? 2 : f >= 10.5 ? 1 : 0; }
  if (JEU && !TON_SANS.test(JEU) || /\/jeux\/(index\.html)?$/.test(location.pathname)) { var leTon = ton(JEU); if (leTon === 2 && !TON_COURBES.test(JEU)) leTon = 1; if (leTon) { document.documentElement.setAttribute('data-ton', leTon); if (TON_NUIT.test(JEU)) document.documentElement.setAttribute('data-nuit', ''); var sTon = document.createElement('script'); sTon.src = ICI + 'ton.js?v=1'; document.head.appendChild(sTon); } }
  // jouer sans réseau (jeux/hors-ligne.html) : le gardien du dossier ouvert ; tous les dossiers depuis le sommaire et la page de l'application. Jamais sur un serveur d'essai, sauf demande (« jeux-essai-gardien »)
  var GARDES = ['jeu', 'joueurs/', 'cartes/', 'univers/', 'ile-des-jeux/', 'calendriers-avent/', 'videos/', 'partitions/'];
  function horsLigne(tous) {
    if (!('serviceWorker' in navigator) || location.protocol !== 'https:' && !(S && S.getItem('jeux-essai-gardien'))) return Promise.resolve(0);
    var base = '/', ici = location.pathname, l = GARDES.filter(function (g) { return tous || ici.indexOf(base + g) === 0; });
    return Promise.all(l.map(function (g) { return navigator.serviceWorker.register(base + 'jeux-sw.js', { scope: base + g }).then(function () { return 1; }, function () { return 0; }); })).then(function (r) { return r.reduce(function (a, b) { return a + b; }, 0); });
  }
  try { if (window.navigator && 'serviceWorker' in navigator && window.top === window) window.addEventListener('load', function () { setTimeout(function () { horsLigne(/^\/jeux\//.test(location.pathname)); }, 2500); }); } catch (e) { /* page encadrée ailleurs */ }
  try { var seul = actif(); if (seul) cautionOubliee(seul.id); } catch (e) { /* les points ne doivent jamais gêner un jeu */ }
  var MOI = { horsLigne: horsLigne, ton: ton, decor: decor, possible: !!S, PERSOS: PERSOS, COULEURS: COULEURS, HABITS: HABITS, ICI: ICI, liste: function () { return tout().liste; }, un: un, actif: actif, creer: creer, choisir: choisir, modifier: modifier, supprimer: supprimer,
    compte: compte, mouvement: mouvement, annuler: annuler, louer: louer, retirer: retirer, caution: caution, rendreCaution: rendreCaution, niveau: niveau, langue: langue, boutonLangue: boutonLangue, dessin: dessin, signature: signature, pastille: pastille, quiJoue: quiJoue, filDuJeu: filDuJeu, mission: mission, annoncer: annoncer, palier: palier, SEUIL: SEUIL, adresse: adresse, AGE_MIN: AGE_MIN, AGE_MAX: AGE_MAX, retrouver: retrouver, copierTout: copierTout, lire: lire, ecrire: ecrire, partie: partie, _progres: progres,
    EFFORT: EFFORT, reprise: reprise, sonOuvert: sonOuvert, debuter: debuter, difficulte: difficulte, resultat: resultat, avance: avance, force: force, situer: situer, valeur: valeur, faute: faute, crans: function (id) { var j = un(id); return j ? crans(j) : null; },
    courant: courant, points: points, recompenser: recompenser, miChemin: miChemin, parJeu: parJeu, carteDe: carteDe, album: album, gardee: gardee, partieDe: partieDe, age: function (j) { return +j.age; }, vraiAge: vraiAge, ditAge: ditAge, PAYS: PAYS, ADULTE: ADULTE, tranche: palier, noterPaquets: function (a, n) { points(20 * n); } };
  // une autre langue que le français : le traducteur et ses textes passent avant tout le reste de la page, rien ne s'affiche en français d'abord
  if (langue() !== 'fr' && document.readyState === 'loading' && document.currentScript && !document.currentScript.async && !document.currentScript.defer) document.write('<script src="' + ICI + 'textes/liste.js"><\/script><script src="' + ICI + 'langues.js"><\/script>');
  // un seul système de joueurs : un vieux cartes/paquet.js qui voudrait poser le sien à la place est ignoré
  try { Object.defineProperty(window, 'Joueurs', { configurable: true, enumerable: true, get: function () { return MOI; }, set: function () { } }); } catch (e) { window.Joueurs = MOI; }
  // l'Île aux Mots charge ce fichier elle-même, mais elle a ses propres enfants : une fois tout le jeu arrivé, ailleurs.js donne leurs points au bon joueur
  if (/\/ile-aux-mots\//.test(location.pathname)) {
    var relier = function () { var s = document.createElement('script'); s.src = ICI + 'ailleurs.js'; document.head.appendChild(s); };
    if (document.readyState === 'complete') relier(); else window.addEventListener('load', relier);
  }
})();
