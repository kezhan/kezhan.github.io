/* Les sciences refaites : chaque réponse est retrouvée dans des faits écrits ici, à part des exercices, chose par chose.
 * Une fonction par exercice : (k, question) → [réponse retrouvée, réponse donnée]. verifier.js compare les deux sur des milliers de tirages. Un fait absent est une erreur : rien ne passe sans avoir été écrit deux fois.
 *   ETRE     chaque chose et tout ce qu'on en sait ; BOITES : ce qu'il faut savoir pour entrer dans une boite. Une chose doit entrer dans une seule des boites proposées.
 *   PAIRES   ce qui va ensemble ; SUITES : ce qui vient avant ; REPONSES : un bout de la question, un bout de la seule bonne réponse ; CORPS : où est chaque partie, d'après le haut et le bas */
'use strict';
var R = module.exports = {}, O = global.Exos, G = global.Gestes, ETRE = {}, BOITES = {}, PAIRES = {}, SUITES = [], REPONSES = [], vus = {};
function net(t) { return String(t).replace(/<[^>]*>/g, ' ').replace(/[\u00a0\s]+/g, ' ').trim().toLowerCase(); }
function nom(o) { return net(o.t || o.n); }
// « le caillou » et « le papier d'aluminium » : l'article s'en va
function nu(t) { return net(t).replace(/^(l’|le |la |les |un |une |des |du |de la |de l’|d’)/, ''); }
function etre(sorte, liste) { liste.split(',').forEach(function (x) { x = nu(x); (ETRE[x] = ETRE[x] || {})[sorte] = 1; }); }
function boite(nomB, sorte) { BOITES[net(nomB)] = sorte; }
function paires(t) { t.split('\n').forEach(function (l) { l = l.trim(); if (!l) return; l = l.split('='); (PAIRES[nu(l[0])] = PAIRES[nu(l[0])] || []).push(nu(l[1])); }); }
function suites(t) { t.split('\n').forEach(function (l) { l = l.trim(); if (l) SUITES.push(l.split('<').map(nu)); }); }
function reponses(t) { t.split('\n').forEach(function (l) { l = l.trim(); if (l) { l = l.split('=>'); REPONSES.push([net(l[0]), net(l[1])]); } }); }
var T = {};
R.outils = { par: T, net: net, nu: nu, etre: etre, boite: boite, paires: paires, suites: suites, reponses: reponses, vus: vus, ETRE: ETRE, BOITES: BOITES, PAIRES: PAIRES, SUITES: SUITES, REPONSES: REPONSES };

/* ---------- les choses ---------- */
etre('solide', 'caillou,crayon,cuillère,livre,clé,morceau de sucre,glaçon,cube,sable,sel,sucre,graines,riz,neige,givre,grêle,banquise'); etre('liquide', 'eau,lait,huile,jus d’orange,sirop,vinaigre,pluie,rosée,buée,eau du robinet,rivière,flaque,mer'); etre('gaz', 'vapeur invisible de l’air');
etre('vivant', 'chat,fourmi,poisson,poule,abeille,arbre,fleur,herbe,champignon,sapin,poussin'); etre('inerte', 'caillou,chaise,clé,livre,voiture,robot,nuage,lune,feu,eau,sable'); etre('produit', 'plume,nid,pelote de laine,miel,os,buche');
etre('verger', 'carotte,pomme,banane,salade,fraise,haricots,poire,tomate'); etre('laitier', 'lait,fromage,yaourt'); etre('cereale', 'pain,riz,pâtes'); etre('protéine', 'poisson,œuf,viande');
etre('animal', 'lait,œuf,poisson,viande,miel'); etre('plante', 'pain,carotte,riz,noix,huile de tournesol,fraise');
etre('sain', 'bien dormir,courir et jouer,se laver les mains,se brosser les dents,manger des légumes'); etre('excès', 'boire des sodas,manger des bonbons,rester longtemps devant un écran,manger des frites');
etre('déplace', 'vélo,bus,trottinette,train,bateau'); etre('parle', 'téléphone,lettre'); etre('voir', 'lunettes,loupe,lampe');
etre('électrique', 'frigo,télévision,aspirateur,ordinateur,lave-linge,sèche-cheveux,lampe de poche,téléphone'); etre('muscles', 'vélo,livre,ciseaux,marteau,parapluie,bougie,chaise'); etre('secteur', 'frigo,lave-linge,télévision,sèche-cheveux'); etre('accu', 'lampe de poche,téléphone');
etre('souffle', 'éolienne,ballon gonflé,éventail,bateau à voile,moulin à vent'); etre('sans souffle', 'marteau,ciseaux,clé,chaise'); etre('source', 'pile,batterie'); etre('récepteur', 'ampoule,petit moteur,sonnette');
etre('métal', 'clou,cuillère en métal,pièce de monnaie,papier d’aluminium,trombone,clé'); etre('isolant', 'gomme,cuillère en plastique,bouchon de liège,feuille de papier,pelote de laine,buche');
etre('broute', 'vache,lapin,mouton,girafe,zèbre,éléphant'); etre('chasse', 'lion,tigre,requin,serpent,araignée,hibou'); etre('de tout', 'ours brun,rat,poule,renard');
etre('bonnes dents', 'se brosser les dents matin et soir,boire de l’eau,croquer une pomme,voir le dentiste une fois par an'); etre('caries', 'sucer des bonbons longtemps,boire du soda,manger du sucre le soir au lit');
etre('poils', 'chat,lapin,ours,vache'); etre('plumes', 'poule,canard,hibou,moineau'); etre('écailles', 'poisson,serpent,lézard'); etre('six pattes', 'abeille,fourmi,papillon,scarabée'); etre('autre nombre', 'araignée,escargot,ver de terre,crabe');
etre('continu', 'chat,enfant,poulain,lapin,agneau'); etre('mue', 'sauterelle,chenille,crabe,araignée,cigale'); etre('os', 'fémur,crâne,côte'); etre('muscle', 'biceps,triceps,mollet'); etre('articulation', 'coude,genou,épaule,cheville');
etre('végétal', 'chêne,herbe,fraise des bois'); etre('herbivore du bois', 'chenille,lapin,écureuil'); etre('chasseur du bois', 'hibou,renard,araignée');
etre('marin', 'baleine,dauphin,requin,crabe'); etre('forestier', 'écureuil,hibou,renard,hérisson'); etre('savane', 'girafe,lion,zèbre'); etre('mare', 'grenouille,canard,têtard'); etre('pôles', 'manchot,ours blanc,phoque');
etre('abri', 'laisser un tas de feuilles pour le hérisson,planter des fleurs pour les abeilles,poser un nichoir pour les mésanges'); etre('tort', 'jeter des déchets dans l’herbe,mettre du poison contre les limaces,tondre très court, partout, tout le temps'.replace(/, /g, ';')); Object.keys(ETRE).forEach(function (x) { if (/;/.test(x)) { ETRE[x.replace(/;/g, ', ')] = ETRE[x]; delete ETRE[x]; } });
etre('pourrit', 'épluchures,trognon de pomme,coquille d’œuf,feuilles mortes,trognon,peau de banane'); etre('emballage', 'carton,canette,bouteille en plastique,journal'); etre('en verre', 'bocal,pot de confiture en verre');
etre('épargne', 'fermer le robinet en se brossant les dents,éteindre en sortant,venir à pied à l’école,garder ses vêtements longtemps'); etre('perd', 'laisser couler l’eau,chauffer avec la fenêtre ouverte,laisser la télévision allumée');
etre('entrée', 'clavier,souris,micro'); etre('sortie', 'écran,imprimante,hautparleur'); etre('calcul', 'processeur');
[['Solide', 'solide'], ['Liquide', 'liquide'], ['Eau solide', 'solide'], ['Eau liquide', 'liquide'], ['Gaz', 'gaz'], ['Vivant', 'vivant'], ['Pas vivant', 'inerte'], ['Jamais vivant', 'inerte'], ['Fait par un vivant', 'produit'], ['Fruits et légumes', 'verger'], ['Fruits, légumes', 'verger'], ['Produits laitiers', 'laitier'], ['Laitages', 'laitier'], ['Céréales, pâtes, riz', 'cereale'], ['Pain, pâtes, riz', 'cereale'], ['Viande, poisson, œufs', 'protéine'], ['D’un animal', 'animal'], ['D’une plante', 'plante'],
  ['C’est bon pour moi', 'sain'], ['Pas trop souvent', 'excès'], ['Se déplacer', 'déplace'], ['Parler de loin', 'parle'], ['Voir mieux', 'voir'], ['Avec électricité', 'électrique'], ['Sans électricité', 'muscles'], ['De la prise', 'secteur'], ['D’une pile ou d’une batterie', 'accu'], ['Grâce à l’air', 'souffle'], ['Sans l’air', 'sans souffle'], ['Donne le courant', 'source'], ['Reçoit le courant', 'récepteur'], ['Le courant passe', 'métal'], ['Le courant s’arrête', 'isolant'], ['Des plantes', 'broute'], ['Des animaux', 'chasse'], ['Herbivore', 'broute'], ['Carnivore', 'chasse'], ['Omnivore', 'de tout'],
  ['Bon pour les dents', 'bonnes dents'], ['Mauvais pour les dents', 'caries'], ['Poils', 'poils'], ['Plumes', 'plumes'], ['Écailles', 'écailles'], ['Insecte : 6 pattes', 'six pattes'], ['Pas un insecte', 'autre nombre'], ['Peu à peu', 'continu'], ['Par mues', 'mue'], ['Os', 'os'], ['Muscle', 'muscle'], ['Articulation', 'articulation'], ['Plante', 'végétal'], ['Mange des plantes', 'herbivore du bois'], ['Mange des animaux', 'chasseur du bois'], ['Dans la mer', 'marin'], ['Dans la forêt', 'forestier'], ['La savane', 'savane'], ['La mare', 'mare'], ['Le froid polaire', 'pôles'], ['Les aide', 'abri'], ['Leur fait du mal', 'tort'],
  ['Au compost', 'pourrit'], ['Compost', 'pourrit'], ['Au recyclage', 'emballage'], ['Bac de tri', 'emballage'], ['Verre', 'en verre'], ['Économise', 'épargne'], ['Gaspille', 'perd'], ['Fait entrer', 'entrée'], ['Entrer', 'entrée'], ['Fait sortir', 'sortie'], ['Sortir', 'sortie'], ['Calculer', 'calcul']].forEach(function (x) { boite(x[0], x[1]); });

/* ---------- ce qui va ensemble ---------- */
paires('l’abeille=miel\n le mouton=laine\n la poule=œuf\n la vache=lait\n l’arbre=buche\n la vache=herbe\n le lapin=carotte\n l’écureuil=noix\n la poule=graines\n le hérisson=ver\n le coude=avant-bras\n le genou=jambe\n le poignet=main\n la cheville=pied\n le cou=tête\n le blé=pain\n la vache=fromage\n le cochon=jambon\n parapluie=rester au sec\n lampe=voir la nuit\n ciseaux=couper\n vélo=se déplacer\n brosse=se laver les dents\n planter un clou=marteau\n couper du papier=ciseaux\n garder au frais=frigo\n voir l’heure=horloge\n creuser la terre=pelle\n ampoule=bougie\n aspirateur=balai\n horloge=soleil\n jeu vidéo=ballon');
paires('la glace devient eau=fusion\n l’eau devient glace=solidification\n l’eau devient vapeur=évaporation\n l’écureuil=noix\n le hibou=souris\n le dauphin=poisson\n l’abeille=nectar des fleurs\n les incisives=coupent\n les canines=déchirent\n les molaires=écrasent\n le pain, les pâtes, le riz=de l’énergie pour longtemps\n la viande, le poisson, les œufs=de quoi construire les muscles\n les fruits et légumes=vitamines\n les laitages=calcium pour les os\n le poussin=poule\n le têtard=grenouille\n la chenille=papillon\n l’agneau=mouton');
paires('plumes, bec, ne vole pas=manchot\n poils, vole la nuit=chauvesouris\n coquille, pas de pattes=escargot\n écailles, nageoires=requin\n six pattes, élytres=scarabée\n le ver de terre=mange les feuilles mortes\n le champignon=fait pourrir le bois mort\n le bousier=enterre les crottes\n les pattes du canard=nager\n les ailes du moineau=voler\n les pattes du lapin=sauter\n les nageoires du poisson=nager vite sous l’eau\n le clavier=écrire\n l’écran=voir\n la souris=montrer et cliquer\n le hautparleur=entendre\n l’imprimante=mettre sur papier');

/* ---------- ce qui vient avant ---------- */
suites('une plume<une pomme<une chaise<une voiture\n un jour de neige : 0 degré<un jour de printemps : 15 degrés<un jour d’été : 30 degrés<un bain bien chaud : 38 degrés\n je prends de l’eau<je la verse dans un bac<je la mets au congélateur<j’ai un glaçon\n la graine<le germe<la plante en fleur<la plante fanée\n on sème le blé<le blé pousse<on écrase les grains : la farine<le boulanger cuit le pain\n je mouille mes mains<je mets du savon<je frotte longtemps, même entre les doigts<je rince et je sèche\n je prends mon petit-déjeuner<j’apprends à l’école<je joue dehors<je dors longtemps\n le feu de bois<la bougie<l’ampoule électrique');
suites('le linge sort mouillé de la machine<on l’étend au soleil et au vent<l’eau s’évapore dans l’air<le linge est sec\n l’herbe<le lapin<le renard\n le bébé n’a pas de dents<les dents de lait sortent<les dents de lait tombent<toutes les dents définitives sont là\n des bonbons : de temps en temps<du poisson : deux fois par semaine<des laitages : chaque jour<des fruits et légumes : plusieurs fois par jour\n le bébé<l’enfant<l’adulte<la personne âgée');
suites('je prends deux bouteilles et du sable bien sec<je verse le sable dans une bouteille<je perce un petit trou dans un carton, entre les deux<je retourne : le sable coule\n les œufs sur la feuille<la chenille<la chrysalide<le papillon\n les œufs dans la mare<le têtard sans pattes<le têtard avec des pattes et une queue<la grenouille\n le cerveau donne l’ordre<le nerf porte le message<le biceps se raccourcit<l’avant-bras se lève\n la salade<l’escargot<le hérisson\n les algues<le têtard<le poisson<le héron\n le trognon de pomme : quelques mois<le chewing-gum : environ 5 ans<la canette : environ 200 ans<la bouteille en verre : environ 4 000 ans\n mettre du dentifrice<brosser toutes les dents<rincer la bouche<ranger la brosse\n j’appuie sur une touche<le processeur reçoit le signal<la lettre s’affiche<j’enregistre mon texte');

/* ---------- un bout de la question => un bout de la seule bonne réponse ---------- */
reponses(`quel objet est le plus lourd => éléphant
quel objet est le plus léger => plume
que nous apprend la balance => pas toujours le plus lourd
le plateau du livre descend => livre est plus lourd
à la même hauteur => aussi lourds
le livre est plus lourd que la pomme. lequel => livre
quand le liquide rouge du thermomètre monte => plus chaud
à quoi sert un thermomètre => température
que peut-on dire d’un liquide => prend la forme
que peut-on dire d’un solide => garde sa forme
que fait le dessus de l’eau => reste plat
un seul grain de sable => un solide
la glace, c’est quoi => eau solide
qu’est-ce qui fait fondre la glace => la chaleur
fondu dans la main => main est chaude
commence à geler quand => ^0 degré
comment refaire de la glace => au froid
bouge toute seule sur la route => non
l’arbre ne marche pas => oui
le chat a soif => de l’eau
pour ne pas faner => de l’eau
de quoi la plante avait-elle besoin => d’eau
un chien est attaché => prévenir un adulte
fabriquer un pantin => au coude
entre l’épaule et la main fermée => coude
quand faut-il se laver les mains => avant de manger
pourquoi se brosser les dents => enlever les restes
combien de temps faut-il dormir => 10 heures
juste avant de dormir => histoire
du robinet au jardin => arrosoir
avant d’inventer un objet => besoin
son fil est abimé => on ne le touche pas
mettre un objet dans une prise => non, jamais
où est passée l’eau => vapeur
d’où viennent ces gouttes => vapeur d’eau de l’air
que contient un verre vide => de l’air
comment sais-tu que l’air existe => vent
pourquoi l’eau n’a-t-elle pas touché => prend de la place
que nous montre cette expérience => peut porter
le circuit doit être => boucle fermée
on ouvre l’interrupteur => s’éteint
l’ampoule ne s’allume pas. que vérifies-tu => boucle est bien fermée
des expériences d’électricité à la maison => 4,5 volts
que dit-on du clou en fer => conducteur
que dit-on du trombone => conducteur
que dit-on du morceau de gomme => isolant
que dit-on du bouchon => isolant
entourés de plastique => ne sorte pas
deux cuillères => métal
manqué à la plante du placard => la lumière
de quoi une graine a-t-elle besoin pour germer => d’eau
que nous apprend cet essai => froid
longues canines pointues => viande
grandes dents plates => herbe
et l’être humain => omnivore
combien de dents de lait => 20
pourquoi les dents de lait tombent => définitive pousse
autant qu’on veut => de l’eau
mettre pour la plus grande part => légumes
des pâtes et du pain à midi => légumes
si tu as grandi cette année => en mesurant
qu’est-ce qui grandit avec toi => mes os
58 s, puis 61 s => environ 60
pourquoi mesurer trois fois => presque le même
six pattes, deux antennes => abeille
huit pattes => araignée
la chauvesouris vole => poils et allaite
le dauphin nage => respire de l’air
quitter sa vieille peau => ne peut pas grandir
courbe de taille d’un insecte => escalier
1 cm, 1 cm, 2 cm => par mues
comment le muscle plie-t-il => tire
qui le tend de nouveau => triceps
attaché à l’os => tendon
s’il n’y a plus d’herbe => il a faim
on chasse tous les renards => plus de lapins
par quoi commencent presque toutes => plante ou une algue
fourrure épaisse => chaleur
on assèche la mare => perdent leur milieu
le meilleur déchet => ne produit pas
le moins de déchets => pomme
font changer le robot de case => 3
une case trop tôt => ajouter
majuscule au clavier => majuscule
avant d’éteindre => enregistrer`);

/* ---------- retrouver ---------- */
// la seule boite où chaque chose peut entrer
T.boites = function (q) { return [q.items.map(function (o) { var e = ETRE[nu(o.t)], t = q.boites.map(function (b, j) { if (!BOITES[net(b)]) throw new Error('boite inconnue : ' + b); return e && e[BOITES[net(b)]] ? j : -1; }).filter(function (j) { return j >= 0; }); vus['e' + nu(o.t)] = 1; return t.length === 1 ? t[0] : o.t + ' : ' + t.length + ' boites'; }), q.items.map(function (o) { return o.b; })]; };
T.paires = function (q) { return [q.gauche.map(function (o) { var p = PAIRES[nu(o.t || o.n)] || [], t = q.droite.map(function (d, j) { return p.indexOf(nu(d.t || d.n)) >= 0 ? j : -1; }).filter(function (j) { return j >= 0; }); return t.length === 1 ? t[0] : (o.t || o.n) + ' : ' + t.length + ' paires'; }), q.bon]; };
T.suite = function (q) { var n = q.items.map(function (o) { return nu(o.t || o.n); }), s = SUITES.filter(function (s) { return n.every(function (x) { return s.indexOf(x) >= 0; }); })[0]; return [s ? n.map(function (x, i) { return i; }).sort(function (a, b) { return s.indexOf(n[a]) - s.indexOf(n[b]); }) : 'suite inconnue : ' + n, q.bon]; };
T.reponse = function (question, options, bon) { var d = net(question), f = REPONSES.filter(function (r) { return d.indexOf(r[0]) >= 0; }), t; if (f.length !== 1) return [f.length + ' faits pour : ' + d, bon]; vus['r' + f[0][0]] = 1; t = options.map(function (o, i) { return (f[0][1][0] === '^' ? net(o.t || o.n).indexOf(f[0][1].slice(1)) === 0 : net(o.t || o.n).indexOf(f[0][1]) >= 0) ? i : -1; }).filter(function (i) { return i >= 0; }); return [t.length === 1 ? t[0] : t.length + ' réponses avec « ' + f[0][1] + ' »', bon]; };
// ce qu'on cherche, d'après la consigne, dans un essai où l'on ne change qu'une chose
var CHERCHE = [['aller plus loin avec de grandes ailes|plus loin avec de grandes ailes', 'les ailes'], ['métal conduit', 'la cuillère'], ['besoin de lumière', 'la place'], ['besoin d’eau', 'l’eau'], ['trou est plus grand', 'le trou'], ['avec plus de sable', 'le sable'], ['dormir plus', 'le sommeil']]; T.cherche = CHERCHE;
// chaque partie d'une planche a son point ; on vérifie l'ordre de haut en bas, écrit ici
var HAUT = { plante: 'la fleur<la feuille<la tige<les racines', corps: 'le cou<l’épaule<le coude<le poignet<le genou<la cheville', os: 'le crâne<les côtes<la colonne vertébrale<le fémur', bras: 'le biceps<l’os du bras<le triceps<le coude', dents: 'les incisives<les canines<les molaires' }; T.haut = HAUT;
function planche(q) { var o = HAUT[q.planche].split('<'); return [o.filter(function (m) { return q.mots.indexOf(m) >= 0; }), q.mots.slice().sort(function (a, b) { return q.places[q.bon[q.mots.indexOf(a)]][1] - q.places[q.bon[q.mots.indexOf(b)]][1]; })]; }
T.sorte = function (q) {
  var v = (net(q.dit).match(/\d+/g) || []).map(Number);
  switch (q.type) {
    case 'ranger': return T.boites(q); case 'relier': return T.paires(q); case 'ordre': return T.suite(q); case 'legender': return planche(q); case 'prevoir': return T.reponse(q.question, q.options, q.bon);
    case 'varier': var c = CHERCHE.filter(function (x) { return x[0].split('|').some(function (t) { return net(q.dit).indexOf(t) >= 0; }); }); return [c.length === 1 ? c[0][1] : c.length + ' recherches', q.facteurs[q.teste].nom];
    case 'brancher': return ['oui', G.boucleFermee(q.pieces, q.sol)];
    case 'choix': return T.reponse(q.dit, q.options, q.bon);
  }
};
Object.keys(O.X).filter(function (x) { return /S$/.test(x); }).forEach(function (x) { R[x] = function (k, q) { return T.sorte(q) || ['type ' + q.type, '']; }; });
// lire et régler un thermomètre : la hauteur du liquide rouge, entre les traits numérotés du dessin
function lu(vue) { var t = (vue.match(/<text x="142" y="([\d.]+)"[^>]*>(\d+)</g) || []).map(function (x) { var m = /y="([\d.]+)"[^>]*>(\d+)</.exec(x); return [+m[1] - 5, +m[2]]; }), h = +/x="82" y="([\d.]+)" width="10" height="[\d.]+" fill="#e8504a"/.exec(vue)[1], a = t[0], b = t[t.length - 1]; return Math.round(a[1] + (h - a[0]) * (b[1] - a[1]) / (b[0] - a[0])); }
R.thermoS = function (k, q) { if (q.type === 'regler') return [[+/(\d+) degrés/.exec(q.dit)[1]], [lu(O.scenes.thermometre.dessin(q.bons[0], q))]]; if (q.temperature !== undefined) return [lu(q.vue) + ' degrés', q.options[q.bon].t]; return T.sorte(q); };
R.grandirS = function (k, q) { if (q.type !== 'nombre') return T.sorte(q); var v = q.dit.match(/\d+/g).map(Number); return [v[1] - v[0], q.bon]; };
R.sablierS = function (k, q) { if (q.type !== 'nombre') return T.sorte(q); var v = q.dit.match(/\d+/g).map(Number); return [v[0] * v[1], q.bon]; };
R.robotsS = function (k, q) { return k > 0 && k < 4 ? require('./refaire-ce1.js').deplacementM([0, 0, 2, 3][k], q) : T.sorte(q); };
// les faits eux-mêmes : pas deux fois la même question, et tous servent
R.faits = function (ok) {
  REPONSES.forEach(function (r, i) { ok(REPONSES.every(function (s, j) { return i === j || s[0] !== r[0]; }), 'fait écrit deux fois : ' + r[0]); });
  Object.keys(O.essais).forEach(function (e) { ok(O.essais[e](false, 'clou') !== O.essais[e](true, 'clou') && !/undefined|NaN/.test(O.essais[e](true, 'clou') + O.essais[e](false, 'clou')), 'essai ' + e); });
  Object.keys(O.objets).forEach(function (x) { ok(!/undefined|NaN/.test(O.objets[x]()), 'dessin ' + x); });
  // l'ombre : plus le soleil est haut, plus elle est courte ; plus l'objet est près de la lampe, plus elle est grande
  ok(O.scenes.soleil.ombre(20) > O.scenes.soleil.ombre(60) && O.scenes.soleil.ombre(45) === 100, 'ombre du soleil'); ok(O.scenes.ombre.taille(40) > O.scenes.ombre.taille(160) && O.scenes.ombre.taille(200) === 20, 'ombre de la lampe');
};
