/* Les sciences du CM1 et du CM2, refaites : les mêmes outils que refaire-sci.js, avec les faits du cycle 3, écrits à part des questions.
 * REPONSES : un morceau de la question => un morceau de la bonne réponse, qu'aucune autre réponse ne contient. */
'use strict';
var S = require('./refaire-sci.js'), F = S.outils, O = global.Exos, R = module.exports = {}, etre = F.etre, paires = F.paires, suites = F.suites, reponses = F.reponses;
var B = function (t) { t.split('\n').forEach(function (l) { l = l.trim().split('=>'); if (l[1]) { F.boite(l[0].trim(), l[1].trim()); etre(l[1].trim(), l[2]); } }); };
// la boite => son nom ici => ce qui y entre
B(`Plusieurs parties => se distinguent => l’eau et le sable,l’eau et l’huile,l’eau et les cailloux
Hétérogène => se distinguent => la salade de légumes,la soupe avec des morceaux
Une seule => confondus => l’eau et le sirop,l’eau salée,l’eau sucrée
Homogène => confondus => l’eau et le vinaigre
Se dissout => soluble => sel,sucre,miel
Ne se dissout pas => insoluble => sable,riz,huile,graines
Fait sa lumière => source => Soleil,bougie allumée,feu,ampoule allumée
La reçoit seulement => éclairé => Lune,livre,pomme,mur
Tout droit => rectiligne => ascenseur,bille dans un tube droit,train sur une voie droite
En rond => circulaire => grande roue,bout d’une aiguille d’horloge,pale de l’éolienne
La voit avancer => resté dehors => personne sur le quai,vache dans le pré,moineau posé sur un toit
La voit immobile => à bord => rien
Des os => vertébré => chat,grenouille,moineau,lézard
Pas d’os => invertébré => ver de terre,escargot,abeille,crabe
Mammifère => allaite => dauphin,chauvesouris,baleine,hérisson
Oiseau => emplumé => manchot,poule,hibou
Insecte => hexapode => fourmi,papillon,scarabée
D’un œuf => pondu => poussin,caneton,tortue,grenouille,abeille,moineau,papillon
Ovipare => pondu => tortue
Du ventre de sa mère => porté => chaton,veau,bébé dauphin,éléphanteau
Vivipare => porté => baleine,chauvesouris,souris,lion
Vivant => vivant => grenouille,algue,têtard,herbe du bord
Non vivant => sans vie => eau,caillou,lumière du soleil
Du dedans de la Terre => profond => séisme,éruption
Du temps qu’il fait => météo => inondation,avalanche,tempête
L’aide => calme => bien dormir,faire une seule chose à la fois,ranger sa table
La dérange => bruit => télévision allumée,téléphone qui vibre,avoir faim
On voit bien => transparent => vitre propre,eau claire,verre à lunettes
Transparent => transparent => eau claire
Translucide => flou => papier calque,brouillard,glace pleine de bulles
On ne voit rien => opaque => carton,mur,papier d’aluminium,planche de bois
Opaque => opaque => carton
Sans danger => faible => rien
Dangereux => mortel => sèche-cheveux près du bain,clou dans une prise,cerfvolant près des lignes
Se renouvelle => toujours là => vent,soleil,eau des rivières
S’épuise => fossile => pétrole,charbon,gaz naturel
Fabrique avec la lumière => producteur => herbe,chêne,algue de la mare
Mange les autres => consommateur => lapin,renard,hibou
Défait les restes => décomposeur => champignon,ver de terre`);
// les noms qui ont une virgule ne passent pas par une liste
function seul(sorte, noms) { noms.forEach(function (n) { n = F.nu(n); (F.ETRE[n] = F.ETRE[n] || {})[sorte] = 1; }); }
seul('à bord', ['toi, sur ton siège', 'ta voisine, assise en face', 'le chat dans son panier, dans le train']); seul('faible', ['la pile de 4,5 volts', 'la lampe de poche', 'la télécommande à piles']); seul('mortel', ['un fil abimé, sans son plastique']);
seul('épargne', ['mettre un pull avant de monter le chauffage', 'éteindre en sortant', 'mettre un couvercle sur la casserole', 'aller à l’école à pied']); seul('perd', ['laisser le frigo ouvert', 'chauffer une pièce vide', 'prendre la voiture pour 300 m']);

paires(`homogène=on ne voit qu’une seule chose\n hétérogène=on voit plusieurs parties\n se dissoudre=se mélanger à un liquide\n fondre=devenir liquide à la chaleur
cailloux et sable=tamiser\n terre au fond de l’eau=verser doucement\n eau trouble=filtrer\n sel de la mer=laisser évaporer
poils et lait=mammifère\n plumes=oiseau\n six pattes=insecte\n coquille, pied mou=mollusque
ovipare=qui pond des œufs\n vivipare=dont le petit grandit dans le ventre\n allaiter=donner son lait
l’abeille et la fleur=chacune aide l’autre\n le renard et le lapin=l’un mange l’autre\n la puce et le chat=l’une vit aux dépens de l’autre\n deux arbres très serrés=ils se disputent la lumière
la terre tremble=un séisme\n la lave sort=une éruption\n la rivière déborde=une inondation\n la neige dévale=une avalanche
l’oreille=des sons\n le nez=des odeurs\n la langue=des gouts\n la peau de la main=du chaud et du froid
l’éolienne=du vent\n le panneau solaire=de la lumière du Soleil\n le barrage=de l’eau qui descend\n la voiture à essence=du pétrole
la lampe=de la lumière\n le radiateur=de la chaleur\n le petit moteur=du mouvement\n le hautparleur=du son
la souris=trois semaines\n le chat=deux mois\n l’être humain=neuf mois\n l’éléphant=presque deux ans
la plante=de l’eau, de l’air et du sol\n le lapin=des plantes qu’il mange\n le renard=des animaux qu’il mange
le cœur=pousser le sang\n les poumons=prendre l’oxygène de l’air\n l’intestin grêle=prendre les nutriments\n les muscles=bouger le corps
ralentir=les freins\n choisir sa route=le guidon\n avancer=le pédalier et la chaine\n être vu la nuit=les lumières
la vitre=le verre est transparent\n le ciré=le plastique arrête la pluie\n la casserole=le métal conduit la chaleur\n le manche de la casserole=le bois conduit mal la chaleur`);

suites(`j’enlève les feuilles à la passoire<je laisse la terre tomber au fond<je filtre l’eau du dessus<je recueille une eau plus claire
l’escargot : quelques mètres<un enfant qui marche : 4 km<le vélo : 15 km<le train rapide : 300 km
la poule pond un œuf<elle le couve, bien au chaud<le poussin casse la coquille<le poussin court derrière sa mère
la feuille tombe de l’arbre<les vers et les cloportes la grignotent<les champignons finissent de la défaire<la terre plus riche nourrit l’arbre
le magma s’amasse sous le volcan<il monte dans la cheminée<la lave coule hors du cratère<elle refroidit et devient de la roche
l’œil voit le ballon<un nerf porte le message au cerveau<le cerveau décide<les muscles de la main l’attrapent
la lampe éclaire la pomme<la pomme renvoie de la lumière<la lumière entre dans ton œil<ton cerveau reconnait la pomme
l’eau descend du barrage<elle fait tourner une grande roue<la roue entraine une machine qui fait du courant<le courant arrive à ta lampe
la nouvelle Lune<le premier quartier<la pleine Lune<le dernier quartier
l’abeille dépose du pollen sur le pistil<le pollen rejoint l’ovule<le pistil grossit et devient un fruit<la graine murit dans le fruit
une seule cellule, minuscule<un embryon, dont le cœur se met à battre<un fœtus, qui grandit et bouge<la naissance, après environ neuf mois
le blé<la souris<le hibou
je mâche la tartine<l’estomac la change en bouillie<les nutriments passent dans le sang<le sang les porte jusqu’au muscle
le messager à cheval<le télégraphe électrique<le téléphone à fil<le message sur téléphone portable
je dis de quoi on a besoin<je dessine plusieurs idées<je fabrique un premier modèle<je l’essaie et je l’améliore`);

reponses(`comment appelle-t-on ce mélange => hétérogène
l’air est-il un mélange => plusieurs gaz
boisson gazeuse que l’on vient d’ouvrir => bulles
cette façon de séparer => décantation
peut-on boire cette eau => microbes
des clous en fer sont tombés => aimant
où est passé le sucre => trop petits
pourquoi en reste-t-il => ne peut pas dissoudre plus
5 g de sel dans 100 g => 105
pourquoi remuer aide-t-il => eau nouvelle
pourquoi a-t-elle grandi => plus de lumière
l’ombre propre => pas éclairé
l’ombre portée => sur le sol
pour ta voisine de siège => immobile
pour une personne restée sur le quai => en mouvement
qui va le plus vite => vélo
six ? non, huit => araignée
des nageoires ? oui => poisson
de la même espèce quand => avoir des petits
le mulet, qui n’a presque jamais => deux espèces
l’ornithorynque a un bec => mammifères
la grenouille pond-elle => mangés avant
toutes les haies => nids
les insectes qui visitent les fleurs => moins de pommes
la terre tremble et tu es => sous une table
pourquoi la terre tremble-t-elle => plaques
pour retenir longtemps => plusieurs jours
à quoi sert surtout le casque => cerveau
comment est le papier calque => translucide
vois-tu ton pull blanc => ^non
pourquoi brillent-elles moins => courant est plus faible
on dévisse la première => s’éteint
relie directement les deux bornes => court-circuit
d’où vient la lumière de la lune => soleil
d’une pleine lune à la suivante => mois
pourquoi la lune change-t-elle => côté éclairé
la fécondation, c’est => cellule de la mère
comment le bébé reçoit-il => cordon
toutes les plantes disparaissent => manquer de nourriture
à la base de presque toute => algues
un poison reste => héron
un réseau alimentaire, c’est => se croisent
pourquoi le cœur accélère-t-il => plus de sang
fumer abime surtout => poumons
de combien de cases le robot avance-t-il => ?
on a écrit 3 fois au lieu de 4 => manque un côté
quel ordre manque => tourner
il fait jour. que fait le programme => éteint
toujours les mêmes vidéos => choisies par des gens`);
F.REPONSES.splice(F.REPONSES.findIndex(function (r) { return r[1] === '?'; }), 1); // celle-là se calcule

[['dans l’eau tiède', 'l’eau'], ['pente est plus raide', 'la pente'], ['cloportes préfèrent-ils l’ombre', 'la lumière'], ['plus épais arrête-t-il', 'le papier'], ['plié en accordéon', 'la feuille']].forEach(function (x) { F.par.cherche.push(x); });
var H = F.par.haut; H.volcan = 'le cratère<la cheminée<la coulée de lave<la chambre magmatique'; H.fleur = 'le pistil<l’étamine<le pétale<l’ovule'; H.digestion = 'la bouche<l’œsophage<l’estomac<l’intestin grêle<le gros intestin'; H.coeur = 'les poumons<le cœur<l’intestin<les muscles';

var ici = /^(melange|separer|dissoudre|ombre|mouvement|cle|naitre|ecosysteme|terre|cerveau|lumiere|boucle2|energie|lune|naissance|reseau|sang|inventer|boucle)S$/;
Object.keys(O.X).filter(function (x) { return ici.test(x); }).forEach(function (x) { R[x] = function (k, q) { return F.par.sorte(q) || ['type ' + q.type, '']; }; });
// l'ombre : 20 cm à la distance v d'une lampe, l'écran à 200 ; ou un bâton de 100 cm sous un Soleil à v degrés
R.ombreS = function (k, q) { if (q.type !== 'regler') return F.par.sorte(q); var v = q.bons[0], n = /mesure (\d+) cm\.$/.exec(q.dit)[1], a = q.scene === 'ombre' ? 4000 / v : 100 * Math.cos(v * Math.PI / 180) / Math.sin(v * Math.PI / 180); return [Math.round(a), +n]; };
// le visage de la Lune, lu dans la phrase : 0, 2, 4, 6 huitièmes de tour
R.luneS = function (k, q) { if (q.type !== 'regler') return F.par.sorte(q); var i = ['nouvelle', 'premier', 'pleine', 'dernier'].findIndex(function (m) { return q.dit.indexOf(m) >= 0; }); return [[i * 2, i * 2], q.bons]; };
// les pointes trompent : on mesure le trait noir, dans le dessin
R.cerveauS = function (k, q) { if (!q.vue) return F.par.sorte(q); var L = (q.vue.match(/M([\d.]+) [\d.]+H([\d.]+)/g) || []).map(function (m) { m = /M([\d.]+) [\d.]+H([\d.]+)/.exec(m); return m[2] - m[1]; }); return [L[0] === L[1] ? 'Ils sont pareils.' : L[0] > L[1] ? 'Celui du haut.' : 'Celui du bas.', q.options[q.bon].t]; };
R.boucleS = function (k, q) { if (k === 1 || k === 3) return require('./refaire-ce1.js').deplacementM(k === 1 ? 2 : 3, q); var m = /^« répéter (\d) fois : ([^.]*)\. » de combien/i.exec(q.dit); return m ? [String(m[1] * m[2].split('avancer').slice(1).length), q.options[q.bon].t] : F.par.sorte(q); };
