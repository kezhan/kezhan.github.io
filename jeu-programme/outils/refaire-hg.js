/* L'histoire et la géographie, refaites : les outils de refaire-sci.js, avec des faits écrits ici, à part des questions.
 * Sur une frise, on ne recopie pas la réponse : chaque chose a sa date, chaque zone a son début et sa fin.
 * REPONSES : un morceau de la question => un morceau de la bonne réponse, qu'aucune autre réponse ne contient. */
'use strict';
var S = require('./refaire-sci.js'), F = S.outils, O = global.Exos, R = module.exports = {}, etre = F.etre, paires = F.paires, suites = F.suites, reponses = F.reponses, net = F.net, nu = F.nu;
var B = function (t) { t.split('\n').forEach(function (l) { l = l.trim().split('=>'); if (l[1]) { F.boite(l[0].trim(), l[1].trim()); etre(l[1].trim(), l[2]); } }); };
// la boite => son nom ici => ce qui y entre
B(`Revient toujours => cyclique => lundi,nuit,été,midi
Une seule fois => unique => jour de ma naissance,ma première dent tombée,mon premier pas
Oui => mesure le temps => horloge,montre,calendrier,réveil
Non => sans heure => cuillère,crayon,marteau,loupe
Autrefois => jadis => bougie pour s’éclairer,puits du village,locomotive à vapeur,plume pour écrire
Aujourd’hui => récent => ampoule,robinet,téléphone,ordinateur
Continent => terre ferme => Afrique,Asie,Europe,Océanie,Amérique
Océan => eau salée => Atlantique,Pacifique,océan Indien
Trace du passé => vestige => vieille lettre,pièce romaine,ruine de château,amphore
Objet d’aujourd’hui => neuf => trottinette,tablette numérique,canette neuve
Oui, cela reste là => fixe => rue,école,rivière,pont
Non, cela bouge => mobile => chat,voiture qui passe,nuage,vélo
Fleuve => cours d’eau => Nil,Amazone,Congo,Mississippi
Montagne => relief => Alpes,Himalaya,Andes
Oui, déjà => paléolithique => feu,outil en silex,peinture de grotte,aiguille en os
Non, pas encore => après le paléolithique => pain de blé,ville,écriture,fer
Oui, à Rome => romain => aqueduc,temple,mosaïque,amphore
Non, bien plus tard => après Rome => imprimerie,locomotive,ampoule,château fort
Déjà chez les Gaulois => gaulois => tonneau en bois,maison en bois et en terre,savon,casque en métal
Venu avec Rome => apport romain => aqueduc de pierre,thermes,mosaïque,latin
Haute, sommets pointus => montagne jeune => Alpes,Pyrénées
Plus basse, arrondie => montagne ancienne => Vosges,Massif central,Massif armoricain
Le littoral => bord de mer => plage,port,phare
La montagne => altitude => sommet enneigé,chalet,piste de ski
La campagne => rural => champ de blé,ferme,pré aux vaches
Fait par la nature => naturel => falaise,montagne,rivière,mer
Fait par les gens => bâti => route,pont,digue,maisons
Les paysans => paysan => labourer le champ,couper le blé,garder les moutons
Le seigneur => seigneur => rendre la justice,percevoir les impôts,diriger la guerre
Les moines => moine => prier plusieurs fois par jour,copier des livres
Dans la ville => urbain => grand marché,cathédrale,boutiques d’artisans,écoles et l’université
Au château fort => castral => donjon,pont-levis,garde du seigneur
La cour, à Versailles => cour => grandes fêtes,jardins et les jets d’eau,lever du roi
La plupart des paysans => misère => peur de la famine,lourds impôts,travail de l’aube au soir
Seulement en Amérique => américain => tomate,cacao,dindon,pomme de terre
En Europe, en Asie ou en Afrique => ancien monde => blé,cheval,vache,riz
La noblesse et le clergé => privilégié => ne presque pas payer d’impôts,recevoir des droits des paysans,avoir les plus hautes places
Le tiers état => tiers => payer presque tous les impôts,nourrir tout le royaume,n’avoir qu’une voix sur trois
Souvent de France => cultivé ici => pomme,carotte,blé,betterave à sucre
Surtout de loin => importé => cacao,café,ananas,thé
Très grande ferme => industriel => champs à perte de vue,de grosses machines,vendre dans le monde entier
Petite ferme familiale => familial => petit champ,travail à la main,nourrir d’abord la famille
Oui, cela aide => équitable => creuser un puits,école gratuite,vacciner tous les enfants
Non, au contraire => injuste => faire payer l’eau très cher,fermer la seule école du village,réserver le médecin aux riches
Très peu => propre => marche,vélo,train électrique,tramway
Beaucoup => polluant => avion
Par choix => choisi => vacances,rendre visite à une amie,visiter un musée
Parce qu’il le faut => contraint => fuir une guerre,aller au travail chaque jour,quitter une ile que la mer recouvre
Vrai => vrai => Internet passe par des câbles,données dorment dans de gros ordinateurs,Internet consomme de l’électricité
Faux => faux => Internet est un vrai nuage,tout ce qu’on y lit est exact,tout le monde a Internet
Je peux le partager => public => mon dessin,recette,photo d’un arbre
Je le garde pour moi => privé => mon mot de passe,mon adresse,photo d’un ami sans son accord
Ce qu’on admire => mérite => Code civil,lycées,création de la Banque de France
Ce qu’on lui reproche => tort => guerres et des millions de morts,retour de l’esclavage,journaux surveillés
Oui, elle est => école de 1882 => gratuite,obligatoire de 6 à 13 ans,sans leçon de religion
Non, cela viendra => après 1882 => avec filles et garçons mélangés,obligatoire jusqu’à 16 ans,avec des ordinateurs
Atelier d’autrefois => artisan => son propre métier à tisser,choisir ses heures
Usine du 19e siècle => ouvrier => machine à vapeur,cloche qui sonne le travail,milliers d’objets pareils
Au front => combat => vivre dans les tranchées,soigner les blessés sous les tentes,attendre une lettre dans la boue
À l’arrière => civil => fabriquer des obus à l’usine,faire les moissons sans les hommes,attendre des nouvelles à la maison
Résister => résistance => cacher une famille en danger,imprimer un journal secret,guider des gens vers la frontière
Collaborer => collaboration => aider l’occupant à arrêter des gens,dénoncer ses voisins,travailler pour la propagande nazie
Des droits => droit => voter à 18 ans,même paie pour le même travail,se marier avec qui l’on aime
Du confort => confort => eau chaude au robinet,réfrigérateur,machine à laver
Région d’Europe => métropole => Bretagne,Occitanie,Normandie,Corse
Région d’outre-mer => ultramarin => Guadeloupe,Martinique,Guyane,Réunion,Mayotte
À la maison => domestique => douche,lessive,cuisine
Dans les champs => agricole => arroser le maïs,faire boire les vaches
Pour l’énergie => électrique => barrage,refroidir une centrale
Oui, elle aide => sobre => arroser le soir plutôt qu’à midi,réparer les fuites,choisir des plantes sobres
Non, elle gaspille => gaspillage => remplir sa piscine en aout,laver sa voiture chaque jour,arroser la route
Oui, dedans => membre => Allemagne,Italie,Pologne,Grèce,Irlande
Non, dehors => non membre => Suisse,Norvège,Royaume-Uni
Oui, elle le permet => permis par l’Union => voyager et travailler dans un autre pays,payer en euros dans beaucoup de pays,étudier un an ailleurs
Non, elle ne fait pas cela => hors de l’Union => remplacer les langues de chacun,avoir une seule équipe de football,supprimer les pays`);

F.ETRE[nu('la voiture à essence, seul')] = { polluant: 1 }; F.ETRE[nu('peu d’objets, faits à la main')] = { artisan: 1 };
paires(`taper dans ses mains=une seconde\n se brosser les dents=deux minutes\n un matin d’école=trois heures
le puits=le robinet\n la bougie=l’ampoule\n la lettre=le message du téléphone
la mère de mon père=ma grand-mère\n le fils de ma tante=mon cousin\n le père de mon grand-père=mon arrière-grand-père
un rectangle bleu, mince=la fenêtre\n un petit rond gris=une chaise\n un grand rectangle vert=le tableau
l’Antiquité=les premières écritures\n les Temps modernes=le voyage de Colomb, 1492\n l’Époque contemporaine=la Révolution, 1789
des os d’animaux dans un foyer=ce qu’on mangeait\n une lettre=ce qu’on se racontait\n un mur de pierre=comment on bâtissait
une bande bleue=la rivière\n une tache verte=le parc\n un trait gris=la rue
l’équateur=la ligne du milieu du globe\n le pôle Nord=le point tout en haut du globe\n un hémisphère=une moitié du globe
le Nil=l’Afrique\n l’Amazone=l’Amérique\n le Yangzi=l’Asie\n le Danube=l’Europe
l’Himalaya=l’Asie\n les Andes=l’Amérique\n les Alpes=l’Europe\n le Kilimandjaro=l’Afrique
le biface=couper et racler\n l’aiguille en os=coudre des peaux\n la lampe à graisse=voir dans la grotte
nomade=qui change souvent de lieu\n sédentaire=qui reste au même endroit\n domestiquer=élever des animaux près de soi\n un menhir=une grande pierre dressée
la pyramide=les Égyptiens\n le temple à colonnes=les Grecs\n l’aqueduc=les Romains
l’aqueduc=apporter l’eau\n les thermes=se laver, se retrouver\n l’amphithéâtre=voir des combats\n le forum=parler et décider
Lutèce=Paris\n Lugdunum=Lyon\n Massalia=Marseille\n Nemausus=Nîmes
Paris=la Seine\n Bordeaux=la Garonne\n Strasbourg=le Rhin\n Nantes=la Loire
le Rhône=la Méditerranée\n la Seine=la Manche\n le Rhin=la mer du Nord
les Pyrénées=l’Espagne\n les Alpes=l’Italie\n les Ardennes=la Belgique
le port=pêcher\n le pré=élever des vaches\n la forêt=couper du bois\n le centre-ville=aller au bureau
un vilain=un paysan libre\n un serf=un paysan attaché au domaine\n la dime=l’impôt pour l’Église\n la corvée=un travail non payé
le tisserand=fabrique le tissu\n le forgeron=travaille le fer\n le changeur=échange les pièces\n le maçon=bâtit la cathédrale
Chambord et Léonard de Vinci=François Ier\n l’édit de Nantes=Henri IV\n le château de Versailles=Louis XIV
atteindre l’Amérique, 1492=Christophe Colomb\n gagner l’Inde par la mer, 1498=Vasco de Gama\n premier tour du monde, 1519-1522=l’équipage de Magellan
un privilège=un droit réservé à quelques-uns\n un citoyen=il a des droits et des devoirs\n un cahier de doléances=il dit les plaintes
en Chine du Sud, au Japon=le riz\n au Mexique=le maïs\n en France, en Italie=le blé
un robinet chez soi=l’accès à l’eau\n un médecin tout près=l’accès à la santé\n une place en classe=l’accès à l’école
aller à l’école, à 500 m=à pied\n aller de Paris à Marseille=en train\n aller de Paris à La Réunion=en avion
le mètre=mesurer partout pareil\n le département=mieux partager le pays\n le Code civil=les mêmes lois pour tous\n le lycée=former les garçons
l’urne=le droit de voter\n le journal=la liberté de la presse\n l’école=le droit d’apprendre
une tranchée=un long fossé pour s’abriter\n l’armistice=on arrête de se battre\n l’arrière=les gens loin du combat\n un poilu=un soldat français
Charles de Gaulle=l’appel du 18 juin 1940\n le régime de Vichy=il collabore avec l’occupant\n Jean Moulin=il unit la Résistance
1945=la Sécurité sociale\n 1962=l’indépendance de l’Algérie\n 1974=le vote dès 18 ans\n 1981=la fin de la peine de mort
la commune=les écoles\n le département=les collèges\n la région=les lycées et les trains\n l’État=les lois pour tous
la Guyane=en Amérique du Sud\n la Martinique=dans la mer des Antilles\n La Réunion=dans l’océan Indien\n la Corse=dans la Méditerranée
la truite=y vivre\n l’agricultrice=arroser ses champs\n la ville=donner à boire\n le kayakiste=y naviguer`);

// les suites datées se rangent toutes seules, par leur date (voir plus bas) ; ici, celles que l'on range sans date
suites(`lundi<mardi<mercredi<jeudi<vendredi<samedi<dimanche
janvier<avril<juillet<octobre<décembre
une seconde<une minute<une heure<un jour<une semaine<un mois<une année
le feu<la bougie<l’ampoule
à pied<la charrette et son cheval<le train à vapeur<la voiture
le bébé<l’enfant<l’adulte<la personne âgée
moi<ma mère<ma grand-mère<mon arrière-grand-mère
la Préhistoire<l’Antiquité<le Moyen Âge<les Temps modernes<l’Époque contemporaine
l’an 1000<l’an 1492<l’an 1789<l’an 1900<l’an 2000
il cherche un bon endroit<il creuse doucement<il nettoie et dessine l’objet<l’objet est montré au musée
ma chambre<mon quartier<ma ville<mon pays<mon continent
la source, dans la montagne<d’autres rivières la rejoignent<elle traverse les villes<elle se jette dans la mer
tailler des cailloux<faire du feu<peindre dans les grottes<cultiver le blé
semer les grains<couper les épis<écraser les grains<cuire la galette
les premières écritures<les grandes pyramides de Gizeh<les premiers Jeux olympiques<l’Empire romain
des peuples gaulois vivent en Gaule<César fait la guerre en Gaule, −58<Vercingétorix se rend à Alésia, −52<des villes gallo-romaines s’élèvent
la plage<la plaine et ses champs<la forêt de sapins<la neige du sommet
labourer la terre, à l’automne<semer les grains<moissonner, en été<battre le blé pour sortir les grains<porter les grains au moulin
une tour de bois sur une butte<un château de pierre à grosses tours<un château à grandes fenêtres, pour le plaisir
mai : les états généraux se réunissent<20 juin : le serment du Jeu de paume<14 juillet : la prise de la Bastille<4 aout : la fin des privilèges<26 aout : la Déclaration des droits
on cueille les cabosses, en Côte d’Ivoire<les fèves sèchent au soleil<elles traversent la mer en bateau<une usine en fait du chocolat<on l’achète au magasin
elle se lève avant le jour<elle marche jusqu’au puits<elle rapporte un bidon lourd<elle arrive en retard en classe
à pied, 4 km en une heure<à vélo, 15 km en une heure<en voiture, 100 km en une heure<en TGV, 300 km en une heure<en avion, 900 km en une heure
j’envoie mon message<il part par le wifi ou l’antenne<il traverse l’océan dans un câble<il arrive sur l’écran de mon amie
on brule du charbon<l’eau bout et devient vapeur<la vapeur pousse un piston<les roues tournent
la commune<le département<la région<le pays<l’Union européenne
on pompe l’eau de la rivière<l’usine la nettoie<elle coule au robinet<la station d’épuration nettoie l’eau sale<elle retourne à la rivière`);
// un évènement => son année, sans regarder celle qu'écrit la question : le contrôle compare les deux
var AN = {}; `François Ier, roi 1515|Henri IV, roi 1589|Louis XIV, roi 1643|Louis XVI, roi 1774|Colomb arrive aux Antilles 1492|Vasco de Gama atteint 1498|un navire fait le tour du monde 1522|Cartier remonte 1535|la République est proclamée 1792|Bonaparte prend le pouvoir 1799|Napoléon devient empereur 1804|Napoléon est battu 1815|les hommes votent tous 1848|la IIIe République commence 1870|l’école devient gratuite 1881|les Églises et l’État 1905|James Watt 1769|la Rocket gagne 1829|la tour Eiffel est achevée 1889|le métro ouvre 1900|la guerre commence, aout 1914|la bataille de Verdun 1916|les États-Unis entrent 1917|l’armistice, 1918|la guerre commence, septembre 1939|la France est battue 1940|les Alliés débarquent 1944|la paix revient 1945|les femmes votent 1945|la Ve République 1958|la peine de mort 1981|on paie avec des pièces 2002|Robert Schuman 1950|six pays signent 1957|l’Union européenne prend 1992|les pièces en euros 2002`.split('|').forEach(function (x) { var i = x.lastIndexOf(' '); AN[net(x.slice(0, i))] = +x.slice(i + 1); });
var annee = function (t) { var c = Object.keys(AN).filter(function (x) { return net(t).indexOf(x) === 0; }); return c.length === 1 && net(t).indexOf(String(AN[c[0]])) >= 0 ? AN[c[0]] : undefined; };
var suite = F.par.suite;
function ordre(q) { var a = q.items.map(function (o) { return annee(o.t || o.n); }); return a.every(function (x) { return x !== undefined; }) ? [a.map(function (x, i) { return i; }).sort(function (x, y) { return a[x] - a[y]; }), q.bon] : suite(q); }

// la frise : chaque chose a son année (ou son âge), chaque zone va de… à…
var ZONE = {}, AGE = {};
`la préhistoire=-3300000,-3300|l’antiquité=-3300,476|le moyen âge=476,1492|les temps modernes=1492,1789|l’époque contemporaine=1789,2100|le paléolithique=-3300000,-10000|le néolithique=-10000,-3300|avant j.-c.=-9999,0|après j.-c.=0,2100|avant 1800=0,1800|au 19e siècle=1800,1900|au 20e siècle=1900,2000|avant 1960=0,1959|de 1960 à 1989=1959,1989|depuis 1990=1989,2100|les grands-parents=0,30|les parents=30,60|les enfants=60,90`.split('|').forEach(function (x) { x = x.split('='); ZONE[x[0]] = x[1].split(',').map(Number); });
`une grotte peinte=-17000|une pyramide d’égypte=-2560|un château fort=1200|un satellite=1957|un outil en silex=-300000|un temple grec=-440|un casque romain=50|une cathédrale gothique=1220|le château de versailles=1682|une locomotive=1829|un ordinateur=1946|suivre les rennes=-15000|la grotte peinte=-17000|vivre de chasse et de cueillette=-30000|semer du blé=-8000|élever des chèvres=-8000|bâtir un village=-7500|cuire des poteries=-6500|césar prend la gaule, −52=-52|la fondation de rome dans la légende, −753=-753|les premiers jeux olympiques, −776=-776|le vésuve recouvre pompéi, 79=79|la fin de l’empire à rome, 476=476|la montgolfière, 1783=1783|l’imprimerie de gutenberg, vers 1450=1450|la locomotive rocket, 1829=1829|l’ampoule d’edison, 1879=1879|le premier métro de paris, 1900=1900|la télévision, années 1920=1926|internet, années 1980=1983|la radio de salon=1935|la bougie et la lampe à huile=1800|la télévision=1970|la machine à laver=1968|le téléphone de poche=1998|internet=2000|ma grand-mère=1|mon grand-père=1|ma mère=31|mon oncle=35|moi=61|ma sœur=62|mon cousin=63`.split('|').forEach(function (x) { x = x.split('='); AGE[x[0]] = +x[1]; });
function frise(q) { return [q.items.map(function (o) { var a = AGE[net(o.t)], t = q.zones.map(function (z, j) { var v = ZONE[net(z.t)]; if (!v) throw new Error('zone sans dates : ' + z.t); return a > v[0] && a <= v[1] ? j : -1; }).filter(function (j) { return j >= 0; }); return t.length === 1 ? t[0] : o.t + ' : ' + t.length + ' zones'; }), q.items.map(function (o) { return o.b; })]; }

reponses(`c’est mardi. quel jour serons-nous demain => mercredi
c’est vendredi. quel jour était-ce hier => jeudi
combien de jours y a-t-il dans une semaine => 7
combien de mois y a-t-il => 12
il est midi. que montre => sur le 12
avant ton anniversaire => calendrier
sans horloge, comment savait-on => soleil
enfant il y a soixante ans => personne âgée
dans une vieille photo de classe => habillés
quand mon grand-père était enfant => pas encore nés
le petit frère de ma mère => oncle
une table ronde a la forme => rond
pour dessiner un plan, on regarde => d’en haut
tu te retournes. où est-elle => gauche
deux élèves dessinent => les deux
se lève du côté de => ^l’est
se couche du côté de => ^l’ouest
où est le soleil à ce moment-là => sud
tu regardes le nord. qu’as-tu derrière => sud
qu’y a-t-il le plus => eau
carte plate du monde trompe => ronde
quelle période a duré le plus longtemps => préhistoire
savaient-ils qu’ils vivaient au moyen âge => après
quelle année vient avant les autres => 1492
la plus proche de nous => 1969
combien d’années y a-t-il dans un siècle => ^100
une personne née en 1950 => 2000
des gens ont vécu là => mains
deux lettres racontent => compare
un film d’aujourd’hui montre un chevalier => fait par des gens
quel dessin montre le plus grand espace => france
la vraie forme de la terre => globe
de l’autre côté de la terre => fait nuit
de l’europe à l’amérique, quel océan => atlantique
le plus haut sommet du monde => everest
le plus long fleuve du monde => hésite
changeaient souvent de camp => nomades
qui a peint dans les grottes => peut-être
avec des dinosaures => disparu
au fond des grottes => certitude
qu’est-ce que cela a changé pour les gens => rester
née à un seul endroit => plusieurs
devenir paysan a-t-il rendu => pas toujours
pour quoi a-t-on d’abord écrit => comptes
« avant j.-c. » veut dire => année 1 de
qui ne votait pas => femmes
bâti les grandes pyramides => ouvriers
voie romaine => pierres
rome était un empire => empereur
les travaux les plus durs => ^souvent des esclaves
romulus et rémus => légende
« gallo-romain » veut dire => à la fois
par le livre de césar => victoire
le français vient surtout => latin
nos ancêtres les gaulois => beaucoup
le maroni => guyane
un fleuve et une rivière : quelle => dans la mer
le plus haut sommet des alpes => mont blanc
un volcan de france => fournaise
dans un désert => rare
depuis 1950, comment => étendues
la mer avance sur une plage => dunes
paysans propres et souriants => pour qui
de plus en plus de villages => défriche
bâtir une cathédrale gothique => cinquante ans
les croisades étaient => jérusalem
que disait l’édit de nantes => protestants
« roi absolu » => décider seul
un portrait montre louis xiv => puissance
colomb a « découvert » => peuples
quel nom nouveau y lit-on => america
tant d’amérindiens => maladies
olaudah equiano => vécu
quel est ce texte, peint => droits de l’homme
naissent et demeurent => 1789
tout de suite les mêmes droits à tous => ni aux femmes
combien de prisonniers => sept
mange-t-on la même chose => cela dépend
des fraises en décembre => serre
des gens ont faim => partagée
n’ont pas d’eau potable => environ une
dans un même pays, tout le monde => même ville
moins de filles que de garçons => injuste
à venise => bateau
ferme une rue aux voitures => air plus propre
un village loin de tout => ni train ni bus
combien n’utilisent pas internet => environ une
village de montagne, la page => réseau
une nouvelle étonnante => vérifier
pourquoi un câble => plus de données
« la terreur » => exécutait
bonaparte rétablit => esclavage
le suffrage est dit « universel » => pas les femmes
qui s’est battu pour cela => schœlcher
jules ferry a fait => colonies
dans une colonie, qui décidait => conquise
des enfants de ton âge travaillaient => pauvres
pourquoi la grève => salaire
quittent-ils les campagnes => travail
noël 1914 => ennemis
un monument aux morts => tués
disaient-ils toujours tout => rassurer
tuer tous les juifs => shoah
en juillet 1942 => police française
chambon-sur-lignon => malgré
écoute-t-on encore les témoins => recommence
des gens viennent d’italie => reconstruire
voté qu’en 1945 => refusé
« la ve république » => cinquième
combien y a-t-il de régions => 18
au bord d’un fleuve ou de la mer => commerce
on crée les départements => assez près
pourquoi dire qu’elle est rare => douce
où est gardée => glaces
dans de grandes réserves => débat
combien de pays forment => 27
unie dans la diversité => sans être tous pareils`);

// les planches : de haut en bas, ou de gauche à droite quand l'image se lit ainsi
var H = { classe: 'v:le tableau<le bureau du maitre<la fenêtre<les tables des élèves<la porte', rose: 'v:le nord<l’est<le sud|v:le nord<l’ouest<le sud|h:l’ouest<le nord<l’est', continents: 'h:l’Amérique<l’Afrique<l’Asie<l’Océanie|v:l’Europe<l’Afrique<l’Océanie<l’Antarctique', oceans: 'h:le Pacifique<l’Atlantique<l’océan Indien|v:l’océan Arctique<l’Atlantique<l’océan Indien<l’océan Austral',
  fleuvesfr: 'v:la Seine<le Rhin<la Loire<le Rhône<la Garonne|h:la Loire<la Garonne<la Seine<le Rhône<le Rhin', massifsfr: 'v:les Vosges<le Jura<le Massif central<les Alpes<les Pyrénées|h:les Pyrénées<le Massif central<le Jura<les Alpes<les Vosges', union: 'v:la Suède<la Pologne<l’Allemagne<la France<la Roumanie<l’Italie<l’Espagne<la Grèce|h:l’Espagne<la France<l’Allemagne<l’Italie<la Suède<la Pologne<la Grèce<la Roumanie',
  seigneurie: 'h:l’église<les champs<le moulin<le château<la forêt', chateau: 'v:le donjon<la tour<le rempart<le pont-levis<les douves' };
function planche(q) { var ou = function (m) { return q.places[q.bon[q.mots.indexOf(m)]]; }, l = H[q.planche].split('|').map(function (x) { var a = x[0] === 'h' ? 0 : 1, o = x.slice(2).split('<').filter(function (m) { return q.mots.indexOf(m) >= 0; }); return [o, o.slice().sort(function (s, t) { return ou(s)[a] - ou(t)[a]; })]; }); q.mots.forEach(function (m) { if (H[q.planche].indexOf(m) < 0) throw new Error('nom sans place : ' + m); }); return [l.map(function (x) { return x[0]; }), l.map(function (x) { return x[1]; })]; }

// régler : la date est refaite à partir de la phrase, le vent à partir de son tour, le plan par une division
var DATES = [['françois ier', 1515], ['édit de nantes', 1598], ['s’installe à versailles', 1682], ['première république', 1792], ['bonaparte prend', 1799], ['devient empereur', 1804], ['waterloo', 1815], ['année de la révolution', 1789], ['marignan', 1515], ['sur la lune', 1969]];
function regler(q) {
  var d = net(q.dit), v; if (q.scene === 'echelle') { v = /à (\d+) m .*/.exec(d); return [[+v[1] / q.vaut, +v[1] / q.vaut], q.bons]; }
  if (q.scene === 'vents') { v = O.nomsVents.filter(function (n) { return new RegExp(n + '(\\.| )').test(d); })[0]; v = { 'le nord': 0, 'l’est': 90, 'le sud': 180, 'l’ouest': 270 }[v]; v = (v + (/opposé/.test(d) ? 180 : 0)) % 360 / 45; return [[v, v], q.bons]; }
  var f = DATES.filter(function (x) { return d.indexOf(x[0]) >= 0; }), n = d.match(/\d+/g).map(Number); v = f.length ? f[0][1] : /avant j/.test(d) ? -n[0] : n[0]; return [[v, v], n.indexOf(Math.abs(v)) >= 0 ? q.bons : 'la phrase dit ' + n];
}
Object.keys(O.X).filter(function (x) { return /H$/.test(x); }).forEach(function (x) { R[x] = function (k, q) { return q.type === 'frise' ? frise(q) : q.type === 'ordre' ? ordre(q) : q.type === 'legender' ? planche(q) : q.type === 'regler' ? regler(q) : F.par.sorte(q) || ['type ' + q.type, '']; }; });
