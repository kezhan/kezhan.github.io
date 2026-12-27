// Le chemin de l'école — le carnet des panneaux : tous ouverts. On les regarde, on les cherche dehors, on joue à les reconnaître, on compare avec d'autres pays.
// Dessins : signes/*.svg, les panneaux officiels publiés sur Wikimedia Commons, réunis par @road-signs (licence MIT) ; rien n'est redessiné ici.
// Un panneau : [famille, nom, ce qu'il veut dire, ce que je fais, moi, (situation, pour le jeu)]
(function () {
'use strict';
var FAMILLES = {
  danger: ['Attention, danger !', 'Un triangle bordé de rouge, pointe en haut : ralentis et ouvre l’œil, il y a un danger un peu plus loin.'],
  priorite: ['Qui passe en premier ?', 'Leurs formes sont spéciales. On les reconnaît même de dos ou couverts de neige.'],
  interdit: ['C’est interdit', 'Un rond bordé de rouge : ce qui est dessiné n’a pas le droit de passer, ou de se faire.'],
  obligation: ['C’est obligatoire', 'Un rond bleu : il faut faire ce qui est dessiné.'],
  information: ['Bon à savoir', 'Un carré ou un rectangle bleu : il donne une information sur la rue ou la route.'],
  service: ['Qu’y a-t-il ici ?', 'Un carré blanc entouré de bleu : il montre un endroit utile.'],
  lieu: ['Où sommes-nous ?', 'Le nom du village ou de la ville. Sur la route, c’est lui qui dit où l’on arrive.']
};
var P = {
  enfants: ['danger', 'Des enfants', 'Des enfants passent souvent ici : une école, un parc.', 'Même ici, je regarde bien avant de traverser.', 'Près d’une école, quel panneau prévient les conducteurs ?'],
  passagebientot: ['danger', 'Bientôt un passage piéton', 'Un passage pour piétons arrive un peu plus loin.', 'Je traverse au passage lui-même, là où sont les bandes.'],
  feux: ['danger', 'Bientôt des feux', 'Des feux tricolores arrivent un peu plus loin.', 'En voiture, je peux guetter le feu avant tout le monde !'],
  cyclistes: ['danger', 'Des vélos', 'Des vélos peuvent arriver du côté, ou rouler sur cette route.', 'À vélo aussi, je regarde des deux côtés.'],
  cerf: ['danger', 'Des animaux sauvages', 'Des cerfs, des chevreuils ou d’autres animaux peuvent traverser.', 'Le soir, je regarde le bord de la forêt : on voit parfois des yeux briller.', 'La route entre dans une grande forêt. Quel panneau peut-on voir ?'],
  vache: ['danger', 'Des animaux de la ferme', 'Un troupeau peut traverser la route.', 'On ralentit, et on laisse passer les vaches tranquillement.', 'Une ferme est juste à côté : le troupeau va traverser. Quel panneau ?'],
  virage: ['danger', 'Un virage à droite', 'La route tourne : il faut ralentir avant.', 'Je peux deviner de quel côté on va tourner.'],
  virages: ['danger', 'Plusieurs virages', 'Un virage à droite, puis un autre à gauche.', 'Je suis la flèche du doigt : droite, puis gauche.', 'La route de montagne tourne d’un côté, puis de l’autre. Quel panneau ?'],
  bosse: ['danger', 'Une bosse', 'La route a une bosse ou un creux.', 'À vélo, je ralentis pour garder l’équilibre.'],
  etroit: ['danger', 'La route devient étroite', 'Il y a moins de place un peu plus loin.', 'À vélo, je roule l’un derrière l’autre.'],
  glissant: ['danger', 'Ça glisse', 'La route peut être glissante, surtout sous la pluie.', 'À pied comme à vélo, je ne cours pas quand c’est mouillé.', 'Il pleut, et la route glisse souvent à cet endroit. Quel panneau ?'],
  barriere: ['danger', 'Un train peut passer', 'Un passage à niveau avec des barrières arrive.', 'Barrière baissée ou feu rouge : je m’arrête, toujours. Un train ne peut pas freiner vite.', 'La route va croiser les rails du train. Quel panneau ?'],
  pierres: ['danger', 'Des pierres peuvent tomber', 'Des cailloux peuvent rouler de la montagne sur la route.', 'On ne s’arrête pas dessous.'],
  descente: ['danger', 'Une forte descente', 'La route descend fort.', 'À vélo, je freine avant, et doucement.'],
  rondpoint: ['danger', 'Un rond-point', 'Un carrefour à sens giratoire arrive : on tourne tous dans le même sens.', 'Je peux compter les sorties.'],
  vent: ['danger', 'Un vent de côté', 'Le vent peut pousser les voitures sur le côté.', 'La manche rouge et blanche montre d’où il souffle.'],
  avion: ['danger', 'Des avions bas', 'Un aéroport est tout près : un avion peut passer très bas.', 'Je lève les yeux !'],
  quai: ['danger', 'De l’eau au bout', 'La route arrive au bord d’un quai ou d’une rivière.', 'Au bord de l’eau, je donne la main.'],
  danger: ['danger', 'Un autre danger', 'Un danger qui n’a pas son propre dessin.', 'Je fais très attention, même sans savoir à quoi.'],
  stop: ['priorite', 'Stop', 'On s’arrête complètement, on regarde, puis on passe si la voie est libre.', 'Il a huit côtés. C’est le seul !', 'La voiture doit s’arrêter complètement, même si personne n’arrive. Quel panneau ?'],
  cedez: ['priorite', 'Cédez le passage', 'On laisse passer les autres. S’il n’y a personne, on peut avancer.', 'C’est un triangle, la pointe en bas.', 'On ralentit et on laisse passer les autres, mais on n’est pas obligé de s’arrêter. Quel panneau ?'],
  prioritaire: ['priorite', 'Route prioritaire', 'Ceux qui roulent sur cette route passent en premier aux carrefours.', 'Je cherche un losange jaune.'],
  finprioritaire: ['priorite', 'Fin de route prioritaire', 'La route n’est plus prioritaire.', 'Une barre noire veut souvent dire « c’est fini ».'],
  droite: ['priorite', 'Priorité à droite', 'Au prochain carrefour, on laisse passer ceux qui arrivent de la droite.', 'Je montre ma droite. C’est de là qu’ils viennent.'],
  sensinterdit: ['interdit', 'Sens interdit', 'On ne peut pas entrer dans cette rue par ici.', 'À vélo aussi, je cherche une autre rue.', 'Les voitures n’ont pas le droit d’entrer dans la rue de ce côté. Quel panneau ?'],
  tous: ['interdit', 'Aucun véhicule', 'Aucun véhicule ne peut passer, dans aucun sens.', 'À pied, je peux continuer.'],
  pietonsnon: ['interdit', 'Interdit aux piétons', 'On n’a pas le droit de marcher ici.', 'Je prends un autre chemin.', 'C’est trop dangereux de marcher ici. Quel panneau le dit ?'],
  velosnon: ['interdit', 'Interdit aux vélos', 'Les vélos n’ont pas le droit de rouler ici.', 'Je descends de mon vélo, ou je passe ailleurs.', 'Avec ton vélo, tu ne peux pas passer. Quel panneau ?'],
  cinquante: ['interdit', 'Pas plus de 50', 'Interdit de rouler à plus de 50 kilomètres à l’heure.', 'En voiture, je peux comparer avec le chiffre du compteur.', 'On ne doit pas rouler trop vite ici. Quel panneau ?'],
  doubler: ['interdit', 'Interdit de doubler', 'On reste derrière la voiture de devant.', 'La voiture rouge n’a pas le droit de passer devant la noire.'],
  stationner: ['interdit', 'Interdit de se garer', 'On ne laisse pas sa voiture ici. S’arrêter un tout petit moment est permis.', 'Une seule barre.'],
  arreter: ['interdit', 'Interdit de s’arrêter', 'Ni se garer, ni même s’arrêter un petit moment.', 'Deux barres : c’est plus sévère qu’une seule.'],
  gauchenon: ['interdit', 'Interdit de tourner à gauche', 'Au prochain carrefour, on ne tourne pas à gauche.', 'Je cherche ma main gauche : pas par là !'],
  demitour: ['interdit', 'Interdit de faire demi-tour', 'On ne revient pas en arrière ici.', 'La flèche fait demi-tour, et la barre dit non.'],
  klaxon: ['interdit', 'Interdit de klaxonner', 'Pas de coup de klaxon, sauf danger immédiat.', 'Chut ! Il y a peut-être un hôpital tout près.'],
  hauteur: ['interdit', 'Trop haut, ça ne passe pas', 'Les véhicules de plus de 3 mètres 50 ne passent pas.', 'Il annonce souvent un pont. Et le camion, il passe ?', 'Un pont est bas. Quel panneau prévient les grands camions ?'],
  fin: ['interdit', 'Fin des interdictions', 'Les interdictions annoncées juste avant sont finies.', 'Une barre noire : c’est fini.'],
  toutdroit: ['obligation', 'Tout droit', 'On est obligé de continuer tout droit.', 'Une flèche sur un rond bleu, c’est un ordre.'],
  adroite: ['obligation', 'À droite', 'On est obligé de tourner à droite.', 'Je lève ma main droite.'],
  parladroite: ['obligation', 'Passer par la droite', 'On contourne l’obstacle par la droite.', 'La flèche montre le côté où passer.'],
  pistevelo: ['obligation', 'Piste pour les vélos', 'Les vélos roulent sur cette piste.', 'À vélo, je la prends. À pied, je n’y marche pas.', 'Les vélos doivent rouler sur leur piste à eux. Quel panneau ?'],
  cheminpietons: ['obligation', 'Chemin pour les piétons', 'Ce chemin est fait pour marcher.', 'À pied, je passe par là.', 'Ici, on marche : les piétons doivent prendre ce chemin. Quel panneau ?'],
  cavaliers: ['obligation', 'Chemin pour les cavaliers', 'Ce chemin est fait pour les chevaux.', 'Près d’un cheval, je marche doucement et sans crier.'],
  chaines: ['obligation', 'Chaînes à neige', 'Il faut mettre des chaînes sur les roues pour continuer.', 'On le voit en montagne, l’hiver.', 'En montagne, il y a beaucoup de neige sur la route. Quel panneau ?'],
  voiebus: ['obligation', 'Voie des bus', 'Cette voie est gardée pour les bus.', 'Je ne marche pas dessus : les bus y roulent vite.'],
  passage: ['information', 'Passage piéton', 'Ici, on peut traverser.', 'Je m’arrête, je regarde des deux côtés, et je traverse sans courir.', 'Où peux-tu traverser ? Quel panneau te le montre ?'],
  bus: ['information', 'Arrêt de bus', 'Le bus s’arrête ici.', 'J’attends loin du bord du trottoir.', 'Tu veux prendre le bus. Quel panneau cherches-tu ?'],
  parking: ['information', 'Parking', 'Ici, on peut garer sa voiture.', 'P comme parking ! Entre les voitures, je donne la main.', 'On cherche une place pour la voiture. Quel panneau ?'],
  sensunique: ['information', 'Sens unique', 'Dans cette rue, tout le monde roule dans le même sens.', 'Je regarde quand même des deux côtés avant de traverser.'],
  impasse: ['information', 'Impasse', 'La rue est fermée au bout : on ne peut pas la traverser en voiture.', 'La barre rouge, c’est le bout de la rue.', 'La rue ne va nulle part : au bout, il y a un mur. Quel panneau ?'],
  zone30: ['information', 'Zone 30', 'Dans tout ce quartier, on roule à 30 kilomètres à l’heure au maximum.', 'Les voitures vont plus doucement. Je regarde quand même.'],
  rencontre: ['information', 'Zone de rencontre', 'Les piétons passent en premier, et tout le monde roule à 20 au maximum.', 'Je peux marcher sur la chaussée, mais je reste attentif aux autres.'],
  airepietonne: ['information', 'Rue pour les piétons', 'Cette rue est faite pour marcher.', 'Je peux marcher partout !', 'Dans cette rue, on se promène à pied. Quel panneau ?'],
  autoroute: ['information', 'Autoroute', 'L’autoroute commence. Seuls les véhicules rapides y vont.', 'Jamais à pied, jamais à vélo.', 'On part loin, sur une très grande route rapide. Quel panneau ?'],
  tunnel: ['information', 'Tunnel', 'La route passe sous la terre ou sous la montagne.', 'Je compte les secondes jusqu’à la sortie.'],
  taxi: ['information', 'Taxis', 'Les taxis attendent ici.', 'Je sais lire ce mot !'],
  secours: ['service', 'Poste de secours', 'Ici, on soigne les gens.', 'Si quelqu’un est blessé, je peux montrer ce panneau à un adulte.', 'Quelqu’un s’est blessé. Quel panneau cherches-tu ?'],
  telephone: ['service', 'Téléphone de secours', 'Un téléphone pour appeler à l’aide.', 'Le numéro d’urgence européen est le 112.'],
  toilettes: ['service', 'Toilettes', 'Il y a des toilettes ici.', 'Le plus utile en voyage !', 'En voyage, tu as une envie pressante. Quel panneau cherches-tu ?'],
  piquenique: ['service', 'Pique-nique', 'Un endroit avec des tables pour manger dehors.', 'Je ramasse mes déchets avant de repartir.', 'On a préparé des sandwichs. Où s’arrêter ?'],
  jeux: ['service', 'Jeux pour enfants', 'Il y a une aire de jeux.', 'Une bonne raison de faire une pause !', 'Où peux-tu aller te balancer ?'],
  restaurant: ['service', 'Restaurant', 'On peut manger ici.', 'Une cuillère et une fourchette croisées.'],
  camping: ['service', 'Camping', 'On peut dormir sous la tente.', 'Je cherche la petite tente.', 'Cette nuit, on dort sous la tente. Quel panneau ?'],
  vue: ['service', 'Beau point de vue', 'D’ici, on voit très loin.', 'L’œil, à gauche, regarde partout.'],
  recharge: ['service', 'Recharge électrique', 'Les voitures électriques peuvent se recharger.', 'La voiture a une prise au bout d’un fil.'],
  ville: ['lieu', 'Entrée de ville', 'On entre dans une ville ou un village. En général, on ne dépasse plus 50.', 'Je lis le nom. Ici, c’est la ville de Dreux.', 'On arrive dans une ville. Quel panneau le dit ?'],
  finville: ['lieu', 'Sortie de ville', 'On quitte la ville.', 'Le nom est barré de rouge : au revoir !']
};
var AILLEURS = [
  ['Stop', 'stop', [['us-stop', 'États-Unis'], ['cn-stop', 'Chine'], ['jp-stop', 'Japon']], 'Au Japon, c’est un triangle ! Le mot japonais est écrit au-dessus. En Chine, le caractère se lit « tíng » : s’arrêter.'],
  ['Attention, animaux', 'cerf', [['se-elan', 'Suède'], ['se-renne', 'Suède'], ['jp-animal2', 'Japon'], ['jp-animal3', 'Japon'], ['jp-animal4', 'Japon'], ['us-cerf', 'États-Unis']], 'On dessine les animaux qui vivent là : l’élan et le renne en Suède, le lapin, le singe et le tanuki au Japon.'],
  ['Des enfants', 'enfants', [['uk-enfants', 'Royaume-Uni'], ['cn-enfants', 'Chine'], ['jp-ecole', 'Japon'], ['us-ecole', 'États-Unis']], 'La forme et la couleur changent, mais partout on voit deux enfants qui marchent.'],
  ['Un passage piéton', 'passage', [['se-passage2', 'Suède'], ['jp-passage', 'Japon'], ['cn-passage', 'Chine'], ['us-pieton', 'États-Unis']], 'Les panneaux jaunes préviennent les conducteurs. Les bleus montrent l’endroit exact.'],
  ['Des travaux', '', [['de-travaux', 'Allemagne'], ['se-travaux', 'Suède'], ['jp-travaux', 'Japon'], ['us-travaux2', 'États-Unis']], 'Une personne avec une pelle : tout le monde comprend, sans savoir lire. Aux États-Unis, celui-ci est écrit : « travailleurs ».'],
  ['Pas plus de 50', 'cinquante', [['jp-vitesse', 'Japon'], ['us-vitesse', 'États-Unis']], 'Aux États-Unis, 50 se compte en miles : cela fait environ 80 kilomètres à l’heure !']
];
var FACILES = 'stop sensinterdit passage parking bus enfants ville cinquante stationner feux pistevelo rondpoint cedez toilettes jeux zone30 impasse piquenique sensunique cheminpietons secours prioritaire restaurant doubler arreter'.split(' ');
window.Panneaux = { P: P, FAMILLES: FAMILLES, AILLEURS: AILLEURS, FACILES: FACILES };
if (typeof document === 'undefined') return;

/* ───── mémoire : ce que l'on a vu dehors est à part (« -journal » ne compte pas dans le niveau) ; ce que l'on a reconnu en jouant compte ───── */
var $ = function (i) { return document.getElementById(i); }, IDS = Object.keys(P);
function lire(k, d) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' ? v : d; } catch (e) { return d; } }
function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* mémoire pleine */ } }
function liste(v) { return Array.isArray(v) ? v.filter(function (x, i) { return P[x] && v.indexOf(x) === i; }) : []; }
var J = lire('route-progres-journal', {}), vus = liste(J.vus), grille = liste(J.grille), coches = liste(J.coches), muet = J.muet === true, sus = liste(lire('route-progres-panneaux', []));
function noter() { ecrire('route-progres-journal', { vus: vus, grille: grille, coches: coches, muet: muet }); }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function esc(t) { return typo(t).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
function img(id, alt) { return '<img src="signes/' + id + '.svg" alt="' + (alt ? esc(alt) : '') + '" draggable="false">'; }
function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
function dire(t) { if (muet || !window.speechSynthesis) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; u.rate = .92; var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.voice = v.filter(function (x) { return /FR/.test(x.lang); })[0] || v[0] || null; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } }
var ctx = null;
function son(notes) { if (muet) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); notes.forEach(function (f, i) { var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + i * .09; o.type = 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(.16, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + .25); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + .3); }); } catch (e) { /* sans son */ } }

/* ───── les onglets ───── */
var ONGLETS = ['carnet', 'jeu', 'chasse', 'ailleurs'], aRedire = '', ici = '';      // ici : ce que dit l'onglet, à redire quand la fiche se referme
function parle(t) { ici = aRedire = t; dire(t); }
function joue(o) { document.body.classList.toggle('joue', o); }
function onglet(n) {
  joue(false);
  ONGLETS.forEach(function (o) { $(o).hidden = o !== n; $('o-' + o).setAttribute('aria-selected', o === n ? 'true' : 'false'); });
  if (n === 'jeu') niveaux(); if (n === 'chasse') chasse(); window.scrollTo(0, 0); if (window.speechSynthesis) speechSynthesis.cancel();
  if (n === 'carnet') parle('Touche un panneau pour le découvrir.'); if (n === 'chasse') parle(document.querySelector('#chasse .mode').textContent); if (n === 'ailleurs') parle(document.querySelector('#ailleurs .mode').textContent);
}

/* ───── le carnet ───── */
function carnet() {
  $('carnet').innerHTML = Object.keys(FAMILLES).map(function (f) {
    var l = IDS.filter(function (i) { return P[i][0] === f; });
    return '<section class="famille f-' + f + '"><h2>' + esc(FAMILLES[f][0]) + '</h2><p>' + esc(FAMILLES[f][1]) + '</p><div class="grille">' + l.map(function (i) {
      return '<button type="button" class="signe' + (vus.indexOf(i) >= 0 ? ' vu' : '') + '" data-id="' + i + '">' + img(i) + '<span>' + esc(P[i][1]) + '</span></button>'; }).join('') + '</div></section>'; }).join('');
  Array.prototype.forEach.call(document.querySelectorAll('#carnet .signe'), function (b) { b.onclick = function () { son([520]); fiche(b.dataset.id); }; });
  compte();
}
function compte() { $('compte').textContent = typo(vus.length ? vus.length + (vus.length > 1 ? ' panneaux vus dehors' : ' panneau vu dehors') : 'Touche un panneau pour le découvrir.'); }
var ouverte = '', dernierBouton = null;
function fiche(id) {
  var p = P[id], v = vus.indexOf(id) >= 0; if (!ouverte) dernierBouton = document.activeElement; ouverte = id;
  $('f-image').innerHTML = img(id); $('f-nom').textContent = typo(p[1]); $('f-sens').textContent = typo(p[2]); $('f-moi').textContent = typo(p[3]);
  $('f-vu').setAttribute('aria-pressed', v ? 'true' : 'false'); $('f-vu').textContent = v ? 'Vu dehors !' : 'Je l’ai vu dehors !';
  $('fiche').hidden = false; $('f-ferme').focus({ preventScroll: true }); aRedire = p[1] + '. ' + p[2] + ' ' + p[3]; dire(aRedire);
}
function fermer() { ouverte = ''; $('fiche').hidden = true; aRedire = ici; if (window.speechSynthesis) speechSynthesis.cancel(); if (dernierBouton && dernierBouton.isConnected) dernierBouton.focus({ preventScroll: true }); }
function voir(id, oui) { var i = vus.indexOf(id); if (oui && i < 0) vus.push(id); if (!oui && i >= 0) vus.splice(i, 1); noter(); var b = document.querySelector('#carnet .signe[data-id="' + id + '"]'); if (b) b.classList.toggle('vu', oui); compte(); }

/* ───── le jeu : quatre façons, de la forme à la situation ───── */
var FACONS = [['Les formes', 'Danger, interdit, obligatoire ? La forme le dit.'], ['Trouve le panneau', 'On te dit son nom, tu le cherches.'], ['Que veut-il dire ?', 'On te montre le panneau, tu l’expliques.'], ['En chemin', 'Une situation arrive. Quel panneau faut-il ?']];
var N = 8, partie = null;
function niveaux() {
  partie = null; joue(false);
  $('jeu').innerHTML = '<div class="facons">' + FACONS.map(function (f, i) { return '<button type="button" class="facon" data-i="' + i + '"><span class="trois">' + ['danger stop sensinterdit', 'virage parking bus', 'glissant impasse prioritaire', 'toilettes cerf chaines'][i].split(' ').map(function (x) { return img(x); }).join('') + '</span><b>' + esc(f[0]) + '</b><span>' + esc(f[1]) + '</span></button>'; }).join('') + '</div><p class="sait">' + esc(sus.length ? 'Tu as déjà reconnu ' + sus.length + ' panneau' + (sus.length > 1 ? 'x' : '') + ' sur ' + IDS.length + '.' : 'Choisis un jeu. On peut se tromper, puis recommencer.') + '</p>';
  Array.prototype.forEach.call(document.querySelectorAll('.facon'), function (b) { b.onclick = function () { son([520]); lancer(+b.dataset.i); }; });
  parle('Choisis un jeu : ' + FACONS.map(function (f) { return f[0].replace(' ?', ''); }).join(', ') + '.');
}
function lancer(f) {
  // d'abord ceux que l'on n'a pas encore reconnus, et les plus courants avant les rares
  var l = IDS.filter(function (i) { return f === 3 ? P[i][4] : f === 0 ? /^(danger|interdit|obligation|information)$/.test(P[i][0]) && i !== 'zone30' && i !== 'fin' : i !== 'finville'; });
  l = melange(l).sort(function (a, b) { return (sus.indexOf(a) >= 0) - (sus.indexOf(b) >= 0) || (f < 3 && sus.length < 25 ? (FACILES.indexOf(a) < 0) - (FACILES.indexOf(b) < 0) : 0); });
  partie = { f: f, l: melange(l.slice(0, N)), n: 0, premier: 0 }; question();
}
function autres(id, n) { var f = P[id][0], m = melange(IDS.filter(function (i) { return i !== id && P[i][0] === f && !proches(i, id); })), d = melange(IDS.filter(function (i) { return P[i][0] !== f && !proches(i, id); })); return m.slice(0, Math.ceil(n / 2)).concat(d).slice(0, n); }
var PAIRES = [['passage', 'passagebientot', 'cheminpietons', 'airepietonne', 'pietonsnon', 'rencontre'], ['cinquante', 'zone30', 'rencontre'], ['stationner', 'arreter'], ['virage', 'virages'], ['bus', 'voiebus'], ['pistevelo', 'cyclistes', 'velosnon'], ['ville', 'finville'], ['prioritaire', 'finprioritaire'], ['cerf', 'vache'], ['sensinterdit', 'tous'], ['secours', 'telephone'], ['jeux', 'piquenique', 'camping'], ['stop', 'cedez', 'droite'], ['adroite', 'parladroite'], ['toutdroit', 'sensunique']];
function proches(a, b) { return PAIRES.some(function (p) { return p.indexOf(a) >= 0 && p.indexOf(b) >= 0; }); }
function question() {
  var q = partie, id = q.l[q.n], p = P[id], f = q.f, rep, texte, haut = ''; joue(true);
  if (f === 0) { texte = 'Que te dit sa forme ?'; haut = img(id, ''); rep = ['danger', 'interdit', 'obligation', 'information'].map(function (k) { return [k === p[0], '<b>' + esc({ danger: 'Attention, danger', interdit: 'C’est interdit', obligation: 'C’est obligatoire', information: 'Bon à savoir' }[k]) + '</b>', FAMILLES[k][1]]; }); }
  if (f === 1) { texte = 'Où est ce panneau : « ' + p[1] + ' » ?'; rep = melange([id].concat(autres(id, 3))).map(function (k) { return [k === id, img(k, 'Panneau'), 'Celui-ci veut dire : ' + P[k][1].charAt(0).toLowerCase() + P[k][1].slice(1) + '.']; }); }
  if (f === 2) { texte = 'Que veut dire ce panneau ?'; haut = img(id, ''); rep = melange([id].concat(autres(id, 2))).map(function (k) { return [k === id, '<b>' + esc(P[k][2]) + '</b>', 'Non, ce serait un autre panneau. ' + FAMILLES[p[0]][1]]; }); }
  if (f === 3) { texte = p[4]; rep = melange([id].concat(autres(id, 3))).map(function (k) { return [k === id, img(k, 'Panneau'), 'Celui-ci veut dire : ' + P[k][1].charAt(0).toLowerCase() + P[k][1].slice(1) + '.']; }); }
  $('jeu').innerHTML = '<div class="points" aria-label="Question ' + (q.n + 1) + ' sur ' + q.l.length + '">' + q.l.map(function (_, i) { return '<i class="' + (i < q.n ? 'ok' : i === q.n ? 'la' : '') + '"></i>'; }).join('') + '</div><div class="carton">' + (haut ? '<div class="grand">' + haut + '</div>' : '') + '<h2>' + esc(texte) + '</h2></div><div class="reponses r' + f + '">' + rep.map(function (r) { return '<button type="button" class="rep">' + r[1] + '</button>'; }).join('') + '</div><p id="mot" role="status"></p><button type="button" id="suite" class="gros" hidden>Suivant</button>';
  // les réponses écrites se disent aussi : on peut jouer sans savoir lire
  var ecrites = f === 0 || f === 2 ? ' ' + rep.map(function (r, i) { return (i && i === rep.length - 1 ? 'Ou : ' : '') + r[1].replace(/<[^>]+>/g, '').replace(/&lt;/g, '<').replace(/&amp;/g, '&').replace(/[.\s]*$/, '.'); }).join(' ') : '';
  parle(texte + ecrites); var faute = false, fini = false;
  Array.prototype.forEach.call(document.querySelectorAll('.rep'), function (b, i) {
    b.dataset.ok = rep[i][0] ? 1 : 0;
    b.onclick = function () {
      if (fini) return;
      if (!rep[i][0]) { faute = true; b.classList.add('non'); b.disabled = true; son([330, 262]); $('mot').textContent = typo(rep[i][2]); dire(rep[i][2]); return; }
      fini = true; b.classList.add('oui'); son([523, 659, 784]); var t = f === 0 ? p[1] + '. ' + p[2] : p[2] + ' ' + p[3]; $('mot').textContent = typo(t); $('mot').className = 'bien'; parle(t + (q.n + 1 < q.l.length ? ' Touche « Suivant ».' : ' Touche « Terminer ».'));
      if (!faute) { q.premier++; if (f > 0 && sus.indexOf(id) < 0) { sus.push(id); ecrire('route-progres-panneaux', sus); } }
      $('suite').hidden = false; $('suite').focus({ preventScroll: true }); $('suite').scrollIntoView({ block: 'nearest' });
    };
  });
  $('suite').textContent = q.n + 1 < q.l.length ? 'Suivant' : 'Terminer'; $('suite').onclick = function () { son([520]); q.n++; if (q.n < q.l.length) question(); else bilan(); };
  window.scrollTo(0, 0);
}
function bilan() {
  var q = partie, JR = window.Joueurs; try { if (JR && JR.actif && JR.actif() && JR.resultat) JR.resultat(q.premier >= q.l.length - 2); } catch (e) { /* sans joueur */ }
  son([523, 659, 784, 1047]);
  $('jeu').innerHTML = '<div class="carton fin"><h2>' + esc(q.premier >= 6 ? 'Quel œil !' : 'Tu en connais déjà plus qu’avant !') + '</h2><div class="rangee">' + q.l.map(function (i) { return img(i, P[i][1]); }).join('') + '</div><p>' + esc('Regarde-les encore une fois. Lequel verras-tu en premier dehors ?') + '</p><div class="choix"><button type="button" class="gros" id="encore">Encore</button><button type="button" class="gros clair" id="autre">Un autre jeu</button></div></div>';
  $('encore').onclick = function () { lancer(q.f); }; $('autre').onclick = niveaux; parle('Bravo ! Lequel verras-tu en premier dehors ? Touche « Encore », ou « Un autre jeu ».');
}

/* ───── la chasse : neuf panneaux à trouver en promenade ou en voiture, sans Internet et sans rien écrire ───── */
function nouvelle() { var l = melange(FACILES).sort(function (a, b) { return (vus.indexOf(a) >= 0) - (vus.indexOf(b) >= 0); }); grille = melange(l.slice(0, 9)); coches = []; noter(); }
function chasse() {
  if (grille.length !== 9) nouvelle();
  var fini = coches.length === 9;
  $('chasse').innerHTML = '<p class="mode">' + esc(fini ? 'Les neuf sont trouvés ! Prêt pour une autre chasse ?' : 'En promenade ou en voiture, cherche ces neuf panneaux. Tu en vois un ? Touche-le !') + '</p><div class="neuf">' + grille.map(function (i) { return '<button type="button" class="case' + (coches.indexOf(i) >= 0 ? ' trouve' : '') + '" data-id="' + i + '" aria-pressed="' + (coches.indexOf(i) >= 0) + '">' + img(i) + '<span>' + esc(P[i][1]) + '</span></button>'; }).join('') + '</div><button type="button" id="autreGrille" class="gros' + (fini ? '' : ' clair') + '">' + (fini ? 'Une nouvelle chasse' : 'Changer les panneaux') + '</button>';
  Array.prototype.forEach.call(document.querySelectorAll('.case'), function (b) { b.onclick = function () {
    var i = b.dataset.id, k = coches.indexOf(i); if (k < 0) { coches.push(i); voir(i, true); son(coches.length === 9 ? [523, 659, 784, 1047] : [523, 784]); dire(P[i][1] + ' ! ' + P[i][2]); } else { coches.splice(k, 1); son([330]); } noter(); chasse(); }; });
  $('autreGrille').onclick = function () { son([520]); nouvelle(); chasse(); };
}

/* ───── ailleurs ───── */
function ailleurs() {
  $('ailleurs').innerHTML = '<p class="mode">' + esc('Beaucoup de pays se sont mis d’accord sur leurs panneaux dans la ville de Vienne, en 1968. D’autres ont gardé les leurs. Compare !') + '</p>' + AILLEURS.map(function (a) {
    return '<section class="famille"><h2>' + esc(a[0]) + '</h2><div class="pays">' + (a[1] ? [[a[1], 'France']] : []).concat(a[2]).map(function (x) { return '<figure>' + img(x[0], a[0] + ', ' + x[1]) + '<figcaption>' + esc(x[1]) + '</figcaption></figure>'; }).join('') + '</div><p>' + esc(a[3]) + '</p></section>'; }).join('');
}

ONGLETS.forEach(function (o) { $('o-' + o).onclick = function () { son([520]); onglet(o); }; });
$('f-ferme').onclick = fermer; $('fiche').onclick = function (e) { if (e.target === $('fiche')) fermer(); };
$('f-vu').onclick = function () { var oui = vus.indexOf(ouverte) < 0; voir(ouverte, oui); son(oui ? [523, 784] : [330]); $('f-vu').setAttribute('aria-pressed', oui); $('f-vu').textContent = oui ? 'Vu dehors !' : 'Je l’ai vu dehors !'; };
function voisin(d) { var l = Object.keys(FAMILLES).reduce(function (r, f) { return r.concat(IDS.filter(function (i) { return P[i][0] === f; })); }, []); son([520]); fiche(l[(l.indexOf(ouverte) + d + l.length) % l.length]); }
$('f-avant').onclick = function () { voisin(-1); }; $('f-apres').onclick = function () { voisin(1); }; $('f-dire').onclick = function () { if (muet) basculer(); dire(aRedire); };
function basculer() { muet = !muet; noter(); $('son').setAttribute('aria-pressed', muet); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); if (muet && window.speechSynthesis) speechSynthesis.cancel(); }
$('dis').onclick = function () { if (muet) basculer(); dire(aRedire); }; $('son').onclick = basculer; $('son').setAttribute('aria-pressed', muet);
document.addEventListener('keydown', function (e) { if (!ouverte) return; if (e.key === 'Escape') fermer(); if (e.key === 'ArrowRight') voisin(1); if (e.key === 'ArrowLeft') voisin(-1); });
window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
carnet(); ailleurs(); onglet('carnet');
})();
