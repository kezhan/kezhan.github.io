/* The words of the driving school. The instructor is Agathe, of « Le chemin de l'école » (jeu-route): same person, same drawing. Rules checked in outils-jeux/sources.md, « Les voitures en libre-service ».
 * LECONS: q and c a bet made before driving (never marked right or wrong: we go and see), va what to do, pq why, felt first and said after. signe: a drawing of jeu-route/dessins.js. */
export const VOITURES = {
  ecole: { nom: 'La voiture-école', dit: 'Gratuite, toujours. Et moi, j’ai aussi une pédale de frein.' },
  petite: { nom: 'La petite', dit: 'Légère et courte : elle tourne presque sur place.' },
  electrique: { nom: 'L’électrique', dit: 'Elle démarre fort et sans bruit. Quand on n’appuie plus, elle freine toute seule et recharge sa batterie.' },
  camionnette: { nom: 'La camionnette', dit: 'Chargée et lourde : lente à lancer, et il lui faut plus de place pour s’arrêter.' },
  velo: { nom: 'Le vélo', dit: 'Pas de moteur : c’est toi, le moteur. Le clignotant, c’est ton bras tendu.' }
};
export const LECONS = [
  { id: 'arret', nom: 'Freiner', signe: 'dangerEnfants', q: 'Une voiture va deux fois plus vite. Pour freiner, il lui faut…', c: ['La même longueur', 'Deux fois plus long', 'Quatre fois plus long'], va: 'Rue fermée, rien que pour nous. Avance ! Quand un ballon roule sur la route, freine.', pq: '' },
  { id: 'feu', nom: 'Le feu', signe: 'dangerFeux', q: 'Le feu passe à l’orange, et je suis encore loin. Que fait-on ?', c: ['On accélère', 'On s’arrête', 'On klaxonne'], va: 'Avance vers le feu. Et regarde-le mieux que ton goûter.', pq: 'Au feu orange, on s’arrête, sauf si l’on est trop près pour le faire sans danger. L’orange laisse le temps de vider le carrefour avant que les autres arrivent.' },
  { id: 'zebre', nom: 'Le passage piéton', signe: 'passage', q: 'Quelqu’un attend au bord du passage. Qui passe en premier ?', c: ['La voiture', 'La personne', 'Le plus pressé'], va: 'Avance doucement : quelqu’un veut peut-être traverser.', pq: 'La personne à pied passe d’abord, même si elle montre seulement qu’elle veut traverser. Elle n’a ni carrosserie ni ceinture : c’est au plus lourd de faire attention.' },
  { id: 'stop', nom: 'Le stop', signe: 'stop', q: 'Au stop, je ne vois personne. Je…', c: ['Ralentis un peu', 'M’arrête quand même', 'Passe vite'], va: 'Arrête-toi juste avant la ligne blanche, compte jusqu’à deux, et regarde.', pq: 'Au stop, les roues s’arrêtent vraiment, toujours. On le pose là où l’on voit mal : en roulant, on croit que la rue est vide, et l’on se trompe.' },
  { id: 'cedez', nom: 'Cédez le passage', signe: 'cedez', q: 'Ce triangle a la pointe en bas. Il dit…', c: ['De laisser passer', 'De s’arrêter toujours', 'De passer en premier'], va: 'Ralentis. S’il vient quelqu’un, il passe avant toi. Sinon, continue.', pq: 'Je laisse passer ceux de l’autre rue, mais je ne m’arrête que s’il y a quelqu’un. C’est le seul panneau pointe en bas : on le reconnaît même couvert de neige, même de dos.' },
  { id: 'droite', nom: 'La priorité à droite', signe: '', q: 'Un carrefour sans panneau ni feu. Qui passe en premier ?', c: ['Celui qui vient de droite', 'Celui qui vient de gauche', 'Le plus rapide'], va: 'Pas de panneau, pas de feu. Alors regarde à droite.', pq: 'Sans panneau, celui qui vient de ma droite passe avant moi. Une règle pour tous, et plus personne ne discute au milieu du carrefour.' },
  { id: 'trente', nom: 'L’école et le 30', signe: 'trente', q: 'Devant une école, on roule à 30. Pourquoi ?', c: ['Pour lire les affiches', 'Pour pouvoir s’arrêter', 'Pour économiser les roues'], va: 'Une école arrive : passe sous 30 avant le panneau, et garde cette allure.', pq: 'À 50, pendant la seconde où l’on se dit « oh ! », la voiture a déjà fait 14 mètres sans freiner. À 30, elle s’arrête en tout sur ce qu’il faut à l’autre pour commencer.' },
  { id: 'sens', nom: 'Le sens interdit', signe: 'sensInterdit', q: 'Rond rouge, barre blanche. Que dit ce panneau ?', c: ['Rue interdite par ce côté', 'Stationnement interdit', 'Route glissante'], va: 'Ce rond rouge ferme une rue. Prends l’autre, et clignote avant de tourner.', pq: 'Par l’autre bout, on a le droit d’entrer : les voitures arrivent donc en face. Et le clignotant ? Il parle aux autres. Personne ne lit dans tes pensées, sauf peut-être ton chat.' },
  { id: 'velo', nom: 'Doubler un vélo', signe: 'dangerVelos', q: '', c: [], va: 'Un vélo devant. Double-le de loin, avec le clignotant de gauche, ou reste derrière : c’est bien aussi.', pq: '' },
  { id: 'distance', nom: 'Garder ses distances', signe: 'dangerAutre', q: 'Quelle distance garder derrière une voiture ?', c: ['Une longueur de bras', 'Le chemin fait en 2 secondes', 'Dix mètres, toujours'], va: 'Suis la voiture bleue sans la coller : garde deux secondes. Elle freinera peut-être.', pq: 'Deux secondes : une pour comprendre, une pour réagir. Plus on va vite, plus ces deux secondes font de mètres. Choisis un arbre, et compte quand la voiture de devant le passe.' }
];
// Luxembourg and France differ here: in town, 1.5 m or 1 m
export const VELO = {
  fr: { q: 'En France, en ville, quelle place laisser au vélo que l’on double ?', c: ['50 centimètres', '1 mètre au moins', 'Ce qui reste'], pq: 'En France, au moins 1 mètre en ville, et 1 mètre 50 hors de la ville. Au Luxembourg, c’est 1 mètre 50 partout. Un vélo évite les trous : il lui faut de la place pour bouger.' },
  lu: { q: 'Au Luxembourg, quelle place laisser au vélo que l’on double ?', c: ['50 centimètres', '1 mètre', '1 mètre 50 au moins'], pq: 'Au Luxembourg, au moins 1 mètre 50, en ville comme ailleurs. En France, c’est 1 mètre en ville. Un vélo évite les trous : il lui faut de la place pour bouger.' },
  gb: { q: 'Au Royaume-Uni, en ville, quelle place laisser au vélo que l’on double ?', c: ['50 centimètres', '1 mètre', '1 mètre 50 au moins'], pq: 'Au Royaume-Uni, le code demande au moins 1 mètre 50 quand on roule à moins de 30 miles à l’heure, et plus encore quand on va plus vite. Un vélo évite les trous : il lui faut de la place pour bouger.' }
};
/* Where one drives on the left (ticket GR71). The side itself is asked to cote.js ; here are only the words that change with it.
 * A_GAUCHE: said in any city of the left side. ICI[iso]: what the country's own code says, read in its text (outils-jeux/sources.md, « Rouler à gauche »). A country with a VELO line has its own questions (pays) ; the others are asked the French ones. */
export const A_GAUCHE = {
  route: 'En route ! Ici, on roule à gauche. La voiture garde la limite pour toi.',
  fautes: { gauche: 'Ici, on roule à gauche. À droite, on rencontre des gens, et de face.' },
  dits: { cycliste: 'Pour doubler : bien à droite, ou patience derrière.' }, motifs: { gauche: 'Conduite à droite' },
  lecons: { velo: { va: 'Un vélo devant. Double-le de loin, avec le clignotant de droite, ou reste derrière : c’est bien aussi.' } }
};
export const ICI = {
  gb: { titre: 'Au Royaume-Uni',
    lecons: { droite: { nom: 'Le carrefour sans marque', q: 'À Londres, un carrefour sans panneau, sans feu, sans ligne. Qui passe en premier ?', c: ['Celui qui vient de droite', 'Celui qui vient de gauche', 'Personne n’a la priorité'], va: 'Pas de panneau, pas de feu, pas de ligne. Ici, personne n’a la priorité : ralentis, et regarde des deux côtés.', pq: 'Le code britannique prévient : à un carrefour sans marque, personne n’a la priorité. Chacun ralentit, regarde, et laisse passer celui qui arrive. En France, la règle est autre : celui qui vient de droite passe d’abord.' } },
    fautes: { droite: 'Pédale ! Une voiture arrivait. Sans marque, personne n’a la priorité : on regarde, et on la laisse passer.' } },
  // Japan: only what was found in sources (sources.md, « Curiopolis : Tokyo ») ; the rule of the junction without marks was not found, so the lesson only says to slow down and look
  jp: { titre: 'Au Japon',
    lecons: { droite: { nom: 'Le carrefour sans marque', q: 'À Tokyo, un carrefour sans panneau ni feu. Que fais-tu ?', c: ['Je passe vite, avant les autres', 'Je ralentis et je regarde des deux côtés', 'Je klaxonne'], va: 'Pas de panneau, pas de feu. Ralentis, regarde des deux côtés, et laisse passer la voiture qui arrive.', pq: 'Chaque pays a sa règle pour les carrefours sans marque : celle de la France, « celui qui vient de droite passe », est une règle française. Ce qui est vrai partout : on ralentit, on regarde des deux côtés, et les piétons passent d’abord.' } },
    fautes: { droite: 'Pédale ! Une voiture arrivait. À un carrefour sans marque, on ralentit, on regarde, et on la laisse passer.' } }
};
// the lessons, the mistakes and the words on the way, as they are said in a city: gauche (cote.js), iso of the country
export function mots(gauche, iso) {
  const g = gauche ? A_GAUCHE : {}, p = ICI[iso] || {}, plus = k => Object.assign({}, g[k], p[k]);
  return { LECONS: LECONS.map(l => Object.assign({}, l, (g.lecons || {})[l.id], (p.lecons || {})[l.id])), FAUTES: Object.assign({}, FAUTES, plus('fautes')), DITS: Object.assign({}, DITS, plus('dits')), MOTIFS: Object.assign({}, MOTIFS, plus('motifs')), route: g.route || 'En route ! Roule à droite. La voiture garde la limite pour toi.', titre: p.titre || '' };
}
// a mistake never hurts anybody: the instructor has her own brake pedal
export const FAUTES = {
  feu: 'Pédale ! J’ai freiné pour nous deux. Le feu n’était pas vert, et il n’est pas daltonien.',
  zebre: 'Pédale ! J’ai freiné. La personne traverse, elle te fait même coucou. On lui laisse finir sa promenade.',
  stop: 'Pédale ! Au stop, les roues s’arrêtent vraiment. Presque arrêté, c’est comme presque réveillé : cela ne compte pas.',
  coupe: 'Pédale ! Tu t’es bien arrêté, mais une voiture arrivait. On regarde, puis on part.',
  cedez: 'Pédale ! Quelqu’un arrivait par l’autre rue. La pointe en bas, c’est : après toi, je t’en prie.',
  droite: 'Pédale ! Une voiture venait de la droite. Ta droite, c’est la main… Vérifie, moi aussi je me trompe.',
  trente: 'Doucement ! C’est la rue de l’école. J’ai freiné, et ma tisane est restée dans la tasse.',
  sens: 'Pédale ! C’est un sens interdit. En face, ils ont tous le droit d’être là. Nous, non.',
  clignotant: 'Tu as tourné sans prévenir. Derrière, quelqu’un cherche encore ce que tu voulais faire.',
  distance: 'Trop près ! À cette distance, je peux lire l’étiquette de son chapeau. J’ai freiné.',
  velo: 'Trop près du vélo ! J’ai freiné. Il lui faut de la place : il évite les trous, lui.',
  perdu: 'Nous voilà ailleurs ! Belle promenade. La leçon, elle, est restée là-bas.',
  vite: 'Trop vite ! La limite, ce n’est pas un record à battre.',
  gauche: 'Ici, on roule à droite. À gauche, on rencontre des gens, et de face.',
  trottoir: 'Le trottoir est aux piétons. Ils y tiennent beaucoup.'
};
// in the open city: nobody brakes for you
export const RUE = {
  feu: 'Le feu était rouge ! Ceux de l’autre rue avaient le vert : ils ne t’attendaient pas.', stop: 'Au stop, les roues s’arrêtent vraiment. Tu es passé sans t’arrêter.', cedez: 'Quelqu’un arrivait. La pointe en bas, c’est : après toi, je t’en prie.', sens: 'C’est un sens interdit. En face, ils ont tous le droit d’être là. Toi, non.',
  dit: { stop: 'Un stop : on s’arrête vraiment, on regarde, puis on part.', cedez: 'Cédez le passage : ralentis, et regarde qui arrive.' }
};
export const MOTIFS = { feu: 'Un feu rouge brûlé', stop: 'Un stop pas respecté', cedez: 'Une priorité oubliée', sens: 'Un sens interdit', vite: 'Trop vite en voiture', gauche: 'Conduite à gauche', trottoir: 'Une voiture sur le trottoir', pieton: 'Traversé au bonhomme rouge' };
export const ZONE = {
  q: 'Tu veux conduire pour de vrai ? Avec le code, un feu rouge oublié coûte un point. La première fois, je préviens seulement.',
  partout: ['Partout', 'Le code compte dans toute la ville.', 'Le code compte partout. Regarde bien les feux !'], quartiers: ['Dans certains quartiers', 'Il compte seulement près des grands P bleus.', 'Le code compte près des grands P bleus. Ailleurs, on roule librement.'], jamais: ['Nulle part', 'On roule librement. Aucun point perdu.', 'Conduite libre : aucun point perdu. Les autres voitures, elles, s’arrêtent au rouge.'],
  entre: 'Ici, le code compte.', sort: 'Ici, conduite libre.', averti: 'La première fois, je préviens seulement.', carnet: 'Une erreur de plus au carnet. 150 mètres bien conduits l’effacent.', point: 'Un point de moins.',
  vrai: 'Vrais, d’après la carte : les carrefours à feux, les sens uniques et les limites de vitesse. La carte connaît très peu de stops et de cédez-le-passage : nous en avons ajouté.'
};
// said on the way
export const DITS = {
  orange: 'Orange : on s’arrête.', rouge: 'Rouge. On attend à la ligne.', vert: 'Vert ! On regarde, et on y va.', avance: 'Avance encore un peu, jusqu’à la ligne blanche.', pieton: 'Quelqu’un traverse : laisse passer.', libre: 'La voie est libre. On y va !', regarde: 'Bien arrêté. Quelqu’un vient ? Attends qu’il passe.', vient: 'Quelqu’un arrive : à lui de passer.', ralentis: 'École : descends sous 30.',
  clignoteG: 'Clignotant à gauche !', clignoteD: 'Clignotant à droite !', recule: 'Trop près : lâche un peu.', freine: 'Elle freine ! Fais pareil.', cycliste: 'Pour doubler : bien à gauche, ou patience derrière.', bienDouble: 'Bien passé, de loin. Le vélo te remercie.'
};
export const VRAI = ['Pour de vrai : au prochain trajet, nomme les panneaux que tu vois.', 'Pour de vrai : au feu, avec un grand, c’est toi qui dis « vert ! ».', 'Pour de vrai : en voiture, compte deux secondes derrière celle de devant.', 'Pour de vrai : cherche dans ta rue un panneau rond, un triangle et un carré.'];
export const JEU = 'C’est un jeu, pas l’examen, et un enfant ne conduit pas de vraie voiture. Les rues sont vraies ; des panneaux ont été posés pour la leçon.';

/* Questions as in the theory test: one or several right answers (ok). pays: only there, when the rule differs or was checked there only. src: where it was checked. */
export const QUESTIONS_CODE = [
  { i: 'stop', p: 'stop', q: 'Stop. Personne en vue, et il est tard.', c: ['Je ralentis et je passe', 'Je m’arrête, puis je passe si c’est libre', 'Je fais un appel de phares et je passe'], ok: [1], r: 'L’arrêt est obligatoire, même seul au monde. Puis on cède le passage.', src: 'R415-6' },
  { i: 'intention', p: 'passage', q: 'Une personne, au bord du passage, montre qu’elle veut traverser.', c: ['Je la laisse passer, quitte à m’arrêter', 'Je klaxonne pour la prévenir', 'Elle attend : elle n’est pas encore engagée'], ok: [0], r: 'Montrer son intention suffit, en France comme au Luxembourg.', src: 'R415-11 ; Code de la route (LU)' },
  { i: 'droite', q: 'Un carrefour sans panneau, sans feu, sans marque. Une voiture vient de la droite.', c: ['Elle passe avant moi', 'Je passe : je roule tout droit', 'Le premier arrivé passe'], ok: [0], r: 'Priorité à droite, sauf indication contraire. Aller tout droit ne donne aucun droit.', src: 'R415-5 ; Code de la route (LU), art. 136' },
  { i: 'carre', q: 'Je passe de 50 à 100 km/h. Ma distance de freinage est multipliée par…', c: ['2', '3', '4'], ok: [2], r: 'Par 4 : le freinage suit le carré de la vitesse. La distance de réaction, elle, double seulement.', src: 'Légifrance, LEGIARTI000026953445' },
  { i: 'reaction', q: 'À 50 km/h, combien de mètres fait-on en une seconde, avant même de freiner ?', c: ['Environ 5', 'Environ 14', 'Environ 50'], ok: [1], r: '50 000 mètres en 3 600 secondes : 13,9 mètres. Une seconde, c’est à peu près le temps de réagir.', src: 'calcul ; Sécurité routière' },
  { i: 'deux', q: 'Je suis une voiture. La bonne distance, c’est au moins…', c: ['Deux longueurs de voiture', 'Le chemin parcouru en 2 secondes', '10 mètres'], ok: [1], r: 'Deux secondes : la distance grandit toute seule avec la vitesse.', src: 'R412-12 ; securite-routiere.lu' },
  { i: 'cyclefr', pays: 'fr', p: 'dangerVelos', q: 'En ville, je double un cycliste. Je lui laisse au moins…', c: ['50 centimètres', '1 mètre', '1 mètre 50'], ok: [1], r: 'En France, 1 mètre en ville et 1 mètre 50 hors agglomération. Au Luxembourg, 1 mètre 50 partout.', src: 'R414-4' },
  { i: 'cyclelu', pays: 'lu', p: 'dangerVelos', q: 'En ville, je double un cycliste. Je lui laisse au moins…', c: ['1 mètre', '1 mètre 50', 'La largeur d’une portière'], ok: [1], r: 'Au Luxembourg, 1 mètre 50, en ville comme ailleurs. En France, 1 mètre suffit en ville. Pas la place ? On ne double pas.', src: 'Code de la route (LU), art. 125 ; police.public.lu' },
  { i: 'routefr', pays: 'fr', q: 'Hors agglomération, route à double sens sans séparateur, aucun panneau. La limite est de…', c: ['70 km/h', '80 km/h', '90 km/h'], ok: [1], r: 'En France, 80, sauf panneau contraire. Au Luxembourg, 90. On change de pays, on change de chiffre.', src: 'service-public.gouv.fr, F19460' },
  { i: 'routelu', pays: 'lu', q: 'Hors agglomération, aucun panneau. La limite pour une voiture est de…', c: ['70 km/h', '80 km/h', '90 km/h'], ok: [2], r: 'Au Luxembourg, 90. En France, 80 sur une route à double sens. On change de pays, on change de chiffre.', src: 'police.public.lu, vitesse' },
  { i: 'pluie', q: 'Autoroute limitée à 130, et il pleut. La limite devient…', c: ['130 km/h', '110 km/h', '90 km/h'], ok: [1], r: '110, en France comme au Luxembourg. L’eau entre le pneu et la route ne tient pas la voiture.', src: 'service-public.gouv.fr, F19460 ; police.public.lu, vitesse' },
  { i: 'mouille', q: 'Il pleut. Qu’est-ce qui change ?', c: ['Je freine plus long', 'Je réagis plus vite', 'Je vois moins bien'], ok: [0, 2], r: 'Plus long, et moins bien vu. Le temps de réaction, lui, ne raccourcit jamais : la pluie n’a rien d’un café.', src: 'service-public.gouv.fr, F19460' },
  { i: 'pietonfr', pays: 'fr', p: 'passage', q: 'À pied, je dois prendre le passage piéton s’il est à moins de…', c: ['30 mètres', '50 mètres', '100 mètres'], ok: [1], r: 'En France, 50 mètres. Au Luxembourg, 30 mètres.', src: 'R412-37' },
  { i: 'bonhomme', q: 'À pied, le bonhomme devient rouge alors que je suis au milieu du passage.', c: ['Je finis de traverser, sans courir', 'Je m’arrête au milieu', 'Je fais demi-tour en courant'], ok: [0], r: 'Celui qui est déjà engagé finit de traverser. Les voitures attendent leur feu vert, puis qu’il ait fini.', src: 'R412-38, R415-11' },
  { i: 'deuxverts', q: 'Mon bonhomme est vert. Une voiture tourne dans ma rue. Que fais-je ?', c: ['Je vérifie qu’elle s’arrête', 'Je ferme les yeux et j’avance', 'Je cours devant elle'], ok: [0], r: 'Celui qui tourne doit te laisser passer. Mais il peut ne pas t’avoir vu : on regarde toujours avant d’avancer.', src: 'R412-38, R415-11' },
  { i: 'pietonlu', pays: 'lu', p: 'passage', q: 'À pied, je dois prendre le passage piéton s’il est à moins de…', c: ['30 mètres', '50 mètres', '100 mètres'], ok: [0], r: 'Au Luxembourg, 30 mètres. En France, 50 mètres.', src: 'Code de la route (LU), art. 162' },
  { i: 'orange', pays: 'fr', q: 'Le feu passe à l’orange. Je peux encore m’arrêter sans danger.', c: ['Je m’arrête', 'J’accélère pour passer', 'Je passe : ce n’est pas rouge'], ok: [0], r: 'L’orange veut dire : arrêt. On ne passe que si l’on ne peut plus s’arrêter sans danger.', src: 'R412-31' },
  { i: 'siegefr', pays: 'fr', q: 'Qui voyage dans un siège adapté à sa taille et à son poids ?', c: ['Les moins de 3 ans', 'Les moins de 10 ans', 'Ceux qui le demandent'], ok: [1], r: 'En France, jusqu’à 10 ans. Au Luxembourg, on regarde la taille : moins de 1 mètre 50, de 3 à 17 ans.', src: 'Sécurité routière, guide du bon conducteur' },
  { i: 'siegelu', pays: 'lu', q: 'Entre 3 et 17 ans, qui a besoin d’un siège ou d’un rehausseur adapté ?', c: ['Ceux qui mesurent moins de 1 mètre 50', 'Les moins de 5 ans', 'Personne : la ceinture suffit'], ok: [0], r: 'Au Luxembourg, on regarde la taille : moins de 1 mètre 50. En France, l’âge : jusqu’à 10 ans.', src: 'Code de la route (LU), version du 19 juin 2023' },
  { i: 'telephone', q: 'Le téléphone, au volant.', c: ['En main, si la rue est vide', 'En main, seulement pour regarder l’heure', 'Jamais en main'], ok: [2], r: 'Jamais tenu en main en conduisant. À 50 km/h, lire un message pendant 3 secondes, c’est 42 mètres les yeux fermés.', src: 'Sécurité routière (FR) ; securite-routiere.lu' },
  { i: 'alcool', q: 'Pour la plupart des conducteurs, conduire est interdit à partir de…', c: ['0,5 gramme d’alcool par litre de sang', '1 gramme', '1,5 gramme'], ok: [0], r: '0,5 en France et au Luxembourg, moins encore avec un permis tout neuf en France. Le plus simple à calculer reste zéro.', src: 'service-public.gouv.fr, F36485 ; Code de la route (LU)' },
  { i: 'interdit', p: 'sensInterdit', q: 'Ce panneau m’interdit…', c: ['D’entrer dans la rue par ici', 'De m’arrêter', 'De tourner'], ok: [0], r: 'Sens interdit : par l’autre bout, on entre. Donc on arrive en face.', src: 'jeu-route, panneaux' },
  { i: 'ecole', p: 'dangerEnfants', q: 'Après ce panneau, je m’attends à voir…', c: ['Un ballon qui roule', 'Un enfant qui court derrière', 'Une autoroute'], ok: [0, 1], r: 'Derrière un ballon, il y a presque toujours quelqu’un. On freine pour le ballon.', src: 'jeu-route, panneaux' },
  { i: 'cotegb', pays: 'gb', q: 'Au Royaume-Uni, de quel côté de la route roule-t-on ?', c: ['À gauche', 'À droite', 'Au milieu'], ok: [0], r: 'À gauche. Le volant est donc à droite, et sur une rue à double sens, la première voiture qui arrive vient de la droite.', src: 'Highway Code, règle 160' },
  { i: 'regardgb', pays: 'gb', p: 'passage', q: 'À Londres, je traverse à pied une rue à double sens. La voiture la plus proche de moi arrive…', c: ['De ma droite', 'De ma gauche', 'De derrière'], ok: [0], r: 'De la droite : les voitures roulent à gauche. Le code des piétons dit pourtant de regarder tout autour, et d’écouter : une rue à sens unique ou une voie de bus peut surprendre.', src: 'Highway Code, règle 7' },
  { i: 'marquegb', pays: 'gb', q: 'Au Royaume-Uni, un carrefour sans panneau, sans feu, sans ligne.', c: ['Personne n’a la priorité', 'Celui qui vient de droite passe', 'Le plus gros passe'], ok: [0], r: 'Personne n’a la priorité : le code le dit mot pour mot. On ralentit et on regarde. En France, celui qui vient de droite passerait d’abord.', src: 'Highway Code, règle 146' },
  { i: 'cyclegb', pays: 'gb', p: 'dangerVelos', q: 'Au Royaume-Uni, en ville, je double un cycliste. Je lui laisse au moins…', c: ['50 centimètres', '1 mètre', '1 mètre 50'], ok: [2], r: 'Au moins 1 mètre 50 jusqu’à 30 miles à l’heure, et davantage quand on va plus vite.', src: 'Highway Code, règle 163' },
  { i: 'feugb', pays: 'gb', q: 'Au Royaume-Uni, le feu est rouge, puis le rouge et l’orange s’allument ensemble. Cela veut dire…', c: ['Stop encore : le vert arrive', 'On peut partir', 'Le feu est en panne'], ok: [0], r: 'Rouge et orange ensemble veulent encore dire stop : on attend le vert. En France, le feu passe du rouge au vert d’un coup.', src: 'Highway Code, Light signals controlling traffic' },
  { i: 'zebregb', pays: 'gb', p: 'passage', q: 'Au Royaume-Uni, quelqu’un marche sur un passage zébré.', c: ['Je dois le laisser passer', 'Je klaxonne', 'Je passe derrière lui sans ralentir'], ok: [0], r: 'Sur le passage, c’est une obligation. Et quand quelqu’un attend au bord, le code demande aussi de le laisser passer.', src: 'Highway Code, règles 19 et 195' },
  { i: 'zone', q: 'De 50 à 30 km/h, ma distance de freinage devient environ…', c: ['Trois fois plus courte', 'Deux fois plus courte', 'Un peu plus courte'], ok: [0], r: '25 divisé par 9 : presque trois fois plus courte. Pour vingt secondes perdues par rue.', src: 'calcul' },
  // Japan (sources.md, « Curiopolis : Tokyo »)
  { i: 'cotejp', pays: 'jp', q: 'Au Japon, de quel côté de la route roule-t-on ?', c: ['À gauche', 'À droite', 'Au milieu'], ok: [0], r: 'À gauche, les voitures comme les vélos. Le volant est donc à droite, et sur une rue à double sens, la première voiture qui arrive vient de la droite.', src: 'Japan Automobile Federation, Traffic rules' },
  { i: 'regardjp', pays: 'jp', p: 'passage', q: 'À Tokyo, je traverse à pied une rue à double sens. La voiture la plus proche de moi arrive…', c: ['De ma droite', 'De ma gauche', 'De derrière'], ok: [0], r: 'De la droite : les voitures roulent à gauche. On regarde quand même des deux côtés, et on écoute.', src: 'Japan Automobile Federation, Traffic rules' },
  { i: 'stopjp', pays: 'jp', q: 'Au Japon, un triangle rouge, la pointe en bas, porte le mot 止まれ. Que dit-il ?', c: ['Arrête-toi', 'Ralentis un peu', 'Route fermée'], ok: [0], r: '止まれ se lit « tomare » : arrête-toi. C’est le panneau stop du Japon, depuis 1963. On s’arrête tout à fait, comme devant le stop à huit côtés.', src: 'Road signs in Japan' },
  { i: 'pietonjp', pays: 'jp', q: 'Au Japon, une route sans trottoir. De quel côté marche le piéton ?', c: ['À droite', 'À gauche', 'Au milieu'], ok: [0], r: 'À droite : comme les voitures roulent à gauche, le piéton voit arriver celles qui passent près de lui.', src: 'Japan Automobile Federation, Traffic rules ; préfecture d’Ibaraki' }
];
// Questions that are true in every country (physics, signs that are the same). A country that is neither France nor Luxembourg is asked its own questions and these ones only.
export const PARTOUT = ['stop', 'carre', 'reaction', 'deux', 'mouille', 'telephone', 'interdit', 'ecole', 'zone'];
export function serie(pays, vues = {}, n = 5, alea = Math.random) { const l = QUESTIONS_CODE.filter(q => q.pays ? q.pays === pays : /^(fr|lu)$/.test(pays) || PARTOUT.includes(q.i)).map(q => [(vues[q.i] || 0) + alea() * .9, q]).sort((a, b) => a[0] - b[0]); return l.slice(0, n).map(x => x[1]); }
// the little one's job
export const COPILOTE = {
  debut: 'Tu es mon copilote ! Moi, je conduis. Toi, tu me dis ce que tu vois.', rouge: 'Qu’est-ce que tu vois ? Dis-le-moi !', vert: 'Et maintenant ?', pieton: 'Oh, regarde devant ! Qu’est-ce que tu vois ?',
  oui: { rouge: ['Rouge ! Je m’arrête. Merci, copilote.', 'Rouge, comme mon nez en hiver. On attend.'], vert: ['Vert ! En route !', 'Vert comme un concombre. On y va !'], pieton: ['Quelqu’un traverse ! Je m’arrête.', 'Bien vu ! On lui laisse la place.'] },
  non: ['Hum… Regarde encore, mes lunettes sont sales.', 'Tu es sûr ? Regarde bien la route.'], rien: 'La route est libre. Garde l’œil !', rappel: 'J’attends mon copilote. Touche ce que tu vois.', passe: 'Tout le monde est passé. On repart !', fin: 'Nous voilà arrivés ! Tu as tout vu avant moi.'
};
