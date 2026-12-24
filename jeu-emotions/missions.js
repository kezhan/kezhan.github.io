/* Le pays des émotions — les mots et les vingt missions.
   Aucune émotion n'est « mauvaise » : les textes expliquent, ils ne grondent jamais. */
(function () {
'use strict';

/* Les mots de chaque émotion. signe : ce qu'on voit sur le visage ; def : ce que c'est, pour les 7 ans. */
var MOTS = {
  joie:      { m: 'joyeux', f: 'joyeuse', visage: 'joyeux', signe: 'sa bouche sourit en grand et ses yeux pétillent', def: 'Être joyeux, c’est se sentir léger et content.' },
  tristesse: { m: 'triste', f: 'triste', visage: 'triste', signe: 'sa bouche tombe et une larme coule', def: 'Être triste, c’est avoir le cœur lourd.' },
  colere:    { m: 'en colère', f: 'en colère', visage: 'en colère', signe: 'ses sourcils sont froncés et ses dents sont serrées', def: 'Être en colère, c’est sentir que quelque chose n’est pas juste, ou ne marche pas comme on veut.' },
  peur:      { m: 'peur', f: 'peur', a: 1, visage: 'qui a peur', signe: 'ses yeux sont tout grands et {il} tremble', def: 'Avoir peur, c’est sentir un danger, vrai ou imaginé.' },
  surprise:  { m: 'surpris', f: 'surprise', visage: 'surpris', signe: 'sa bouche fait un O et ses sourcils montent très haut', def: 'Être surpris, c’est ne pas s’y attendre du tout.' },
  degout:    { m: 'dégoûté', f: 'dégoûtée', visage: 'dégoûté', signe: '{il} tire la langue et plisse les yeux', def: 'Être dégoûté, c’est trouver quelque chose vraiment pas bon.' },
  fier:      { m: 'fier', f: 'fière', signe: 'le torse bombé et les poings sur les hanches', def: 'Être fier, c’est être content de ce qu’on a réussi.' },
  jaloux:    { m: 'jaloux', f: 'jalouse', signe: 'les bras croisés et le regard de côté', def: 'Être jaloux, c’est vouloir très fort ce que l’autre a.' },
  decu:      { m: 'déçu', f: 'déçue', signe: 'les épaules et les oreilles qui tombent', def: 'Être déçu, c’est avoir espéré quelque chose qui n’arrive pas.' },
  gene:      { m: 'gêné', f: 'gênée', signe: 'les joues toutes rouges et la main derrière la tête', def: 'Être gêné, c’est avoir envie de se cacher un petit moment.' },
  inquiet:   { m: 'inquiet', f: 'inquiète', signe: 'les sourcils relevés et les mains serrées', def: 'Être inquiet, c’est avoir peur que quelque chose se passe mal.' },
  soulage:   { m: 'soulagé', f: 'soulagée', signe: 'les yeux fermés et la main sur le cœur', def: 'Être soulagé, c’est sentir qu’un souci vient de s’envoler. Ouf !' }
};

/* Pour l'atelier des visages : ce que fait chaque morceau du visage. */
var PARTS = {
  joie:      { s: 'ils sont tout ronds et tout doux', y: 'ils sont grands ouverts et ils pétillent', b: 'elle sourit en grand' },
  tristesse: { s: 'ils remontent au milieu', y: 'ils tombent, et une larme coule', b: 'elle tombe vers le bas' },
  colere:    { s: 'ils descendent au milieu, tout froncés', y: 'ils sont serrés et pointus', b: 'elle montre les dents serrées' },
  peur:      { s: 'ils remontent au milieu, tout tordus', y: 'ils sont immenses', b: 'elle tremble, les dents qui claquent' },
  surprise:  { s: 'ils montent très, très haut', y: 'ils sont tout ronds', b: 'elle fait un O' },
  degout:    { s: 'l’un monte et l’autre descend', y: 'ils se plissent', b: 'elle tire la langue : beurk !' }
};

/* Le thermomètre : trois forces pour une même émotion. */
var NIVEAUX = {
  colere:    { nom: 'colères', mots: [['agacé', 'agacée'], ['fâché', 'fâchée'], ['furieux', 'furieuse']] },
  joie:      { nom: 'joies', mots: [['content', 'contente'], ['joyeux', 'joyeuse'], ['fou de joie', 'folle de joie']] },
  tristesse: { nom: 'tristesses', mots: [['un peu triste', 'un peu triste'], ['triste', 'triste'], ['très triste', 'très triste']] },
  peur:      { nom: 'peurs', mots: [['un peu peur', 'un peu peur'], ['peur', 'peur'], ['très peur', 'très peur']] }
};

var CHEMINS = {
  4: ['Le chemin des visages', 'Le chemin des histoires'],
  7: ['Le chemin des mots', 'Le chemin des amis']
};

var M4 = [
  { id: 'joie', titre: 'Joyeux ou triste ?', icone: ['pilou', 'joie'], jeu: 'qui',
    savoir: 'Quand on est joyeux, on sourit. Quand on est triste, on peut pleurer. Les deux sont permis !',
    manches: [{ cible: 'joie', autres: ['tristesse', 'colere'] }, { cible: 'tristesse', autres: ['joie', 'colere'] }, { cible: 'joie', autres: ['tristesse', 'surprise'] }, { cible: 'tristesse', autres: ['joie', 'peur'] }] },
  { id: 'colere', titre: 'La colère et la peur', icone: ['nour', 'colere'], jeu: 'qui',
    savoir: 'La colère et la peur arrivent à tout le monde, même aux grands.',
    manches: [{ cible: 'colere', autres: ['joie', 'tristesse'] }, { cible: 'peur', autres: ['joie', 'colere'] }, { cible: 'colere', autres: ['peur', 'tristesse'] }, { cible: 'peur', autres: ['tristesse', 'colere'] }] },
  { id: 'surprise', titre: 'Oh ! et Beurk !', icone: ['tom', 'surprise'], jeu: 'qui',
    savoir: '« Oh ! », c’est la surprise. « Beurk ! », c’est le dégoût.',
    manches: [{ cible: 'surprise', autres: ['joie', 'colere'] }, { cible: 'degout', autres: ['joie', 'tristesse'] }, { cible: 'surprise', autres: ['degout', 'tristesse'] }, { cible: 'degout', autres: ['colere', 'surprise'] }] },
  { id: 'atelier1', titre: 'L’atelier des visages', icone: ['mina', 'tristesse'], jeu: 'fabrique', choix: ['joie', 'tristesse', 'colere'],
    savoir: 'Les sourcils, les yeux et la bouche montrent ce qu’on ressent.',
    manches: [{ cible: 'joie', qui: 'pilou' }, { cible: 'tristesse', qui: 'mina' }, { cible: 'colere', qui: 'bao' }] },
  { id: 'fleur1', titre: 'La fleur qui respire', icone: ['tom', 'repos'], jeu: 'respire', qui: 'tom', n: 4,
    etats: ['colere3', 'colere', 'colere1', 'calme', 'repos'],
    dit: 'Tom est très en colère. Appuie sur la fleur : inspire quand elle s’ouvre, souffle quand elle se ferme.',
    fin: 'Tom se sent mieux. Sa colère est redescendue.',
    savoir: 'Respirer tout doucement aide la colère à redescendre.' },

  { id: 'scenes1', titre: 'Que se passe-t-il ?', icone: ['pilou', 'tristesse'], jeu: 'scene',
    savoir: 'Ce qui nous arrive nous fait ressentir des émotions.',
    manches: [
      { qui: 'pilou', objet: 'ballon', dit: 'Oh ! Le ballon de Pilou s’envole.', cible: 'tristesse', choix: ['tristesse', 'joie', 'degout'], indice: 'Regarde : son ballon est parti tout là-haut.', apres: 'Pilou est triste : il aimait beaucoup son ballon.' },
      { qui: 'zelie', objet: 'cadeau', dit: 'On offre un cadeau à Zélie.', cible: 'joie', choix: ['colere', 'joie', 'peur'], indice: 'Regarde : un cadeau, rien que pour elle !', apres: 'Zélie est joyeuse : un cadeau, rien que pour elle !' },
      { qui: 'bao', objet: 'cubes', dit: 'Patatras ! La tour de Bao est tombée.', cible: 'colere', choix: ['joie', 'degout', 'colere'], indice: 'Regarde : il avait mis longtemps à la construire.', apres: 'Bao est en colère : il avait mis longtemps à construire sa tour.' }
    ] },
  { id: 'atelier2', titre: 'L’atelier des grimaces', icone: ['zelie', 'degout'], jeu: 'fabrique', choix: ['peur', 'surprise', 'degout'],
    savoir: 'Avec ton visage, tu peux montrer aux autres ce que tu ressens.',
    manches: [{ cible: 'surprise', qui: 'tom' }, { cible: 'degout', qui: 'zelie' }, { cible: 'peur', qui: 'nour' }] },
  { id: 'scenes2', titre: 'Et maintenant ?', icone: ['mina', 'surprise'], jeu: 'scene',
    savoir: 'Une émotion arrive, puis elle repart. Comme un nuage dans le ciel.',
    manches: [
      { qui: 'mina', objet: 'boite', dit: 'Mina ouvre la boîte. Un papillon en sort !', cible: 'surprise', choix: ['tristesse', 'surprise', 'colere'], indice: 'Regarde : elle ne s’y attendait pas du tout.', apres: 'Mina est surprise : elle ne s’y attendait pas du tout !' },
      { qui: 'tom', objet: 'orage', dit: 'Boum ! Le tonnerre gronde très fort.', cible: 'peur', choix: ['peur', 'joie', 'degout'], indice: 'Écoute : quel gros bruit dans le ciel !', apres: 'Tom a peur du gros bruit. Avec un câlin, ça ira mieux.' },
      { qui: 'nour', objet: 'chaussette', dit: 'Nour trouve une vieille chaussette qui sent très mauvais.', cible: 'degout', choix: ['joie', 'tristesse', 'degout'], indice: 'Regarde : ça sent vraiment mauvais !', apres: 'Nour est dégoûtée. Beurk, ça sent mauvais !' }
    ] },
  { id: 'pareil', titre: 'Qui se sent pareil ?', icone: ['bao', 'joie'], jeu: 'pareil',
    savoir: 'Nous sommes tous différents, et nous ressentons tous les mêmes émotions.',
    manches: [{ cible: 'joie', autres: ['tristesse', 'peur'] }, { cible: 'colere', autres: ['degout', 'joie'] }, { cible: 'peur', autres: ['tristesse', 'colere'] }, { cible: 'surprise', autres: ['joie', 'degout'] }, { cible: 'degout', autres: ['colere', 'tristesse'] }, { cible: 'tristesse', autres: ['joie', 'colere'] }] },
  { id: 'fleur2', titre: 'Respire, petite peur', icone: ['mina', 'repos'], jeu: 'respire', qui: 'mina', n: 4,
    etats: ['peur3', 'peur', 'inquiet', 'calme', 'repos'],
    dit: 'Mina a très peur. Appuie sur la fleur : inspire quand elle s’ouvre, souffle quand elle se ferme.',
    fin: 'Mina est rassurée. Sa peur est partie.',
    savoir: 'Quand on a peur, respirer lentement et le dire à un adulte qu’on aime bien, ça rassure.' }
];

var M7 = [
  { id: 'mots', titre: 'Six nouvelles émotions', icone: ['bao', 'fier'], jeu: 'mot',
    savoir: 'Plus tu connais de mots pour tes émotions, mieux tu peux dire ce que tu ressens.',
    manches: [{ qui: 'bao', emo: 'fier', autres: ['jaloux', 'inquiet'] }, { qui: 'mina', emo: 'gene', autres: ['fier', 'soulage'] }, { qui: 'tom', emo: 'jaloux', autres: ['soulage', 'gene'] },
      { qui: 'pilou', emo: 'decu', autres: ['fier', 'jaloux'] }, { qui: 'nour', emo: 'inquiet', autres: ['fier', 'soulage'] }, { qui: 'zelie', emo: 'soulage', autres: ['jaloux', 'inquiet'] }] },
  { id: 'situations', titre: 'Dans sa tête', icone: ['pilou', 'gene'], jeu: 'situation',
    savoir: 'Derrière chaque émotion, il y a quelque chose qui s’est passé.',
    manches: [
      { qui: 'mina', objet: 'velo', texte: 'Mina vient de faire du vélo toute seule, sans les petites roues.', cible: 'fier', choix: ['fier', 'jaloux', 'inquiet'], indice: 'Ici, Mina a réussi quelque chose de difficile.' },
      { qui: 'bao', objet: 'gateau', texte: 'Bao voit que sa sœur a reçu une part de gâteau bien plus grosse que la sienne.', cible: 'jaloux', choix: ['soulage', 'jaloux', 'fier'], indice: 'Ici, Bao regarde ce que sa sœur a, et il le voudrait aussi.' },
      { qui: 'zelie', objet: 'pluie', texte: 'Il pleut. Le pique-nique que Zélie attendait depuis une semaine est annulé.', cible: 'decu', choix: ['decu', 'gene', 'fier'], indice: 'Ici, Zélie espérait très fort quelque chose qui n’aura pas lieu.' },
      { qui: 'pilou', objet: 'livre', texte: 'Pilou a appelé la maîtresse « maman » devant toute la classe.', cible: 'gene', choix: ['jaloux', 'soulage', 'gene'], indice: 'Ici, tout le monde a entendu, et Pilou voudrait disparaître sous la table.' },
      { qui: 'nour', objet: 'panier', texte: 'Nour ne trouve plus son chat depuis ce matin.', cible: 'inquiet', choix: ['fier', 'inquiet', 'jaloux'], indice: 'Ici, Nour ne sait pas où est son chat, et elle a peur pour lui.' },
      { qui: 'nour', objet: 'chat', texte: 'Le chat de Nour est revenu ! Il dormait dans l’armoire.', cible: 'soulage', choix: ['soulage', 'decu', 'gene'], indice: 'Ici, le souci de Nour vient de s’envoler.' }
    ] },
  { id: 'thermo', titre: 'Le thermomètre', icone: ['tom', 'colere3'], jeu: 'thermo',
    savoir: 'Une émotion peut être petite, moyenne ou très forte. La mesurer aide à la comprendre.',
    manches: [
      { type: 'ordre', emo: 'colere', qui: 'tom' },
      { type: 'ordre', emo: 'joie', qui: 'nour' },
      { type: 'niveau', emo: 'colere', qui: 'bao', objet: 'trousse', texte: 'Un camarade fait tomber la trousse de Bao, sans faire exprès.', ok: [1, 2],
        pq: 'C’est agaçant, mais ce n’était pas exprès : pour beaucoup d’enfants, cette colère reste petite ou moyenne.',
        autre: 'Ça peut arriver, surtout quand on est fatigué ! Mais ce n’était pas exprès : le plus souvent, cette colère monte moins haut.' },
      { type: 'niveau', emo: 'colere', qui: 'zelie', objet: 'dessin', texte: 'Quelqu’un a déchiré exprès le dessin préféré de Zélie.', ok: [2, 3],
        pq: 'Quand on abîme exprès ce qu’on aime, la colère monte haut. C’est normal. Ce qui compte, c’est ce qu’on en fait.',
        autre: 'Peut-être… Mais Zélie adorait ce dessin, et c’était exprès. Souvent, la colère monte plus haut que ça.' },
      { type: 'niveau', emo: 'peur', qui: 'mina', objet: 'livre', texte: 'Demain, Mina récite sa poésie devant toute la classe.', ok: [1, 2],
        pq: 'Avant de parler devant les autres, beaucoup d’enfants ont le trac. C’est une peur petite ou moyenne, et elle passe.',
        autre: 'Ça arrive à certains ! Mais pour la plupart des enfants, le trac reste plus petit que ça.' },
      { type: 'niveau', emo: 'tristesse', qui: 'pilou', objet: 'carton', texte: 'Le meilleur ami de Pilou déménage très loin.', ok: [2, 3],
        pq: 'Voir partir son meilleur ami, c’est une grande tristesse. Pleurer fait du bien, et en parler aussi.',
        autre: 'Peut-être… Mais c’est son meilleur ami : souvent, la tristesse est plus grande que ça.' }
    ] },
  { id: 'besoins', titre: 'De quoi a-t-on besoin ?', icone: ['zelie', 'tristesse'], jeu: 'besoin',
    savoir: 'Une émotion est un message : elle dit de quoi on a besoin.',
    manches: [
      { qui: 'zelie', objet: 'banc', texte: 'Zélie est tombée dans la cour. Son genou lui fait mal.', cible: 'tristesse', choix: ['tristesse', 'fier', 'jaloux'], indice: 'Ici, Zélie a mal et elle a envie de pleurer.',
        besoins: [{ t: 'Qu’on la console', ok: 1, pq: 'Quand on est triste, on a besoin de réconfort : un câlin, un mot gentil. Et un adulte regarde son genou.' },
          { t: 'Qu’on l’applaudisse', pq: 'Les bravos, c’est pour quand on est fier. Zélie, elle, a mal et elle est triste.' },
          { t: 'Courir très vite', pq: 'Avec son genou qui fait mal, Zélie n’a pas envie de courir. Elle a besoin d’autre chose.' }] },
      { qui: 'bao', objet: 'puzzle', texte: 'Bao n’arrive pas à finir son puzzle. Il a envie de tout jeter par terre.', cible: 'colere', choix: ['soulage', 'colere', 'fier'], indice: 'Ici, Bao essaie encore et encore, et ça ne marche pas.',
        besoins: [{ t: 'Un puzzle encore plus dur', pq: 'Bao est déjà à bout. Plus dur, ce serait encore plus de colère.' },
          { t: 'Se calmer, puis un peu d’aide', ok: 1, pq: 'Quand la colère monte, on a besoin de se calmer d’abord. Après, un coup de main change tout.' },
          { t: 'Qu’on finisse à sa place', pq: 'Si on le finit pour lui, Bao n’aura pas le plaisir d’y arriver. Un petit coup de main suffit.' }] },
      { qui: 'nour', objet: 'lune', texte: 'Il fait noir. Nour entend un drôle de bruit dans le couloir.', cible: 'peur', choix: ['peur', 'fier', 'degout'], indice: 'Ici, Nour ne sait pas d’où vient le bruit.',
        besoins: [{ t: 'Qu’on lui dise « c’est rien, dors »', pq: 'Pour Nour, ce n’est pas rien. Quand on a peur, on a besoin d’être écouté.' },
          { t: 'Rester toute seule', pq: 'Toute seule dans le noir, la peur grandit. Nour a besoin de quelqu’un.' },
          { t: 'Être rassurée', ok: 1, pq: 'Quand on a peur, on a besoin d’être rassuré : une présence, une explication, une petite lumière.' }] },
      { qui: 'mina', objet: 'bouee', texte: 'Mina a nagé toute seule, sans sa bouée, pour la première fois !', cible: 'fier', choix: ['decu', 'inquiet', 'fier'], indice: 'Ici, Mina a réussi quelque chose de nouveau.',
        besoins: [{ t: 'Partager sa joie', ok: 1, pq: 'Quand on est fier, on a besoin de le raconter et qu’on se réjouisse avec nous.' },
          { t: 'Qu’on la console', pq: 'On console quelqu’un qui est triste. Mina, elle, est toute fière !' },
          { t: 'Se calmer dans un coin', pq: 'Mina n’a rien à calmer : sa fierté lui fait du bien. Elle a envie de la montrer.' }] }
    ] },
  { id: 'fleur', titre: 'Faire redescendre la colère', icone: ['pilou', 'repos'], jeu: 'respire', qui: 'pilou', n: 5,
    etats: ['colere3', 'colere3', 'colere', 'colere1', 'calme', 'repos'], thermo: 'colere',
    dit: 'Pilou est furieux. Appuie sur la fleur : inspire par le nez quand elle s’ouvre, souffle par la bouche quand elle se referme.',
    fin: 'Cinq respirations lentes, et le thermomètre est redescendu.',
    savoir: 'Respirer lentement fait redescendre le thermomètre. Après, on réfléchit mieux.' },

  { id: 'colere', titre: 'Quand la colère monte', icone: ['tom', 'colere'], jeu: 'idees',
    savoir: 'La colère n’est pas un défaut. C’est ce qu’on en fait qui compte.',
    manches: [
      { quis: ['tom'], emos: ['colere'], objet: 'ballonfoot', texte: 'Tom jouait au ballon. Un grand le lui a pris. Tom sent la colère monter comme un volcan.', question: 'Que peut faire Tom ? Trouve trois bonnes idées.', n: 3,
        idees: [{ t: 'Respirer lentement, comme la fleur', ok: 1, pq: 'Respirer fait redescendre le thermomètre. Après, on réfléchit mieux.' },
          { t: 'Pousser le grand', pq: 'La colère de Tom est normale. Mais pousser peut faire mal, et la dispute grossit.' },
          { t: 'Dire : « Je suis en colère, rends-moi mon ballon. »', ok: 1, pq: 'Dire sa colère avec des mots, c’est fort, et ça ne blesse personne.' },
          { t: 'Ne rien dire et garder sa colère', pq: 'Une colère qu’on cache reste dans le ventre et pèse lourd. Elle a besoin de sortir avec des mots.' },
          { t: 'Aller chercher un adulte', ok: 1, pq: 'Demander de l’aide, ce n’est pas rapporter : c’est se protéger.' }] },
      { quis: ['mina'], emos: ['colere'], objet: 'dessin', texte: 'Mina a raté son dessin pour la troisième fois. Elle a envie de déchirer la feuille.', question: 'Que peut faire Mina ? Trouve trois bonnes idées.', n: 3,
        idees: [{ t: 'Crier sur son petit frère', pq: 'Son petit frère n’y est pour rien. La colère de Mina peut sortir autrement, sans faire de peine.' },
          { t: 'Faire une pause et boire un verre d’eau', ok: 1, pq: 'S’éloigner un instant laisse la colère retomber. On revient avec des idées neuves.' },
          { t: 'Serrer très fort un coussin', ok: 1, pq: 'La colère donne plein d’énergie. Un coussin peut la recevoir sans que personne ait mal.' },
          { t: 'Se dire « je suis nulle »', pq: 'Rater, ça arrive à tout le monde quand on apprend. Mina n’est pas nulle : elle s’entraîne.' },
          { t: 'Demander un coup de main', ok: 1, pq: 'À deux, on trouve souvent ce qui coinçait. Demander de l’aide, c’est malin.' }] }
    ] },
  { id: 'ami', titre: 'Quand un ami est triste', icone: ['bao', 'tristesse'], jeu: 'idees',
    savoir: 'On ne peut pas enlever la tristesse d’un ami. Mais on peut rester près de lui.',
    manches: [
      { quis: ['bao'], emos: ['tristesse'], objet: 'banc', texte: 'Le meilleur copain de Bao a déménagé. Bao est assis tout seul sur le banc.', question: 'Comment aider Bao ? Trouve trois bonnes idées.', n: 3,
        idees: [{ t: 'S’asseoir à côté de lui', ok: 1, pq: 'Parfois, juste être là, ça fait déjà du bien.' },
          { t: 'Lui dire : « Arrête de pleurer ! »', pq: 'Pleurer aide la tristesse à sortir. Bao a le droit d’être triste, le temps qu’il faut.' },
          { t: 'Lui demander : « Tu veux en parler ? »', ok: 1, pq: 'On propose, sans forcer. C’est lui qui choisit.' },
          { t: 'Lui proposer de jouer avec nous', ok: 1, pq: 'Une invitation, ça réchauffe. Et s’il dit non, ce n’est pas grave.' },
          { t: 'Faire comme si on n’avait rien vu', pq: 'On ne sait pas toujours quoi dire, c’est normal. Mais un petit geste montre à Bao qu’il n’est pas seul.' }] },
      { quis: ['zelie'], emos: ['tristesse'], objet: 'equipe', texte: 'Zélie a les larmes aux yeux : personne ne l’a choisie dans son équipe.', question: 'Comment aider Zélie ? Trouve trois bonnes idées.', n: 3,
        idees: [{ t: 'Lui dire : « C’est pas grave ! »', pq: 'Pour Zélie, en ce moment, c’est grave. Mieux vaut l’écouter que décider à sa place.' },
          { t: 'Lui dire : « Viens dans notre équipe ! »', ok: 1, pq: 'Voilà qui répare tout de suite : Zélie a de nouveau sa place.' },
          { t: 'Lui demander ce qui lui ferait plaisir', ok: 1, pq: 'C’est elle qui sait le mieux ce dont elle a besoin.' },
          { t: 'Lui raconter une blague tout de suite', pq: 'Une blague peut aider… un peu plus tard. D’abord, Zélie a besoin qu’on voie sa tristesse.' },
          { t: 'Prévenir un adulte si elle reste triste', ok: 1, pq: 'Si la tristesse dure, un adulte peut aider. C’est prendre soin de son amie.' }] }
    ] },
  { id: 'phrase', titre: 'Je me sens… parce que…', icone: ['nour', 'inquiet'], jeu: 'phrase',
    savoir: 'Dire « je me sens… parce que… », ça aide les autres à te comprendre. Et si c’est trop lourd, parles-en à un adulte de confiance.',
    manches: [
      { qui: 'pilou', objet: 'bouee', texte: 'Pilou attendait la piscine depuis lundi. La sortie est annulée.', cible: 'decu', choix: ['fier', 'decu', 'soulage'], indice: 'Ici, Pilou espérait quelque chose qui n’aura pas lieu.',
        causes: [{ t: 'la sortie à la piscine est annulée', ok: 1 }, { t: 'tu es méchante', pq: '« Tu es méchante » parle de l’autre, pas de ce que Pilou ressent. Cherche plutôt ce qui s’est passé.' }, { t: 'j’ai gagné la course', pq: 'Ce n’est pas ce qui est arrivé à Pilou aujourd’hui. Relis l’histoire.' }] },
      { qui: 'mina', objet: 'de', texte: 'Tom a prêté son nouveau jeu à tout le monde, sauf à Mina.', cible: 'tristesse', choix: ['tristesse', 'soulage', 'fier'], indice: 'Ici, Mina se sent mise de côté.',
        causes: [{ t: 'tu es nul', pq: '« Tu es nul » blesse Tom, et il ne saura pas ce que Mina ressent. Cherche ce qu’elle aimerait.' }, { t: 'j’aimerais jouer, moi aussi', ok: 1 }, { t: 'il fait beau', pq: 'Le beau temps n’y est pour rien. Qu’est-ce qui fait de la peine à Mina ?' }] },
      { qui: 'nour', objet: 'valise', texte: 'Ce soir, Nour dort pour la première fois chez une copine.', cible: 'inquiet', choix: ['jaloux', 'degout', 'inquiet'], indice: 'Ici, Nour ne sait pas comment ça va se passer.',
        causes: [{ t: 'je n’ai jamais dormi ailleurs', ok: 1 }, { t: 'tu m’embêtes', pq: 'Personne n’embête Nour. Cherche ce qui est nouveau pour elle ce soir.' }, { t: 'j’ai fini mon livre', pq: 'Ce n’est pas ce qui tracasse Nour. Relis l’histoire.' }] },
      { qui: 'bao', objet: 'livre', texte: 'Bao a lu son premier livre en entier, tout seul.', cible: 'fier', choix: ['gene', 'fier', 'jaloux'], indice: 'Ici, Bao a réussi quelque chose de difficile.',
        causes: [{ t: 'les autres lisent moins bien', pq: 'Être fier, ce n’est pas se comparer. Cherche ce que Bao a réussi, lui.' }, { t: 'il pleut dehors', pq: 'La pluie n’y est pour rien. Qu’est-ce que Bao a réussi ?' }, { t: 'j’ai lu tout le livre tout seul', ok: 1 }] }
    ] },
  { id: 'deux', titre: 'Deux émotions à la fois', icone: ['zelie', 'joie1'], jeu: 'deux',
    savoir: 'On peut ressentir deux émotions en même temps. Ce n’est pas bizarre : c’est humain.',
    manches: [
      { qui: 'zelie', objet: 'soleil', texte: 'Dernier jour d’école : vive les vacances ! Mais Zélie ne verra plus sa maîtresse, qu’elle adore.', cibles: ['joie', 'tristesse'], choix: ['joie', 'degout', 'tristesse', 'jaloux'],
        apres: 'Zélie est joyeuse de partir en vacances, et triste de quitter sa maîtresse. Les deux, en même temps.' },
      { qui: 'tom', objet: 'toboggan', texte: 'Tom monte sur le très grand toboggan pour la première fois. Il a hâte, et c’est haut !', cibles: ['joie', 'peur'], choix: ['peur', 'decu', 'joie', 'degout'],
        apres: 'Tom a un peu peur et il est tout joyeux. Quand on fait quelque chose de nouveau, c’est souvent comme ça.' },
      { qui: 'mina', objet: 'medaille', texte: 'Mina a gagné la course. Sa meilleure amie est arrivée dernière, et elle pleure.', cibles: ['fier', 'tristesse'], choix: ['degout', 'fier', 'jaloux', 'tristesse'],
        apres: 'Mina est fière d’avoir gagné, et triste pour son amie. On peut être contente pour soi et avoir de la peine pour l’autre.' },
      { qui: 'pilou', objet: 'berceau', texte: 'Pilou a un petit frère tout neuf ! Mais à la maison, tout le monde ne regarde plus que le bébé.', cibles: ['joie', 'jaloux'], choix: ['jaloux', 'peur', 'degout', 'joie'],
        apres: 'Pilou est joyeux d’avoir un petit frère, et un peu jaloux. Beaucoup de grands frères et de grandes sœurs ressentent ça : c’est normal.' }
    ] },
  { id: 'cour', titre: 'Dans la cour de récré', icone: ['tom', 'jaloux'], jeu: 'cour',
    savoir: 'Dans une dispute, chacun ressent quelque chose. Se parler aide à réparer.',
    manches: [
      { quis: ['tom', 'mina'], objet: 'ballonfoot', texte: 'Tom jouait avec le ballon. Mina, qui attendait son tour depuis longtemps, le lui a pris sans demander.',
        etapes: [
          { q: 'Que ressent Tom ?', de: 0, cible: ['colere'], choix: ['colere', 'soulage', 'fier'], indice: 'On lui a pris le ballon des mains, sans demander.' },
          { q: 'Et Mina ? Elle regardait Tom jouer depuis longtemps.', de: 1, cible: ['jaloux'], choix: ['fier', 'jaloux', 'soulage'], indice: 'Mina voulait très fort ce que Tom avait : le ballon.' },
          { q: 'Que peuvent-ils faire ? Trouve deux bonnes idées.', n: 2, idees: [
            { t: 'Tirer chacun plus fort', pq: 'Celui qui tire le plus fort gagne le ballon… et perd un copain.' },
            { t: 'Jouer cinq minutes chacun', ok: 1, pq: 'Chacun son tour : personne n’attend trop longtemps.' },
            { t: 'Se faire des passes, ensemble', ok: 1, pq: 'À deux, le ballon est encore plus amusant.' },
            { t: 'Ne plus jamais se parler', pq: 'Une dispute ne casse pas une amitié. On peut se fâcher, puis réparer.' }] }
        ], fin: 'Tom a dit sa colère, Mina a dit qu’elle en avait assez d’attendre. Et ils ont trouvé une solution.' },
      { quis: ['zelie', 'bao'], objet: 'gouter', texte: 'En courant, Bao bouscule Zélie sans faire exprès. Le goûter de Zélie tombe par terre.',
        etapes: [
          { q: 'Que ressent Zélie ?', de: 0, cible: ['colere', 'tristesse'], choix: ['fier', 'colere', 'tristesse'], indice: 'Son goûter est par terre : elle ne peut plus le manger.', bravo: 'Oui. Et elle peut ressentir les deux à la fois : de la colère et de la tristesse.' },
          { q: 'Et Bao ? Il ne l’a pas fait exprès.', de: 1, cible: ['gene'], choix: ['gene', 'fier', 'jaloux'], indice: 'Bao voit ce qu’il a fait, et il ne sait plus où se mettre.' },
          { q: 'Que peuvent-ils faire ? Trouve deux bonnes idées.', n: 2, idees: [
            { t: 'Bao dit : « Pardon, je ne l’ai pas fait exprès. »', ok: 1, pq: 'S’excuser montre à Zélie que sa peine compte.' },
            { t: 'Zélie renverse le goûter de Bao', pq: 'La colère de Zélie se comprend. Mais se venger, ça fait deux enfants tristes au lieu d’un.' },
            { t: 'Bao se sauve en courant', pq: 'Bao est gêné, c’est normal. Mais s’il reste et s’excuse, Zélie se sentira mieux, et lui aussi.' },
            { t: 'Bao partage son goûter avec Zélie', ok: 1, pq: 'Réparer, c’est encore mieux que s’excuser.' }] }
        ], fin: 'Bao s’est excusé et a réparé. Zélie a pu dire qu’elle était fâchée, sans se venger.' },
      { quis: ['nour', 'pilou'], objet: 'corde', texte: 'Nour veut jouer à la corde à sauter. On lui répond : « Non, on est déjà assez ! » Pilou a tout vu.',
        etapes: [
          { q: 'Que ressent Nour ?', de: 0, cible: ['tristesse'], choix: ['soulage', 'tristesse', 'fier'], indice: 'On vient de lui dire non, et elle reste toute seule.' },
          { q: 'Et Pilou ? Il a tout vu, mais il n’ose rien dire.', de: 1, cible: ['gene', 'inquiet'], choix: ['fier', 'jaloux', 'gene'], indice: 'Pilou sent que ce n’est pas juste, et il ne sait pas quoi faire.' },
          { q: 'Que peuvent-ils faire ? Trouve deux bonnes idées.', n: 2, idees: [
            { t: 'Pilou dit : « Viens, Nour, on te fait une place. »', ok: 1, pq: 'Il suffit parfois d’un seul enfant qui ose pour que tout change.' },
            { t: 'Nour dit : « T’es plus ma copine ! »', pq: 'Nour est blessée, et ça se comprend. Mais ces mots-là ferment la porte. Dire ce qu’on ressent la laisse ouverte.' },
            { t: 'Nour dit : « Ça me rend triste de ne pas jouer avec vous. »', ok: 1, pq: 'Dire ce qu’on ressent, sans accuser : les autres peuvent enfin comprendre.' },
            { t: 'Demander de l’aide à un adulte', ok: 1, pq: 'Quand on n’y arrive pas entre enfants, un adulte peut aider à se parler.' }] }
        ], fin: 'Nour a dit sa tristesse, et Pilou a osé parler. Il y avait bien de la place pour tout le monde.' }
    ] }
];

window.Missions = { MOTS: MOTS, PARTS: PARTS, NIVEAUX: NIVEAUX, CHEMINS: CHEMINS, M: { 4: M4, 7: M7 } };
})();
