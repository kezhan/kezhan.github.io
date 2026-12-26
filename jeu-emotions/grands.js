/* Le pays des émotions, la série la plus difficile : dix missions qui se jouent toutes avec « suite » (jeu.js).
   Une manche = une histoire et des questions qui s'enchaînent. tire : combien de manches sont tirées au sort dans la réserve.
   Une question : { q, de, mots, cible, indice } un ou plusieurs mots justes ; { q, idees, n } des phrases ; { q, tri, bon, pq } un fait ou une supposition ;
   { q, ordre, apres } à toucher dans l'ordre (écrit ici dans le bon ordre) ; { q, accord, bonne } des solutions, avec ce que chacune donne à chacun.
   Les textes expliquent, ils ne grondent jamais. */
(function () {
'use strict';
var D = window.Missions;
/* Des mots plus fins. v : le visage qui va avec. */
var N = {
  vexe:        { m: 'vexé', f: 'vexée', v: 'decu', def: 'Être vexé, c’est se sentir blessé par une remarque ou une moquerie.' },
  coupable:    { m: 'coupable', f: 'coupable', v: 'gene', def: 'Se sentir coupable, c’est regretter ce qu’on a fait et avoir envie de réparer.' },
  frustre:     { m: 'frustré', f: 'frustrée', v: 'colere1', def: 'Être frustré, c’est être empêché de faire ce qu’on voulait.' },
  reconnaissant: { m: 'reconnaissant', f: 'reconnaissante', v: 'joie1', def: 'Être reconnaissant, c’est avoir envie de dire merci à quelqu’un.' },
  nostalgique: { m: 'nostalgique', f: 'nostalgique', v: 'tristesse1', def: 'Être nostalgique, c’est penser à un bon moment du passé, avec douceur et un peu de tristesse.' },
  impatient:   { m: 'impatient', f: 'impatiente', v: 'joie1', def: 'Être impatient, c’est trouver que le temps passe trop lentement avant ce qu’on attend.' },
  exclu:       { m: 'exclu', f: 'exclue', v: 'tristesse', def: 'Se sentir exclu, c’est sentir qu’on n’a pas sa place dans le groupe.' },
  trahi:       { m: 'trahi', f: 'trahie', v: 'decu', def: 'Se sentir trahi, c’est être blessé par quelqu’un en qui on avait confiance.' },
  admiratif:   { m: 'admiratif', f: 'admirative', v: 'joie1', def: 'Être admiratif, c’est trouver que quelqu’un est formidable, sans vouloir prendre ce qu’il a.' },
  hesitant:    { m: 'hésitant', f: 'hésitante', v: 'inquiet', def: 'Être hésitant, c’est ne pas arriver à choisir.' }
};
function I(t, pq) { return { t: t, pq: pq }; }                                   // une idée qui ne va pas, et pourquoi
function O(t, pq) { return { t: t, ok: 1, pq: pq }; }                            // une bonne idée
function mot(qui, objet, texte, cible, autres, indice) { return { quis: [qui], objet: objet, texte: texte, etapes: [{ q: 'Quel mot dit le mieux ce qui se passe dans le cœur de {nom} ?', de: 0, mots: [cible].concat(autres), cible: [cible], indice: indice }] }; }
function deux(q, cibles, autres, indice) { return { q: q, de: 0, mots: cibles.concat(autres), cible: cibles, indice: indice }; }
function fait(t, pq) { return { q: t, tri: ['Un fait', 'Une supposition'], bon: 0, pq: pq }; }
function idee(t, pq) { return { q: t, tri: ['Un fait', 'Une supposition'], bon: 1, pq: pq }; }
function ecoute(qui, objet, texte, emo, idees) { return { quis: [qui], emos: [emo], objet: objet, texte: texte, etapes: [{ q: 'Quelle réponse montre qu’on a vraiment écouté ?', idees: idees }] }; }
/* un accord : ce qu'il faut à chacun, et quatre solutions ; s: [au premier, au deuxième] dit si chacun a ce qu'il lui faut */
function accord(quis, objet, texte, besoins, solutions, fin) { return { quis: quis, objet: objet, texte: texte, besoins: besoins, etapes: [{ q: 'Quelle solution donne à chacun ce qu’il lui faut ?', accord: solutions.map(function (x) { return { t: x[0], s: x[1], pq: x[2] }; }) }], fin: fin }; }
function message(qui, objet, emo, texte, parts, fin) { return { quis: [qui], emos: [emo], objet: objet, texte: texte, message: ['Quand…', 'je me sens…', 'parce que…', 'Je te propose…'], etapes: parts.map(function (p, i) { return { q: ['Commence par ce qui s’est passé, sans accuser.', 'Dis ce que tu ressens, toi.', 'Dis ce qui compte pour toi.', 'Finis par une demande claire et possible.'][i], idees: p, phrase: 1 }; }), fin: fin }; }

var M9 = [
  { id: 'nuances', titre: 'Le mot juste', icone: ['zelie', 'gene'], tire: 5,
    savoir: 'Avec un mot précis, les autres te comprennent du premier coup.',
    manches: [
      mot('tom', 'dessin', 'Tom montre son dessin. Un camarade rit : « On dirait un gribouillage ! »', 'vexe', ['coupable', 'impatient', 'admiratif'], 'Ici, c’est une moquerie qui a blessé Tom.'),
      mot('mina', 'livre', 'Mina a accusé son frère d’avoir pris son livre. Elle vient de le retrouver sous son lit.', 'coupable', ['trahi', 'vexe', 'exclu'], 'Ici, c’est Mina qui s’est trompée, et elle voudrait réparer.'),
      mot('bao', 'puzzle', 'Bao allait poser la dernière pièce du puzzle. On l’appelle : il faut partir tout de suite.', 'frustre', ['coupable', 'nostalgique', 'reconnaissant'], 'Ici, on empêche Bao de finir ce qu’il faisait.'),
      mot('nour', 'velo', 'Nour avait crevé. Une voisine qu’elle connaît à peine a passé une heure à réparer son vélo.', 'reconnaissant', ['trahi', 'frustre', 'nostalgique'], 'Ici, quelqu’un a donné de son temps à Nour.'),
      mot('zelie', 'toboggan', 'Zélie passe devant son ancienne école. Elle revoit la cour où elle jouait avec ses premiers amis.', 'nostalgique', ['impatient', 'vexe', 'coupable'], 'Ici, Zélie pense à un bon moment qui est passé.'),
      mot('pilou', 'cadeau', 'Demain, c’est l’anniversaire de Pilou. Il regarde l’heure toutes les cinq minutes.', 'impatient', ['nostalgique', 'coupable', 'trahi'], 'Ici, Pilou attend quelque chose qui n’arrive pas assez vite.'),
      mot('nour', 'equipe', 'À midi, toute la table parle d’une fête. Nour comprend qu’elle est la seule à ne pas être invitée.', 'exclu', ['admiratif', 'coupable', 'reconnaissant'], 'Ici, le groupe a fait quelque chose sans Nour.'),
      mot('tom', 'banc', 'Tom avait confié un secret à son meilleur ami. Le lendemain, toute la classe le connaît.', 'trahi', ['impatient', 'coupable', 'nostalgique'], 'Ici, un ami n’a pas gardé ce que Tom lui avait confié.'),
      mot('bao', 'medaille', 'Une fille de son club nage deux fois plus vite que lui. Bao la regarde et se dit : « Quel travail ! »', 'admiratif', ['trahi', 'exclu', 'frustre'], 'Ici, Bao trouve quelqu’un formidable, et ça lui fait plaisir.'),
      mot('mina', 'ballonfoot', 'Mina peut faire de la danse ou du foot, mais pas les deux. Elle change d’avis toutes les heures.', 'hesitant', ['vexe', 'trahi', 'reconnaissant'], 'Ici, Mina aime les deux, et il faut choisir.')
    ] },
  { id: 'melees', titre: 'Émotions mêlées', icone: ['mina', 'joie1'], tire: 3,
    savoir: 'Quand on démêle ses émotions, on voit que chacune a sa propre raison.',
    manches: [
      { quis: ['mina'], objet: 'valise', texte: 'Mina part une semaine en classe de mer. Elle en rêve depuis un an. Mais elle n’a jamais dormi si longtemps loin de chez elle.',
        etapes: [deux('Mina ressent deux choses. Lesquelles ?', ['impatient', 'inquiet'], ['coupable', 'vexe'], 'Relis : il y a ce dont elle rêve, et ce qui est nouveau pour elle.'),
          { q: 'Qu’est-ce qui la rend inquiète ?', idees: [O('Dormir longtemps loin de chez elle', 'Oui : c’est la partie nouvelle, celle qu’elle ne connaît pas.'), I('Rêver de la mer depuis un an', 'Ça, c’est ce qui la rend impatiente.'), I('Partir avec sa classe', 'Rien dans l’histoire ne dit que sa classe l’inquiète.')] },
          { q: 'Que peut-elle faire de cette inquiétude ?', idees: [O('En parler et glisser une photo dans sa valise', 'L’inquiétude devient plus petite quand on la prépare. L’impatience garde toute sa place.'), I('Ne pas partir du tout', 'Elle perdrait aussi le rêve. L’inquiétude demande à être préparée, pas obéie.'), I('Dire à tous qu’elle n’a peur de rien', 'Cachée, l’inquiétude reste entière, et personne ne peut l’aider.')] }],
        fin: 'Impatiente et inquiète, le même jour : Mina peut écouter les deux.' },
      { quis: ['tom'], objet: 'medaille', texte: 'Tom et son meilleur ami voulaient tous les deux entrer dans l’équipe. Tom est choisi. Son ami ne l’est pas.',
        etapes: [deux('Tom ressent deux choses. Lesquelles ?', ['fier', 'gene'], ['jaloux', 'trahi'], 'Relis : il a réussi, et il pense à son ami.'),
          { q: 'Pourquoi est-il gêné ?', idees: [O('Sa réussite fait de la peine à son ami', 'Oui : la même nouvelle est bonne pour l’un et mauvaise pour l’autre.'), I('Il a triché pour être pris', 'Rien ne le dit : Tom a été choisi, tout simplement.'), I('Il joue moins bien que son ami', 'On ne le sait pas. Ce qui le gêne, c’est la peine de son ami.')] },
          { q: 'Que peut-il dire à son ami ?', idees: [O('« Je suis content, et je suis déçu que tu ne sois pas avec moi. »', 'Il dit les deux, sans mentir. Son ami n’est pas oublié.'), I('« De toute façon, cette équipe est nulle. »', 'Ce n’est pas vrai pour Tom, et son ami le sentira.'), I('« Tu n’avais qu’à mieux jouer. »', 'Cette phrase blesse quelqu’un qui est déjà déçu.')] }],
        fin: 'On peut être fier et penser à l’autre : l’un n’efface pas l’autre.' },
      { quis: ['zelie'], objet: 'carton', texte: 'Zélie déménage dans une maison avec un jardin. Elle aura enfin sa chambre. Mais elle quitte la rue où elle a appris à faire du vélo.',
        etapes: [deux('Zélie ressent deux choses. Lesquelles ?', ['joie', 'nostalgique'], ['vexe', 'exclu'], 'Relis : il y a ce qu’elle va trouver, et ce qu’elle laisse.'),
          { q: 'Qu’est-ce qui la rend nostalgique ?', idees: [O('Les souvenirs de sa rue', 'Oui : la nostalgie regarde vers un bon moment passé.'), I('Le jardin', 'Le jardin, c’est ce qui l’attend. Il la rend joyeuse.'), I('Sa nouvelle chambre', 'Sa chambre est devant elle, pas dans ses souvenirs.')] },
          { q: 'Comment garder les deux ?', idees: [O('Dire au revoir à la rue avant de partir', 'Dire au revoir laisse une place au souvenir, et ouvre la porte à la suite.'), I('Ne plus jamais parler de la rue', 'Un souvenir qu’on range trop vite revient souvent plus fort.'), I('Refuser d’entrer dans la maison', 'Elle perdrait la joie sans retrouver la rue.')] }],
        fin: 'Une joie devant, un souvenir derrière : Zélie garde les deux.' },
      { quis: ['bao'], objet: 'gateau', texte: 'Bao a mangé en cachette la dernière part de gâteau. Elle était délicieuse. Le soir, sa sœur la cherche partout.',
        etapes: [deux('Bao ressent deux choses. Lesquelles ?', ['coupable', 'inquiet'], ['exclu', 'nostalgique'], 'Relis : il regrette quelque chose, et il se demande ce qui va se passer.'),
          { q: 'Qu’est-ce que la culpabilité lui dit de faire ?', idees: [O('Le dire et réparer', 'Oui : la culpabilité sert à ça. Une fois réparé, elle s’en va.'), I('Accuser le chat', 'Un mensonge ajoute une deuxième chose à réparer.'), I('Se répéter qu’il est méchant', 'Il a fait une bêtise ; ça ne fait pas de lui quelqu’un de méchant.')] },
          { q: 'Et son inquiétude, que craint-elle ?', idees: [O('La réaction de sa sœur', 'Oui : elle parle de ce qui va arriver. Plus il attend, plus elle grandit.'), I('Le goût du gâteau', 'Il était délicieux : ce n’est pas ça qui l’inquiète.'), I('Le prix du gâteau', 'L’histoire n’en parle pas.')] }],
        fin: 'Se sentir coupable n’est pas agréable, mais c’est un bon guide pour réparer.' },
      { quis: ['nour'], objet: 'berceau', texte: 'Le grand frère de Nour part étudier dans une autre ville. Elle récupère sa grande chambre, et il lui apprenait tout.',
        etapes: [deux('Nour ressent deux choses. Lesquelles ?', ['tristesse', 'joie'], ['vexe', 'trahi'], 'Relis : elle gagne une chambre, et elle voit partir son frère.'),
          { q: 'Elle se dit : « Je ne devrais pas être contente. » Que lui répondre ?', idees: [O('« Tu peux aimer ta chambre et ton frère. »', 'Oui : être contente de la chambre n’enlève rien à la tristesse de le voir partir.'), I('« C’est vrai, c’est très mal. »', 'Une émotion n’est ni bien ni mal. Ce qu’on fait compte.'), I('« Alors tu n’es pas vraiment triste. »', 'Si : les deux sont vraies en même temps.')] },
          { q: 'Qu’est-ce qui peut aider sa tristesse ?', idees: [O('Choisir un jour pour s’appeler', 'La distance reste, mais le lien aussi.'), I('Fermer la chambre à clé', 'La tristesse ne vient pas de la chambre.'), I('Faire comme s’il n’était pas parti', 'Il est parti. En parler aide plus que faire semblant.')] }],
        fin: 'Nour peut sourire dans sa nouvelle chambre et avoir envie d’appeler son frère.' }
    ] },
  { id: 'pensees', titre: 'Ce que je me raconte', icone: ['nour', 'inquiet'], tire: 3,
    savoir: 'Entre ce qui arrive et ce qu’on ressent, il y a ce qu’on se raconte. On peut vérifier si c’est vrai.',
    manches: [
      { quis: ['tom'], objet: 'banc', texte: 'Dans la rue, Tom dit bonjour à une amie. Elle ne répond pas et continue son chemin.',
        etapes: [{ q: 'Tom pense : « Elle ne veut plus me voir. » Que ressent-il ?', de: 0, mots: ['tristesse', 'soulage', 'fier'], cible: ['tristesse'], indice: 'Avec cette pensée, Tom croit perdre une amie.' },
          { q: 'Et s’il pense : « Elle n’a pas dû m’entendre » ?', de: 0, mots: ['calme', 'trahi', 'coupable'], cible: ['calme'], indice: 'Avec cette pensée, personne n’a voulu blesser personne.' },
          { q: 'Comment savoir quelle pensée est vraie ?', idees: [O('Lui demander demain', 'Oui : une question vaut mieux que cent suppositions.'), I('Choisir la pire, pour être prêt', 'Se préparer au pire rend triste deux fois, et souvent pour rien.'), I('Ne plus lui dire bonjour', 'Tom perdrait peut-être une amie pour un bonjour pas entendu.')] }],
        fin: 'Un seul bonjour sans réponse, deux pensées, deux émotions.' },
      { quis: ['mina'], objet: 'livre', texte: 'La maîtresse rend les contrôles. Mina a eu une mauvaise note.',
        etapes: [{ q: 'Mina pense : « Je suis nulle, je n’y arriverai jamais. » Que ressent-elle ?', de: 0, mots: ['tristesse', 'impatient', 'reconnaissant'], cible: ['tristesse'], indice: 'Cette pensée ferme toutes les portes : « jamais ».' },
          { q: 'Et si elle pense : « Je n’ai pas compris les fractions. Pas encore » ?', de: 0, mots: ['decu', 'trahi', 'jaloux'], cible: ['decu'], indice: 'Elle espérait mieux, mais il reste quelque chose à faire.' },
          { q: 'Pourquoi la deuxième pensée aide-t-elle plus ?', idees: [O('Elle dit quoi travailler', 'Oui : elle est vraie, précise, et elle laisse une suite.'), I('Elle dit que la note est bonne', 'Non : elle reconnaît que la note est mauvaise.'), I('Elle dit que c’est la faute de la maîtresse', 'Non : elle n’accuse personne. Elle cherche ce qui manque.')] }],
        fin: 'Le mot « encore » change tout : pas encore, ce n’est pas jamais.' },
      { quis: ['bao'], objet: 'equipe', texte: 'Bao entre dans la salle. Deux camarades éclatent de rire au même moment.',
        etapes: [{ q: 'Bao pense : « Ils se moquent de moi. » Que ressent-il ?', de: 0, mots: ['vexe', 'nostalgique', 'admiratif'], cible: ['vexe'], indice: 'Avec cette pensée, le rire est contre lui.' },
          { q: 'Que sait-il vraiment ?', idees: [O('Qu’ils ont ri quand il est entré', 'Oui : c’est tout ce qu’il a vu et entendu.'), I('Qu’ils ont ri à cause de lui', 'Il ne l’a pas entendu : c’est lui qui relie les deux.'), I('Qu’ils ne l’aiment pas', 'Un rire ne le dit pas. C’est une supposition.')] },
          { q: 'Que peut-il faire ?', idees: [O('Demander : « Qu’est-ce qui vous fait rire ? »', 'Oui : la réponse est peut-être une bonne blague à partager.'), I('Leur crier dessus', 'S’ils riaient d’autre chose, Bao aura commencé une dispute.'), I('Raconter à tous qu’ils sont méchants', 'Il répandrait une chose dont il n’est pas sûr.')] }],
        fin: 'Avant de se vexer, Bao a vérifié.' },
      { quis: ['nour'], objet: 'lune', texte: 'Ce soir, la maman de Nour a une heure de retard. Son téléphone ne répond pas.',
        etapes: [{ q: 'Nour pense : « Il lui est arrivé quelque chose. » Que ressent-elle ?', de: 0, mots: ['peur', 'vexe', 'fier'], cible: ['peur'], indice: 'Cette pensée imagine un danger.' },
          { q: 'Trouve deux autres explications possibles.', n: 2, idees: [O('Son train a du retard', 'Possible, et ça arrive souvent.'), O('Son téléphone est déchargé', 'Possible aussi : ça explique le silence.'), I('Elle a oublié qu’elle a une fille', 'Ça, on n’y croit pas. Cherche quelque chose qui arrive vraiment.'), I('Elle est partie vivre sur la Lune', 'Drôle, mais ça ne peut pas aider Nour.')] },
          { q: 'Et si l’inquiétude reste ?', idees: [O('Le dire à un adulte près d’elle', 'Oui : un adulte peut appeler, vérifier, et rester avec elle.'), I('Partir seule la chercher dehors', 'Personne ne saurait où est Nour : ce serait dangereux.'), I('Ne rien dire pour ne pas déranger', 'Une inquiétude mérite d’être dite. On ne dérange pas.')] }],
        fin: 'Chercher d’autres explications calme la peur. La partager aussi.' }
    ] },
  { id: 'faits', titre: 'Fait ou supposition ?', icone: ['pilou', 'surprise'], tire: 3,
    savoir: 'Un fait, une caméra pourrait le filmer. Le reste, c’est nous qui l’ajoutons.',
    manches: [
      { quis: ['pilou', 'zelie'], objet: 'gouter', texte: 'Zélie devait venir à 15 h. À 15 h 20, elle n’est pas là. Pilou l’attend avec le goûter.',
        etapes: [fait('« Il est 15 h 20 et Zélie n’est pas arrivée. »', 'Oui : l’horloge et la porte le montrent.'), idee('« Elle s’en fiche de moi. »', 'Oui, une supposition : personne ne peut filmer ce que pense Zélie.'), fait('« On avait dit 15 h. »', 'Oui, un fait : c’est l’heure du rendez-vous.'), idee('« Elle est toujours en retard. »', 'Oui, une supposition : « toujours » exagère presque à chaque fois.')],
        fin: 'Zélie arrive en courant : son bus était en panne !' },
      { quis: ['tom', 'mina'], objet: 'trousse', texte: 'Le stylo de Tom a disparu. Mina était assise à côté de lui. Elle a le même stylo dans la main.',
        etapes: [fait('« Mina a un stylo dans la main. »', 'Oui : tout le monde peut le voir.'), idee('« Mina m’a volé mon stylo. »', 'Oui, une supposition : deux stylos peuvent être pareils.'), idee('« Elle fait semblant de ne pas me voir. »', 'Oui, une supposition : on ne voit pas une intention.'), fait('« Mon stylo n’est plus dans ma trousse. »', 'Oui, un fait : Tom a regardé.')],
        fin: 'Le stylo de Tom était tombé sous la table. Heureusement, il a demandé avant d’accuser.' },
      { quis: ['nour', 'bao'], objet: 'dessin', texte: 'Nour montre son dessin à Bao. Il dit « Mmh » et retourne à son livre.',
        etapes: [idee('« Il déteste mon dessin. »', 'Oui, une supposition : « Mmh » ne dit pas ça.'), fait('« Bao a dit “Mmh”. »', 'Oui : c’est le mot exact qu’il a dit.'), fait('« Il a repris son livre. »', 'Oui : c’est un geste qu’on peut voir.'), idee('« Il se croit meilleur que moi. »', 'Oui, une supposition : Nour devine ce qu’il y a dans sa tête.')],
        fin: 'Bao était au dernier chapitre. Un peu plus tard, il a demandé à revoir le dessin.' },
      { quis: ['zelie', 'tom'], objet: 'ballonfoot', texte: 'Pendant le match, Tom a le ballon. Zélie lève la main, seule devant le but. Tom tire et rate.',
        etapes: [fait('« Tom ne m’a pas fait la passe. »', 'Oui : tout le monde l’a vu.'), idee('« Il pense que je joue mal. »', 'Oui, une supposition : il ne l’a pas dit.'), idee('« Il l’a fait exprès. »', 'Oui, une supposition : il ne l’a peut-être pas vue.'), fait('« J’étais seule et j’ai levé la main. »', 'Oui, un fait : c’est ce que Zélie a fait.')],
        fin: 'Tom ne l’avait pas vue. Ils ont inventé un signal pour la prochaine fois.' }
    ] },
  { id: 'echelle', titre: 'Les mots en escalier', icone: ['bao', 'colere3'], tire: 4,
    savoir: 'Choisir la bonne force, c’est dire vrai : ni trop, ni trop peu.',
    manches: [
      { quis: ['bao'], objet: 'cubes', texte: 'La colère a beaucoup de mots.', etapes: [{ q: 'Touche ces mots de la colère la plus petite à la plus grande.', ordre: ['agacé', 'fâché', 'furieux', 'hors de lui'], apres: 'Agacé, fâché, furieux, hors de lui : la colère monte.' }] },
      { quis: ['nour'], objet: 'orage', texte: 'La peur aussi a son escalier.', etapes: [{ q: 'Touche ces mots de la peur la plus petite à la plus grande.', ordre: ['pas très rassurée', 'inquiète', 'effrayée', 'terrifiée'], apres: 'Pas très rassurée, inquiète, effrayée, terrifiée : la peur monte.' }] },
      { quis: ['zelie'], objet: 'cadeau', texte: 'Et la joie ? Elle peut être toute petite ou immense.', etapes: [{ q: 'Touche ces mots de la joie la plus petite à la plus grande.', ordre: ['satisfaite', 'joyeuse', 'enchantée', 'folle de joie'], apres: 'Satisfaite, joyeuse, enchantée, folle de joie : la joie monte.' }] },
      { quis: ['pilou'], objet: 'pluie', texte: 'La tristesse n’a pas toujours le même poids.', etapes: [{ q: 'Touche ces mots de la tristesse la plus petite à la plus grande.', ordre: ['un peu déçu', 'triste', 'très malheureux', 'désespéré'], apres: 'Un peu déçu, triste, très malheureux, désespéré. Tout en haut de cet escalier, on en parle vite à un adulte.' }] },
      { quis: ['tom'], objet: 'boite', texte: 'Même la surprise a plusieurs marches.', etapes: [{ q: 'Touche ces mots de la surprise la plus petite à la plus grande.', ordre: ['un peu étonné', 'surpris', 'stupéfait'], apres: 'Un peu étonné, surpris, stupéfait : la surprise monte.' }] }
    ] },

  { id: 'vues', titre: 'Dans les yeux de l’autre', icone: ['zelie', 'surprise'], tire: 3,
    savoir: 'Chacun ne voit qu’un morceau de l’histoire. En parlant, on recolle les morceaux.',
    manches: [
      { quis: ['tom', 'nour'], objet: 'gateau', texte: 'Tom range le gâteau dans le placard et sort. Nour le met au frigo pour qu’il reste frais. Tom revient.',
        etapes: [{ q: 'Où Tom va-t-il chercher le gâteau ?', idees: [O('Dans le placard', 'Oui : Tom croit qu’il y est encore. Il n’a pas vu Nour.'), I('Au frigo', 'Toi, tu le sais. Tom, lui, n’était pas là.'), I('Sur la table', 'Personne ne l’a posé là.')] },
          { q: 'Il ne trouve rien et se fâche contre Nour. Qu’est-ce qu’il ne sait pas ?', idees: [O('Qu’elle voulait garder le gâteau frais', 'Oui : il voit le placard vide, pas la bonne intention.'), I('Que le placard est vide', 'Ça, il vient de le voir.'), I('Que c’est lui qui l’avait rangé', 'Il s’en souvient très bien.')] },
          { q: 'Que peut dire Nour ?', idees: [O('« Je l’ai mis au frigo, j’aurais dû te le dire. »', 'Oui : elle donne le morceau qui manquait à Tom.'), I('« Tu ne vois jamais rien ! »', 'Tom ne pouvait pas deviner.'), I('« Cherche encore. »', 'Il ne saura toujours pas ce qui s’est passé.')] }],
        fin: 'Tom ne savait pas, Nour croyait bien faire. Personne n’avait tort.' },
      { quis: ['mina', 'bao'], objet: 'chat', texte: 'Mina adore les chiens. Elle amène le sien chez Bao pour lui faire une belle surprise. Bao recule jusqu’au mur.',
        etapes: [{ q: 'Que ressent Bao ?', de: 1, mots: ['peur', 'admiratif', 'jaloux'], cible: ['peur'], indice: 'Il recule jusqu’au mur : son corps parle pour lui.' },
          { q: 'Qu’est-ce que Mina a cru ?', idees: [O('Que tout le monde aime les chiens comme elle', 'Oui : on croit souvent que les autres sentent comme nous.'), I('Que Bao avait peur des chiens', 'Si elle l’avait su, elle ne l’aurait pas amené.'), I('Que son chien était méchant', 'Elle voulait faire plaisir : elle le trouve gentil.')] },
          { q: 'Que peut faire Mina ?', idees: [O('Éloigner le chien et demander à Bao ce qu’il préfère', 'Oui : elle regarde la situation avec les yeux de Bao.'), I('Dire : « Mais non, il est gentil ! »', 'Le chien est peut-être gentil. La peur de Bao est vraie quand même.'), I('Pousser le chien vers lui pour l’habituer', 'Forcer quelqu’un qui a peur rend la peur plus grande.')] }],
        fin: 'Un cadeau pour l’une, une peur pour l’autre : il fallait demander.' },
      { quis: ['pilou', 'zelie'], objet: 'cubes', texte: 'Pilou range la chambre pour aider. Il défait le grand château de cubes. Zélie y travaillait depuis trois jours.',
        etapes: [{ q: 'Que voulait Pilou ?', idees: [O('Rendre service', 'Oui : son intention était bonne.'), I('Embêter Zélie', 'L’histoire dit qu’il voulait aider.'), I('Garder les cubes pour lui', 'Il les a rangés, il ne les a pas pris.')] },
          { q: 'Que ressent Zélie devant la boîte bien rangée ?', de: 1, mots: ['colere', 'reconnaissant', 'soulage'], cible: ['colere'], indice: 'Trois jours de travail ont disparu.' },
          { q: 'Une bonne intention suffit-elle ?', idees: [O('Non : il faut aussi voir l’effet sur l’autre', 'Oui : on peut vouloir aider et faire de la peine. Alors on répare.'), I('Oui : Zélie n’a pas le droit d’être fâchée', 'Sa colère est vraie, même si Pilou voulait aider.'), I('Non : donc Pilou est méchant', 'Se tromper n’est pas être méchant.')] }],
        fin: 'Pilou a dit pardon, et ils ont rebâti le château à deux.' },
      { quis: ['nour', 'tom'], objet: 'ballon', texte: 'Nour ne parle plus à Tom depuis ce matin. Tom croit qu’elle est fâchée. En fait, le grand-père de Nour est à l’hôpital.',
        etapes: [{ q: 'Que ressent Nour ?', de: 0, mots: ['inquiet', 'vexe', 'jaloux'], cible: ['inquiet'], indice: 'Elle pense à son grand-père.' },
          { q: 'Que croit Tom ?', idees: [O('Que Nour lui en veut', 'Oui : il explique le silence avec ce qu’il sait.'), I('Que le grand-père de Nour est malade', 'Il ne le sait pas : personne ne le lui a dit.'), I('Que Nour a perdu sa voix', 'Il pense à une dispute, pas à sa voix.')] },
          { q: 'Que peut dire Tom ?', idees: [O('« Tu as l’air soucieuse. Je suis là si tu veux. »', 'Oui : il dit ce qu’il voit, sans forcer.'), I('« Puisque tu boudes, moi aussi ! »', 'Il répondrait à une dispute qui n’existe pas.'), I('« Dis-moi tout de suite ce que tu as ! »', 'On peut proposer d’écouter, pas obliger à parler.')] }],
        fin: 'Le silence de Nour ne parlait pas de Tom.' },
      { quis: ['bao', 'mina'], objet: 'de', texte: 'Bao et Mina finissent un jeu. Mina gagne et saute de joie. Bao quitte la table sans un mot.',
        etapes: [{ q: 'Que ressent Bao ?', de: 0, mots: ['decu', 'reconnaissant', 'coupable'], cible: ['decu'], indice: 'Il espérait gagner.' },
          { q: 'Mina pense : « Il est mauvais joueur. » Que voit-elle vraiment ?', idees: [O('Que Bao est parti sans parler', 'Oui. Le reste, c’est elle qui l’ajoute.'), I('Que Bao ne veut plus être son ami', 'Partir de la table ne dit pas ça.'), I('Que Bao est jaloux d’elle', 'Elle le devine : elle ne le voit pas.')] },
          { q: 'Qu’est-ce qui aiderait les deux ?', idees: [O('Mina attend un peu, puis propose une revanche', 'Oui : Bao a le temps de se calmer, et Mina garde sa joie.'), I('Mina fait semblant d’avoir perdu', 'Sa victoire est vraie. Mentir n’aide pas Bao.'), I('Mina rejoue sa danse devant lui', 'Sa joie est permise, mais là, elle appuie où ça fait mal.')] }],
        fin: 'On peut être content de gagner et délicat avec celui qui a perdu.' }
    ] },
  { id: 'ecoute', titre: 'L’art d’écouter', icone: ['tom', 'soulage'], tire: 4,
    savoir: 'Écouter, c’est redire ce qu’on a compris avant de donner un conseil.',
    manches: [
      ecoute('zelie', 'panier', 'Zélie dit : « Depuis que mon chat est mort, la maison est vide. »', 'tristesse', [O('« Il te manque beaucoup. »', 'Oui : tu as mis des mots sur ce qu’elle ressent. Elle peut continuer.'), I('« Tu en auras un autre ! »', 'C’est gentil, mais un chat ne remplace pas un ami. Elle parlait de lui.'), I('« Moi, mon poisson est mort aussi. »', 'Là, on parle de toi. Plus tard, peut-être.'), I('« Il ne faut pas être triste. »', 'Elle a le droit d’être triste, et elle a besoin d’être entendue.')]),
      ecoute('bao', 'livre', 'Bao dit : « J’ai travaillé tout le week-end et j’ai quand même tout raté. »', 'decu', [O('« Tu as fait beaucoup d’efforts, et tu es déçu. »', 'Oui : l’effort et l’émotion, tu as entendu les deux.'), I('« Tu n’as pas assez travaillé. »', 'Il vient de dire le contraire.'), I('« Ce n’est qu’un contrôle. »', 'Pour lui, c’est important aujourd’hui.'), I('« La prochaine fois, fais des fiches. »', 'Un conseil peut venir après. D’abord, il a besoin d’être entendu.')]),
      ecoute('nour', 'equipe', 'Nour dit : « Je ne veux plus aller au judo. Ils rient quand je tombe. »', 'gene', [O('« Leurs rires te font mal, c’est ça ? »', 'Oui : tu vérifies que tu as bien compris. Elle peut dire oui, ou corriger.'), I('« Tu ne veux plus faire de sport ? »', 'Ce n’est pas le sport qui la gêne : ce sont les rires.'), I('« Arrête de tomber, alors ! »', 'Au judo, on apprend en tombant. Et ça ne parle pas de sa peine.'), I('« Tu exagères. »', 'Tu n’étais pas à sa place. Pour elle, c’est vrai.')]),
      ecoute('tom', 'berceau', 'Tom dit : « Chez moi, on ne parle plus que du bébé. »', 'jaloux', [O('« Tu aimerais qu’on s’occupe de toi aussi. »', 'Oui : derrière sa phrase, il y a un besoin. Tu l’as trouvé.'), I('« Tu n’aimes pas ta petite sœur. »', 'Il ne l’a pas dit. Vouloir sa place n’empêche pas d’aimer.'), I('« Tu es grand, maintenant. »', 'Les grands aussi ont besoin d’attention.'), I('« Les bébés, ça pleure tout le temps. »', 'C’est vrai, mais Tom parlait de lui.')]),
      ecoute('mina', 'valise', 'Mina dit : « Demain, je change d’école. Je ne connais personne. »', 'inquiet', [O('« Tu te demandes si tu vas te faire des amis ? »', 'Oui : tu proposes un mot pour son souci, et elle peut répondre.'), I('« Mais non, tout ira bien ! »', 'On veut la rassurer, mais son souci n’a pas été entendu.'), I('« Tu as de la chance, moi j’aimerais bien. »', 'Elle, elle est inquiète. Parle d’abord d’elle.'), I('« Tu n’as qu’à être gentille. »', 'Ça a l’air simple. Elle a surtout besoin de dire ce qui l’inquiète.')]),
      ecoute('pilou', 'dessin', 'Pilou dit : « J’ai montré mon histoire. Personne n’a rien dit. »', 'decu', [O('« Tu espérais qu’on t’en parle. »', 'Oui : tu as entendu ce qu’il attendait.'), I('« Elle était sûrement nulle. »', 'Personne ne l’a dit, et ça blesse.'), I('« Écris-en une autre. »', 'Peut-être plus tard. Là, il parle de celle-ci.'), I('« Il faut crier plus fort. »', 'Il ne parlait pas du bruit, mais de l’intérêt des autres.')])
    ] },
  { id: 'message', titre: 'Le message clair', icone: ['nour', 'fier'], tire: 3,
    savoir: 'Quand… je me sens… parce que… je te propose… : quatre morceaux pour parler sans blesser.',
    manches: [
      message('tom', 'trousse', 'colere', 'Une camarade prend sans arrêt les crayons de Tom sans demander. Tom en a assez.', [
        [O('Quand tu prends mes crayons sans demander,', 'Oui : un fait précis, qu’elle peut reconnaître.'), I('Quand tu es une voleuse,', 'Une insulte ferme les oreilles. Dis le geste, pas ce qu’elle « est ».'), I('Quand tu fais toujours tout de travers,', '« Toujours » et « tout » : elle va se défendre, pas écouter.')],
        [O('je me sens agacé,', 'Oui : une émotion, la tienne.'), I('je sens que tu te moques de moi,', 'Ça commence par « je », mais ça parle d’elle.'), I('tu m’énerves,', 'Ici, c’est « tu » qui commande. Dis ce que toi, tu ressens.')],
        [O('parce que j’en ai besoin pour travailler.', 'Oui : elle comprend ce qui compte pour toi.'), I('parce que tu ne penses qu’à toi.', 'On repart vers elle. Qu’est-ce qui compte pour toi ?'), I('parce que tout le monde le dit.', 'Les autres n’ont rien à faire dans ton message.')],
        [O('Je te propose de me demander avant.', 'Oui : c’est clair, et elle peut le faire dès aujourd’hui.'), I('Je te propose de changer de caractère.', 'Personne ne peut faire ça demain matin.'), I('Je te propose de ne plus jamais me parler.', 'Ça coupe tout. Tu voulais juste garder tes crayons.')]
      ], 'Quatre morceaux, aucune insulte : sa camarade peut répondre oui.'),
      message('mina', 'livre', 'tristesse', 'Le meilleur ami de Mina a raconté à tous qu’elle a peur du noir.', [
        [O('Quand tu racontes mon secret aux autres,', 'Oui : un fait, dit simplement.'), I('Quand tu trahis tout le monde,', '« Tout le monde », c’est trop. Il s’agit d’un secret, le tien.'), I('Quand tu es méchant,', 'Ça le juge, lui. Dis plutôt ce qu’il a fait.')],
        [O('je me sens blessée,', 'Oui : c’est ce que tu ressens.'), I('tu me fais honte exprès,', 'Tu ne sais pas s’il l’a fait exprès. Parle de toi.'), I('je sens que tu es jaloux,', 'Ça parle de lui. Et toi, que ressens-tu ?')],
        [O('parce que j’avais confiance en toi.', 'Oui : voilà ce qui compte pour toi.'), I('parce que tu parles trop.', 'C’est encore un reproche. Qu’est-ce qui était important ?'), I('parce que c’est la loi.', 'Il n’y a pas de loi ici, mais il y a une amitié.')],
        [O('Je te propose de me demander avant d’en parler.', 'Oui : une demande simple, pour la suite.'), I('Je te propose de remonter le temps.', 'Impossible ! Demande quelque chose qu’il peut faire.'), I('Je vais dire tous tes secrets.', 'Une menace ne répare rien. Que veux-tu pour la suite ?')]
      ], 'Son ami ne savait pas que c’était si important. Maintenant, il le sait.'),
      message('bao', 'ballonfoot', 'decu', 'Chaque fois, les autres commencent la partie sans attendre Bao, qui range encore le matériel.', [
        [O('Quand vous commencez pendant que je range,', 'Oui : on voit la scène.'), I('Quand vous êtes égoïstes,', 'C’est une étiquette. Décris la scène.'), I('Quand vous me détestez,', 'Tu le supposes. Qu’est-ce qu’ils font, exactement ?')],
        [O('je me sens mis de côté,', 'Oui : ils peuvent enfin le savoir.'), I('vous me laissez tomber,', 'Commence par « je me sens ».'), I('je sens que vous le faites exprès,', 'C’est une supposition, pas une émotion.')],
        [O('parce que j’aimerais jouer dès le début.', 'Oui : ton envie est claire.'), I('parce que je joue mieux que vous.', 'Se comparer ouvre une autre dispute.'), I('parce que vous êtes comme ça.', 'Ça ne dit pas ce que tu voudrais.')],
        [O('Je vous propose de ranger tous ensemble.', 'Oui : à plusieurs, ça va vite, et tout le monde joue.'), I('Je vous propose de faire des efforts.', 'Lesquels ? Une demande précise a plus de chances.'), I('Débrouillez-vous sans moi.', 'Tu perdrais la partie, toi aussi.')]
      ], 'Ils ont rangé en deux minutes, et Bao a joué dès le début.'),
      message('zelie', 'lune', 'colere1', 'Le frère de Zélie écoute sa musique très fort le soir. Elle n’arrive pas à dormir.', [
        [O('Quand ta musique est forte après 21 h,', 'Oui : le moment et le fait.'), I('Quand tu fais n’importe quoi,', 'Il ne saura pas de quoi tu parles.'), I('Quand tu écoutes ta musique horrible,', 'Ses goûts ne sont pas le problème.')],
        [O('je me sens fatiguée et énervée,', 'Oui : deux mots, et tout est dit.'), I('je sens que tu t’en fiches,', 'Tu devines sa pensée. Dis la tienne.'), I('tu es insupportable,', 'Il va répondre sur le même ton.')],
        [O('parce que j’ai besoin de dormir.', 'Oui : personne ne peut dire le contraire.'), I('parce que c’est moi qui décide.', 'C’est votre maison à tous les deux.'), I('parce que tu es bête.', 'Une insulte efface tout le reste du message.')],
        [O('Je te propose de mettre un casque.', 'Oui : tu dors, et il garde sa musique.'), I('Je te propose de jeter ton enceinte.', 'C’est trop : il n’a aucune raison de dire oui.'), I('Je te propose d’être sympa.', 'Trop vague. Que peut-il faire, exactement ?')]
      ], 'Son frère a mis son casque. Il ne savait pas qu’on l’entendait autant.')
    ] },
  { id: 'accord', titre: 'Trouver un accord', icone: ['bao', 'joie'], tire: 4,
    savoir: 'Derrière deux envies contraires, il y a souvent deux besoins qui peuvent aller ensemble.',
    manches: [
      accord(['tom', 'nour'], 'gateau', 'Il reste une orange. Tom et Nour la veulent tous les deux.', ['Le jus, pour boire', 'La peau, pour un gâteau'], [
        ['Tom presse l’orange, Nour râpe la peau', [1, 1], 'Chacun a tout ce qu’il voulait ! Il suffisait de demander pourquoi.'], ['Couper l’orange en deux', [0, 0], 'Ça paraît juste, mais chacun n’a que la moitié de ce qu’il lui faut.'], ['Donner l’orange à Tom', [1, 0], 'Tom a son jus, Nour n’a rien pour son gâteau.'], ['Jeter l’orange : plus de dispute', [0, 0], 'Plus de dispute, mais plus d’orange non plus.']], 'La question magique : « Pourquoi le veux-tu ? »'),
      accord(['mina', 'bao'], 'livre', 'Mina et Bao partagent la même chambre. Il est 20 h.', ['Lire jusqu’à 21 h', 'Dormir dans le noir'], [
        ['Mina lit au salon jusqu’à 21 h', [1, 1], 'Mina lit, Bao dort dans le noir. Chacun a ce qu’il lui faut.'], ['Mina lit avec la grande lumière', [1, 0], 'Bao ne peut pas dormir dans le noir.'], ['On éteint tout à 20 h', [0, 1], 'Bao dort, mais Mina n’a pas lu.'], ['On éteint à 20 h 30', [0, 0], 'Mina lit trop peu, et Bao attend. Un accord au milieu n’est pas toujours le meilleur.']], 'Changer de lieu a tout réglé.'),
      accord(['zelie', 'pilou'], 'ballonfoot', 'Une seule heure de jeu, un seul terrain.', ['Jouer au ballon au moins 30 minutes', 'Jouer à la corde au moins 20 minutes'], [
        ['40 minutes de ballon, puis 20 de corde', [1, 1], '40 et 20 font 60 minutes : tout tient dans une heure.'], ['50 minutes de ballon, puis 10 de corde', [1, 0], '10 minutes de corde : Pilou en voulait au moins 20.'], ['20 minutes de ballon, puis 40 de corde', [0, 1], '20 minutes de ballon : Zélie en voulait au moins 30.'], ['Se disputer 45 minutes, puis jouer 15', [0, 0], 'Il ne reste que 15 minutes pour tout le monde.']], 'Avec des nombres, on peut vérifier si l’accord tient.'),
      accord(['nour', 'tom'], 'chat', 'La classe adopte un animal. Nour et Tom ne sont pas d’accord.', ['Un animal qu’on peut caresser', 'Pas de poils : il est allergique'], [
        ['Une tortue', [1, 1], 'On peut caresser sa carapace, et elle n’a pas de poils.'], ['Un lapin', [1, 0], 'Il est doux, mais ses poils rendraient Tom malade.'], ['Un poisson rouge', [0, 1], 'Pas de poils, mais on ne caresse pas un poisson.'], ['Un hamster dans une cage fermée', [0, 0], 'On ne le caresse pas, et il a des poils quand même.']], 'Une allergie, ça ne se discute pas. Tout le reste, si.'),
      accord(['bao', 'zelie'], 'cadeau', 'Bao et Zélie ont 20 € pour le cadeau de leur maîtresse.', ['Quelque chose fait à la main', 'Quelque chose qui dure longtemps'], [
        ['Un pot peint par la classe, avec une plante', [1, 1], 'Peint à la main, et la plante peut vivre des années.'], ['Un gâteau maison', [1, 0], 'Fait à la main, mais demain il n’en restera rien.'], ['Un stylo du magasin', [0, 1], 'Il dure, mais personne ne l’a fabriqué.'], ['Un bouquet acheté', [0, 0], 'Ni fait à la main, ni fait pour durer.']], 'Deux envies différentes, un seul cadeau encore meilleur.'),
      accord(['pilou', 'mina'], 'toboggan', 'Pilou et Mina choisissent la sortie de samedi.', ['Être dehors', 'Être rentrée avant 16 h'], [
        ['Un pique-nique au parc, de 12 h à 15 h', [1, 1], 'Dehors, et rentrés à 15 h : les deux sont contents.'], ['Le cinéma, de 13 h à 15 h', [0, 1], 'Rentrés à temps, mais enfermés.'], ['Le lac, de 14 h à 18 h', [1, 0], 'Dehors, mais Mina rentrerait trop tard.'], ['Le musée, de 15 h à 17 h', [0, 0], 'Enfermés, et rentrés trop tard.']], 'Ils ont d’abord dit ce qui comptait, puis cherché.'),
      accord(['tom', 'zelie'], 'gouter', 'Tom et Zélie organisent le goûter de la classe.', ['Du sucré', 'Sans lait : une élève n’en supporte pas'], [
        ['Une salade de fruits', [1, 1], 'Sucrée, et sans une goutte de lait.'], ['Des crêpes au lait', [1, 0], 'Sucrées, mais une élève ne pourrait rien manger.'], ['Des bâtons de carotte et du sel', [0, 1], 'Sans lait, mais ce n’est pas le goûter sucré de Tom.'], ['Une assiette de fromages', [0, 0], 'Ni sucrée, ni sans lait.']], 'Un bon accord n’oublie personne, même ceux qui ne parlent pas.')
    ] },
  { id: 'mediateur', titre: 'Le médiateur', icone: ['mina', 'repos'], tire: 3, fixe: 1,
    savoir: 'Un médiateur ne donne pas raison à l’un ou à l’autre : il aide chacun à parler, puis à trouver. Si quelqu’un est en danger, on appelle un adulte.',
    manches: [
      { quis: ['tom', 'zelie'], emos: ['colere', 'colere'], objet: 'corde', texte: 'Tom et Zélie se disputent. Mina va les aider. Dans quel ordre ?',
        etapes: [{ q: 'Touche les étapes dans l’ordre.', ordre: ['On se calme un moment', 'Chacun raconte, l’autre écoute', 'Chacun dit ce dont il a besoin', 'On cherche plusieurs idées', 'On choisit ensemble et on essaie'], apres: 'On se calme, on raconte, on dit ses besoins, on cherche, on choisit.' }] },
      { quis: ['tom', 'zelie'], emos: ['colere', 'tristesse'], objet: 'corde', texte: 'Tom dit : « Elle garde la corde depuis le début ! » Zélie dit : « Il me l’a arrachée des mains ! »',
        etapes: [{ q: 'Que dit Mina pour commencer ?', idees: [O('« Chacun va raconter, sans être coupé. »', 'Oui : chacun saura qu’il aura son tour.'), I('« Tom a raison. »', 'Un médiateur ne choisit pas un camp.'), I('« Arrêtez, c’est ridicule. »', 'Pour eux, c’est important. Ils ont besoin d’être entendus.')] },
          { q: 'De quoi Tom a-t-il besoin ?', idees: [O('D’avoir son tour', 'Oui : il attend depuis le début.'), I('De punir Zélie', 'Une punition ne lui donnerait pas la corde.'), I('D’avoir la plus belle corde', 'Il n’a pas parlé de ça.')] },
          { q: 'Et Zélie ?', idees: [O('Qu’on lui demande, au lieu d’arracher', 'Oui : ce qui l’a blessée, c’est la façon de faire.'), I('De garder la corde toute la vie', 'Elle ne l’a pas dit.'), I('Que Tom s’en aille', 'Elle veut être respectée, pas rester seule.')] },
          { q: 'Trouve deux idées qui vont aux deux.', n: 2, idees: [O('Dix sauts chacun, puis on échange', 'Tom a son tour, et on n’arrache plus rien.'), O('Deux tournent la corde, un saute, et on change', 'Avec Mina, ils sont trois : tout le monde joue.'), I('Zélie garde la corde aujourd’hui', 'Tom n’a toujours pas son tour.'), I('Mina confisque la corde', 'Personne n’a ce dont il a besoin.')] }],
        fin: 'Mina n’a rien décidé : ce sont Tom et Zélie qui ont trouvé.' },
      { quis: ['bao', 'pilou'], emos: ['tristesse', 'gene'], objet: 'gouter', texte: 'Depuis deux semaines, un grand prend chaque jour le goûter de Bao et le menace. Pilou le découvre.',
        etapes: [{ q: 'Est-ce une dispute comme les autres ?', idees: [O('Non : ça se répète, et Bao est menacé', 'Oui. Quand ça se répète et que l’un a peur de l’autre, c’est du harcèlement.'), I('Oui : ils n’ont qu’à partager', 'Bao ne se dispute pas : on lui prend, et on lui fait peur.'), I('Oui : ça passera tout seul', 'Deux semaines déjà. Sans aide, ça continue souvent.')] },
          { q: 'Que fait Pilou ?', idees: [O('Il va voir un adulte avec Bao', 'Oui : ici, on ne cherche pas un accord. On protège.'), I('Il propose une réunion avec le grand', 'Bao aurait encore plus peur. Un médiateur ne suffit pas ici.'), I('Il promet de garder le secret', 'Un secret qui fait mal, on ne le garde pas.')] },
          { q: 'Et si le premier adulte n’entend pas ?', idees: [O('En parler à un autre, jusqu’à être aidé', 'Oui : un parent, un maître, une infirmière. On continue jusqu’à ce que ça s’arrête.'), I('Abandonner', 'Bao mérite d’être aidé. Un autre adulte entendra.'), I('Prendre le goûter du grand', 'Se venger mettrait Bao en danger.')] }],
        fin: 'Pilou a bien fait la différence : une dispute se règle à deux, un danger se dit à un adulte.' }
    ] }
];
M9.forEach(function (d) { d.jeu = 'suite'; d.manches.forEach(function (m) { m.etapes.forEach(function (e) { if (e.accord) e.accord.forEach(function (s) { s.ok = s.s.every(Boolean) ? 1 : 0; }); }); }); });
D.NUANCES = N; D.NUANCES.calme = { m: 'calme', f: 'calme', v: 'calme', def: 'Être calme, c’est n’avoir rien qui pèse ni qui bout en soi.' };
D.M[9] = M9; D.CHEMINS[9] = ['Le chemin des nuances', 'Le chemin des accords'];
})();
