/* Les deux côtés — huit histoires, vécues d'un côté puis de l'autre.
   Rien n'est noté : ni bonne ni mauvaise réponse, ni points. On essaie, on voit l'effet, on revient, on essaie autrement.
   Une histoire : { id, titre, tout: 1 si elle est toute simple, lieu, meubles, couv: scène de couverture,
     a, b : les deux côtés, { qui, pas: [étapes], devine: { q, c: [{ t, i }] , vrai } } ; « devine » se pose à la fin de ce côté, s'il est joué en premier, et parle de l'autre ;
     ensemble: [{ s, t?, a: [pensée, dessin], b: [pensée, dessin] }] : les mêmes instants, avec les deux pensées ;
     suite: { q, s, c } , fin: { t, s }, vrai: { t, i, plus? } }
   Une étape : { t: ce qui se passe, p: ce que je pense, i: dessin de la pensée, s: scène }
     ou { regarde: question, s, c: [{ x, y, n: nom, t }] } ou { essaie: question, s, c: [{ t, i, dit, s }] }
   Une scène : { v: [gauche, largeur], g: [[qui, x, visage, { pose, t, tient, y, z }]], o: [[objet, x, bas, taille]] (d : devant), chien: [x, taille, monstre], dit: [qui, ligne, ligne] } */
(function () {
'use strict';
function sc(base, plus) { var r = {}, k; for (k in base) r[k] = base[k]; for (k in plus) r[k] = plus[k]; return r; }
var L = [];

/* ---------------------------------------------------------------- 1. Le château par terre (frère et sœur, un objet cassé) */
(function () {
  var ko = { v: [270, 600], g: [['oscar', 420, 'colere1', { t: 1 }], ['lila', 690, 'peur', { pose: 'dos', t: -1 }]], o: [['ruines', 560, 446, 130]] };
  var kl = sc(ko, { v: [330, 570], g: [['oscar', 440, 'colere', { t: 1, z: 1.12 }], ['lila', 700, 'inquiet', { pose: 'dos', t: -1 }]] });
  L.push({ id: 'chateau', titre: 'Le château par terre', tout: 1, lieu: 'chambre', meubles: [['coffre', 226]],
    couv: { v: [300, 560], g: [['oscar', 420, 'surprise', { t: 1 }], ['lila', 700, 'peur', { pose: 'dos', t: -1 }]], o: [['ruines', 560, 446, 130]] },
    a: { qui: 'oscar', pas: [
      { t: 'Tu es Oscar. Tu construis ce château depuis ce matin.', p: 'Il ne manque que le drapeau, tout en haut !', i: 'drapeau', s: { v: [290, 580], g: [['oscar', 430, 'fier', { t: 1 }]], o: [['chateau', 610, 446, 190]] } },
      { t: 'Tu vas chercher le drapeau dans ton coffre. Soudain, derrière toi : badaboum !', p: 'Qu’est-ce que c’était ?', i: 'question', s: { v: [40, 560], g: [['oscar', 370, 'surprise', { t: 1 }]], o: [['drapeau', 268, 400, 80]] } },
      { t: 'Le château est par terre. Lila, ta petite sœur, est juste à côté.', p: 'Elle l’a fait exprès, c’est sûr !', i: 'ruines', s: ko },
      { regarde: 'Avant de parler, où veux-tu regarder ?', s: ko, c: [
        { x: 690, y: 262, n: 'Le visage de Lila', t: 'Ses yeux sont tout ronds. Elle ne rit pas du tout.' },
        { x: 730, y: 352, n: 'Les mains de Lila', t: 'Elle cache quelque chose derrière son dos. On voit dépasser un bout jaune.' },
        { x: 560, y: 420, n: 'Les cubes', t: 'Aucun cube n’est cassé. Ils sont tombés, c’est tout.' }] },
      { essaie: 'Que fais-tu ?', s: ko, c: [
        { t: 'Crier : « Tu casses tout ! »', i: 'crier', dit: 'Lila sursaute et se met à pleurer. Elle ne peut plus rien expliquer du tout.', s: sc(ko, { g: [['oscar', 420, 'colere3', { t: 1 }], ['lila', 700, 'tristesse3', { t: -1 }]] }) },
        { t: 'Demander : « Que s’est-il passé ? »', i: 'question', dit: 'Lila renifle. « C’était… pour ton château. » Et elle montre une oreille jaune.', s: sc(ko, { g: [['oscar', 420, 'surprise', { t: 1, pose: 'bas' }], ['lila', 690, 'gene', { pose: 'tient', tient: 'girafe', taille: 80, t: -1 }]] }) },
        { t: 'Souffler un grand coup d’abord', i: 'souffle', dit: 'Pfffff… La colère est encore là, mais elle est redevenue plus petite que toi.', s: sc(ko, { g: [['oscar', 420, 'soulage', { t: 1 }], ['lila', 690, 'inquiet', { pose: 'dos', t: -1 }]] }) }] }],
      devine: { q: 'À ton avis, que voulait faire Lila ?', c: [{ t: 'Tout casser', i: 'ruines' }, { t: 'Prendre des cubes', i: 'cubes' }, { t: 'Ajouter quelque chose', i: 'cadeau' }], vrai: 'Lila voulait offrir une reine au château : sa girafe.' } },
    b: { qui: 'lila', pas: [
      { t: 'Tu es Lila. Ton grand frère cherche dans son coffre. Et toi, tu es devant son château.', p: 'C’est le plus beau château du monde !', i: 'coeur', s: { v: [330, 570], g: [['lila', 720, 'joie', { t: -1 }]], o: [['chateau', 520, 446, 285]] } },
      { t: 'Mais il est vide. Alors tu as une idée : ta girafe sera la reine.', p: 'Une reine avec un long cou, pour voir venir les dragons.', i: 'reine', s: { v: [330, 570], g: [['lila', 720, 'fier', { pose: 'tient', tient: 'girafe', taille: 86, t: -1 }]], o: [['chateau', 520, 446, 285]] } },
      { essaie: 'Comment poser la girafe tout en haut ?', s: { v: [330, 570], g: [['lila', 690, 'joie1', { pose: 'leve', tient: 'girafe', taille: 80, t: -1 }]], o: [['chateau', 520, 446, 285]] }, c: [
        { t: 'Sur la pointe des pieds', i: 'chaussure', dit: 'Encore un peu… encore un tout petit peu… Badaboum !', s: { v: [330, 570], g: [['lila', 720, 'surprise', { t: -1 }]], o: [['ruines', 540, 446, 200], ['girafe', 610, 420, 80]] } },
        { t: 'En montant sur un coussin', i: 'coussin', dit: 'Le coussin trouve que c’est le moment d’aller se promener. Badaboum !', s: { v: [330, 570], g: [['lila', 730, 'surprise', { t: -1, y: 426 }]], o: [['ruines', 530, 446, 200], ['girafe', 600, 416, 80], ['coussin', 730, 452, 84]] } },
        { t: 'En sautant comme une grenouille', i: 'partir', dit: 'Un, deux, trois… Tu sautes très bien. Le château, beaucoup moins. Badaboum !', s: { v: [330, 570], g: [['lila', 710, 'surprise', { t: -1, y: 408 }]], o: [['ruines', 530, 446, 200], ['girafe', 610, 420, 80]] } }] },
      { t: 'Oscar arrive. Il a des sourcils de dragon. Vite, tu caches la girafe dans ton dos.', p: 'Je voulais lui faire une surprise. Mais les mots restent coincés.', i: 'reine', s: kl },
      { essaie: 'Que fais-tu ?', s: kl, c: [
        { t: 'Lui montrer la girafe', i: 'girafe', dit: 'Oscar regarde la girafe. Puis le château. Ses sourcils redescendent un peu.', s: sc(kl, { g: [['oscar', 440, 'surprise', { t: 1, pose: 'bas', z: 1.12 }], ['lila', 700, 'gene', { pose: 'tient', tient: 'girafe', taille: 80, t: -1 }]] }) },
        { t: 'Partir en courant', i: 'partir', dit: 'Oscar se retrouve tout seul avec ses cubes et sa colère. Tu peux encore revenir.', s: sc(kl, { v: [330, 570], g: [['oscar', 440, 'colere1', { t: 1, z: 1.12 }], ['lila', 840, 'peur', { t: 1, court: 1 }]] }) },
        { t: 'Dire : « C’était pour toi »', i: 'coeur', dit: 'C’est une toute petite phrase, dite tout bas. Mais Oscar l’a entendue.', s: sc(kl, { g: [['oscar', 440, 'neutre', { t: 1, z: 1.12 }], ['lila', 700, 'inquiet', { t: -1, pose: 'joint' }]] }) }] }],
      devine: { q: 'À ton avis, que pense Oscar ?', c: [{ t: '« Elle l’a fait exprès »', i: 'ruines' }, { t: '« Quelle belle girafe »', i: 'girafe' }, { t: '« J’ai faim »', i: 'gouter' }], vrai: 'Oscar croyait que Lila l’avait fait exprès. Il n’avait vu que la fin.' } },
    ensemble: [
      { t: 'Avant le badaboum', s: { v: [210, 690], g: [['oscar', 340, 'joie1', { t: -1 }], ['lila', 760, 'joie', { t: -1 }]], o: [['drapeau', 268, 400, 80], ['chateau', 580, 446, 220]] }, a: ['Vite, un drapeau pour le château !', 'drapeau'], b: ['Vite, une reine pour le château !', 'reine'] },
      { t: 'Juste après', s: { v: [210, 690], g: [['oscar', 380, 'colere', { t: 1 }], ['lila', 720, 'peur', { pose: 'dos', t: -1 }]], o: [['ruines', 556, 446, 170]] }, a: ['Elle a cassé mon château.', 'ruines'], b: ['J’ai cassé ma surprise.', 'cadeau'] },
      { t: 'Le grand silence', s: { v: [210, 690], g: [['oscar', 380, 'colere1', { t: 1 }], ['lila', 720, 'gene', { pose: 'dos', t: 1 }]], o: [['ruines', 556, 446, 170]] }, a: ['Elle ne me demande même pas pardon !', 'stop'], b: ['J’ai trop peur pour dire pardon.', 'silence'] }],
    suite: { q: 'Et maintenant, que peuvent-ils faire ?', s: { v: [250, 620], g: [['oscar', 410, 'neutre', { t: 1 }], ['lila', 700, 'gene', { pose: 'tient', tient: 'girafe', taille: 80, t: -1 }]], o: [['ruines', 556, 446, 130]] }, c: [
      { t: 'Reconstruire à deux', i: 'cubes', dit: 'Lila tend les cubes, Oscar les pose. À deux, ça va plus vite, et c’est beaucoup plus bavard.', s: { v: [250, 620], g: [['oscar', 410, 'joie1', { t: 1, pose: 'tend' }], ['lila', 720, 'joie', { t: -1 }]], o: [['ruines', 580, 446, 130]] } },
      { t: 'Se demander pardon', i: 'coeur', dit: '« Pardon, j’ai cru que c’était exprès. » « Pardon pour les murs. » Même la girafe s’incline.', s: { v: [250, 620], g: [['oscar', 420, 'soulage', { t: 1 }], ['lila', 700, 'joie1', { pose: 'tient', tient: 'girafe', taille: 80, t: -1 }]], o: [['ruines', 556, 446, 130]] } },
      { t: 'Attendre que la colère passe', i: 'sablier', dit: 'Lila laisse Oscar tranquille un moment. Quand elle revient, il a déjà trié les cubes par couleur.', s: { v: [250, 620], g: [['oscar', 420, 'repos', { t: 1 }], ['lila', 760, 'joie1', { t: -1 }]], o: [['cubes', 566, 446, 90]] } }] },
    fin: { t: 'Le nouveau château a un trou dans le toit. C’est exprès : c’est pour le cou de la reine.', s: { v: [250, 620], g: [['oscar', 400, 'joie3', { t: 1 }], ['lila', 740, 'joie3', { t: -1 }]], o: [['chateaureine', 572, 448, 230]] } },
    vrai: { t: 'La prochaine fois que quelqu’un fait une bêtise, demande d’abord : « Que s’est-il passé ? » Et écoute jusqu’au bout.', i: 'question' } });
})();

/* ---------------------------------------------------------------- 2. Deux phrases dans la cour (une langue qu'on ne parle pas, une nouvelle) */
(function () {
  var fe = { v: [210, 600], g: [['felix', 370, 'inquiet', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 650, 'neutre', { t: -1, pose: 'joint' }]] };
  var ro = { v: [190, 600], g: [['felix', 350, 'surprise', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 640, 'inquiet', { t: -1 }]] };
  L.push({ id: 'brincar', titre: 'Deux phrases dans la cour', tout: 1, lieu: 'cour',
    couv: { v: [210, 600], g: [['felix', 370, 'surprise', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 650, 'inquiet', { t: -1 }]] },
    a: { qui: 'felix', pas: [
      { t: 'Tu es Félix. Il y a une nouvelle dans la cour : elle s’appelle Rosa.', p: 'J’aimerais bien jouer avec elle.', i: 'ballonfoot', s: sc(fe, { g: [['felix', 370, 'joie1', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 690, 'neutre', { t: 1, pose: 'joint' }]] }) },
      { t: 'Tu lui demandes : « Tu veux jouer avec nous ? » Rosa te regarde, sans bouger.', p: 'Elle n’a pas envie de jouer avec moi.', i: 'cassecoeur', s: sc(fe, { dit: ['felix', 'Tu veux jouer', 'avec nous ?'], g: [['felix', 370, 'decu', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 650, 'neutre', { t: -1, pose: 'joint' }]] }) },
      { t: 'Alors Rosa répond :', etr: 'Queres brincar comigo?', p: '« Brincar » ? C’est un animal ? Un gâteau ?', i: 'anniv', s: sc(fe, { dit: ['rosa', 'Queres brincar', 'comigo?'], g: [['felix', 370, 'surprise', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 650, 'inquiet', { t: -1 }]] }) },
      { regarde: 'Les mots ne t’aident pas. Où veux-tu regarder ?', s: fe, c: [
        { x: 650, y: 246, n: 'Les yeux de Rosa', t: 'Elle regarde ton ballon. Puis toi. Puis ton ballon.' },
        { x: 652, y: 338, n: 'Les mains de Rosa', t: 'Elles se serrent l’une contre l’autre, comme quand on a le trac.' },
        { x: 650, y: 428, n: 'Les pieds de Rosa', t: 'Ils n’ont pas reculé d’un pas. Ces pieds-là n’ont pas envie de partir.' }] },
      { essaie: 'Comment lui parler ?', s: fe, c: [
        { t: 'Répéter beaucoup plus fort', i: 'crier', dit: '« TU VEUX JOUER ? » Rosa recule. Crier, ça ne traduit pas les mots.', s: sc(fe, { dit: ['felix', 'TU VEUX', 'JOUER ?'], g: [['felix', 370, 'colere3', { t: 1 }], ['rosa', 690, 'peur', { t: -1, pose: 'recule' }]] }) },
        { t: 'Faire rouler le ballon vers elle', i: 'ballonfoot', dit: 'Rosa l’arrête du pied. Elle n’a rien dit, et tu as tout compris.', s: sc(fe, { g: [['felix', 350, 'joie', { t: 1 }], ['rosa', 660, 'joie', { t: -1 }]], o: [['ballonfoot', 570, 446, 62]] }) },
        { t: 'Montrer le ballon et dire son nom', i: 'main', dit: '« Ballon. » Rosa répond : « Bola ! » Tu viens d’apprendre un mot.', s: sc(fe, { dit: ['rosa', 'Bola !'], g: [['felix', 370, 'joie1', { t: 1, pose: 'tend', tient: 'ballonfoot', taille: 58 }], ['rosa', 660, 'joie', { t: -1 }]] }) }] }],
      devine: { q: 'À ton avis, que disait Rosa ?', c: [{ t: '« Laisse-moi »', i: 'stop' }, { t: '« Tu veux jouer ? »', i: 'ballonfoot' }, { t: '« J’ai faim »', i: 'gouter' }], vrai: 'Rosa disait : « Tu veux jouer avec moi ? » Exactement la même chose que Félix.' } },
    b: { qui: 'rosa', pas: [
      { t: 'Tu es Rosa. La semaine dernière, tu habitais encore au Portugal.', p: 'Là-bas, je comprenais même les blagues.', i: 'valise', s: { v: [330, 600], g: [['rosa', 640, 'inquiet', { pose: 'joint' }]] } },
      { t: 'Un garçon arrive et te dit : « Touveu zoué avèknou ? »', p: 'C’est trop rapide ! On dirait une machine à laver.', i: 'charabia', s: sc(ro, { dit: ['felix', 'Touveu zoué', 'avèknou ?'] }) },
      { t: 'Alors tu lui demandes, dans ta langue à toi : « Tu veux jouer avec moi ? »', p: 'C’est pourtant facile, avec mes mots.', i: 'parole', s: sc(ro, { dit: ['rosa', 'Tu veux jouer', 'avec moi ?'], g: [['felix', 350, 'surprise', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 640, 'joie1', { t: -1 }]] }) },
      { regarde: 'Il n’a pas l’air de comprendre. Où veux-tu regarder ?', s: ro, c: [
        { x: 350, y: 250, n: 'Le visage du garçon', t: 'Il ouvre la bouche comme un poisson. Lui non plus n’a rien compris.' },
        { x: 350, y: 344, n: 'Ce qu’il tient', t: 'Un ballon. Au Portugal ou ici, un ballon, c’est rond.' },
        { x: 350, y: 430, n: 'Ses pieds', t: 'Ils sautillent un peu. Ces pieds-là voudraient déjà courir.' }] },
      { essaie: 'Que peux-tu faire ?', s: ro, c: [
        { t: 'T’en aller', i: 'partir', dit: 'Le garçon baisse la tête. Il croit que tu ne veux pas de lui. Tu peux encore te retourner.', s: sc(ro, { g: [['felix', 350, 'tristesse1', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 730, 'tristesse1', { t: 1 }]] }) },
        { t: 'Montrer le ballon, puis toi', i: 'main', dit: 'Son visage s’allume. Voilà une phrase entière, sans un seul mot.', s: sc(ro, { g: [['felix', 350, 'joie', { t: 1 }], ['rosa', 620, 'joie1', { t: -1, pose: 'coeur' }]], o: [['ballonfoot', 480, 446, 62]] }) },
        { t: 'Dire ton prénom', i: 'parole', dit: '« Rosa. » « Félix ! » Ça fait déjà deux mots que vous comprenez tous les deux.', s: sc(ro, { dit: ['felix', 'Félix !'], g: [['felix', 350, 'joie1', { t: 1, pose: 'coeur' }], ['rosa', 640, 'joie1', { t: -1, pose: 'coeur' }]] }) }] }],
      devine: { q: 'À ton avis, que voulait le garçon ?', c: [{ t: 'Se moquer', i: 'rire' }, { t: 'Garder son ballon', i: 'stop' }, { t: 'Jouer avec Rosa', i: 'ballonfoot' }], vrai: 'Félix voulait jouer avec Rosa. Il le lui demandait depuis le début.' } },
    ensemble: [
      { t: 'Au début', s: { v: [150, 680], g: [['felix', 300, 'joie1', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 680, 'joie1', { t: -1, pose: 'joint' }]] }, a: ['J’aimerais jouer avec elle.', 'ballonfoot'], b: ['J’aimerais jouer avec lui.', 'ballonfoot'] },
      { t: 'Le grand silence', s: { v: [150, 680], g: [['felix', 300, 'decu', { t: 1, pose: 'tient', tient: 'ballonfoot', taille: 58 }], ['rosa', 680, 'inquiet', { t: -1 }]] }, a: ['Elle ne veut pas de moi.', 'cassecoeur'], b: ['Il va croire que je ne veux pas.', 'cassecoeur'] },
      { t: 'Les deux phrases', s: { v: [150, 680], g: [['felix', 300, 'surprise', { t: 1 }], ['rosa', 680, 'surprise', { t: -1 }]], o: [['ballonfoot', 490, 446, 70]] }, a: ['Tu veux jouer avec nous ?', 'parole'], b: ['Tu veux jouer avec moi ?', 'parole'] }],
    suite: { q: 'Et maintenant, que peuvent-ils faire ?', s: { v: [190, 600], g: [['felix', 350, 'joie1', { t: 1 }], ['rosa', 640, 'joie1', { t: -1 }]], o: [['ballonfoot', 490, 446, 66]] }, c: [
      { t: 'Jouer, tout simplement', i: 'ballonfoot', dit: 'Un ballon qui roule n’a pas besoin de dictionnaire.', s: { v: [190, 600], g: [['felix', 330, 'joie3', { t: 1, court: 1 }], ['rosa', 660, 'joie3', { t: -1, court: 1 }]], o: [['ballonfoot', 500, 330, 66]] } },
      { t: 'S’apprendre un mot chacun', i: 'livre', dit: '« Bola », dit Félix. « Ballon », dit Rosa. Ils sont aussi fiers l’un que l’autre.', s: { v: [190, 600], dit: ['felix', 'Bola !'], g: [['felix', 350, 'fier', { t: 1 }], ['rosa', 640, 'fier', { t: -1 }]], o: [['ballonfoot', 495, 446, 66]] } },
      { t: 'Inviter les autres', i: 'equipe', dit: 'À quatre, on parle avec les pieds, avec les mains, et on rit sans traduction.', s: { v: [130, 700], g: [['noe', 230, 'joie', { t: 1, z: .94, y: 424 }], ['jade', 740, 'joie', { t: -1, z: .94, y: 424 }], ['felix', 390, 'joie3', { t: 1 }], ['rosa', 590, 'joie', { t: -1 }]], o: [['ballonfoot', 490, 452, 60]] } }] },
    fin: { t: 'Le soir, Félix annonce à table : « Aujourd’hui, j’ai brincar ! » En portugais, ça veut dire jouer.', s: { v: [190, 600], g: [['felix', 370, 'joie3', { t: 1 }], ['rosa', 620, 'joie3', { t: -1 }]], o: [['ballonfoot', 495, 446, 66]] } },
    vrai: { t: 'Demande à quelqu’un de t’apprendre à dire bonjour dans une langue que tu ne connais pas. Puis dis-le-lui demain.', i: 'parole' } });
})();

/* ---------------------------------------------------------------- 3. Le câlin du matin (dire non sans blesser) */
(function () {
  var ap = { v: [230, 600], g: [['zoe', 420, 'inquiet', { t: 1 }], ['ismael', 650, 'gene', { t: 1, pose: 'bas' }]] };
  var is = { v: [240, 600], g: [['zoe', 430, 'joie1', { t: 1 }], ['ismael', 650, 'gene', { t: -1 }]] };
  L.push({ id: 'calin', titre: 'Le câlin du matin', tout: 1, lieu: 'portail',
    couv: { v: [260, 560], g: [['ismael', 610, 'gene', { t: 1, pose: 'bas' }], ['zoe', 500, 'joie3', { t: 1, pose: 'serre' }]] },
    a: { qui: 'zoe', pas: [
      { t: 'Tu es Zoé. Le matin, devant l’école, tu retrouves ton ami Ismaël.', p: 'Il est là ! Vite, un énorme câlin !', i: 'coeur', s: { v: [230, 600], g: [['zoe', 360, 'joie3', { t: 1, court: 1, pose: 'ecarte' }], ['ismael', 700, 'joie1', { t: -1 }]] } },
      { t: 'Tu le serres très fort. Mais il devient raide comme un bâton.', p: 'Il ne m’aime plus ?', i: 'cassecoeur', s: { v: [230, 600], g: [['ismael', 600, 'gene', { t: 1, pose: 'bas' }], ['zoe', 492, 'inquiet', { t: 1, pose: 'serre' }]] } },
      { regarde: 'Où veux-tu regarder ?', s: ap, c: [
        { x: 650, y: 268, n: 'Le visage d’Ismaël', t: 'Sa bouche fait une petite vague. Ses yeux, eux, cherchent la sortie.' },
        { x: 606, y: 356, n: 'Les bras d’Ismaël', t: 'Ils restent collés le long du corps, comme deux baguettes de pain.' },
        { x: 650, y: 430, n: 'Les pieds d’Ismaël', t: 'Ils ont fait un petit pas en arrière, tout seuls.' }] },
      { essaie: 'Que fais-tu ?', s: ap, c: [
        { t: 'Le serrer encore plus fort', i: 'python', dit: 'Ismaël fait : « Gloups. » Il n’est pas plus content. Il est seulement plus plat.', s: { v: [230, 600], g: [['ismael', 600, 'peur', { t: 1, pose: 'bas' }], ['zoe', 492, 'joie1', { t: 1, pose: 'serre' }]] } },
        { t: 'Demander : « Tu aimes les câlins ? »', i: 'question', dit: 'Ismaël respire enfin. « Euh… pas trop. Mais toi, je t’aime bien ! »', s: sc(ap, { g: [['zoe', 420, 'surprise', { t: 1, pose: 'bas' }], ['ismael', 650, 'soulage', { t: -1 }]] }) },
        { t: 'Partir bouder', i: 'partir', dit: 'Ismaël te regarde partir. Il se demande bien ce qu’il a fait.', s: sc(ap, { g: [['zoe', 330, 'colere1', { t: -1 }], ['ismael', 660, 'inquiet', { t: -1 }]] }) }] }],
      devine: { q: 'À ton avis, pourquoi Ismaël est-il devenu tout raide ?', c: [{ t: 'Il est fâché', i: 'orage' }, { t: 'Il est trop serré', i: 'python' }, { t: 'Il n’aime plus Zoé', i: 'cassecoeur' }], vrai: 'Ismaël aime beaucoup Zoé. Ce sont les câlins qu’il n’aime pas.' } },
    b: { qui: 'ismael', pas: [
      { t: 'Tu es Ismaël. Le matin, tu attends Zoé : avec elle, on rit tout le temps.', p: 'La voilà ! Chouette !', i: 'rire', s: { v: [330, 600], g: [['zoe', 420, 'joie1', { t: 1, z: .86, y: 416 }], ['ismael', 690, 'joie1', { t: -1 }]] } },
      { t: 'Zoé court vers toi, les bras grands ouverts.', p: 'Oh non. Le câlin python.', i: 'python', s: { v: [270, 600], g: [['zoe', 450, 'joie3', { t: 1, court: 1, z: 1.16, pose: 'ecarte' }], ['ismael', 720, 'peur', { t: -1, pose: 'recule' }]] } },
      { t: 'Ça serre, ça chatouille, et tu as ses cheveux dans le nez.', p: 'Si je dis non, elle sera triste.', i: 'cassecoeur', s: { v: [270, 600], g: [['ismael', 640, 'gene', { t: 1, pose: 'bas' }], ['zoe', 526, 'joie', { t: 1, z: 1.1, pose: 'serre' }]] } },
      { essaie: 'Comment dire non sans blesser ?', s: is, c: [
        { t: 'Ne rien dire', i: 'silence', dit: 'Demain matin, il y aura un autre câlin python. Et après-demain aussi.', s: { v: [270, 600], g: [['ismael', 640, 'decu', { t: 1, pose: 'bas' }], ['zoe', 526, 'joie3', { t: 1, z: 1.1, pose: 'serre' }]] } },
        { t: 'La pousser d’un coup', i: 'main', dit: 'Zoé a les larmes aux yeux. Elle a senti ton geste, mais elle ne sait pas pourquoi.', s: sc(is, { g: [['zoe', 400, 'tristesse', { t: 1 }], ['ismael', 660, 'gene', { t: -1, pose: 'recule' }]] }) },
        { t: '« Je t’aime bien, mais pas les câlins »', i: 'parole', dit: 'Zoé réfléchit. « D’accord. Mais alors, comment on se dit bonjour ? »', s: sc(is, { g: [['zoe', 430, 'calme', { t: 1, pose: 'gratte' }], ['ismael', 650, 'soulage', { t: -1 }]] }) }] }],
      devine: { q: 'À ton avis, que veut dire Zoé avec son câlin ?', c: [{ t: '« J’ai froid »', i: 'pluie' }, { t: '« Je t’attrape »', i: 'python' }, { t: '« Contente de te voir »', i: 'coeur' }], vrai: 'Zoé voulait dire : « Je suis contente de te voir ! » Pour elle, un câlin, c’est ça.' } },
    ensemble: [
      { t: 'De loin', s: { v: [130, 710], g: [['zoe', 260, 'joie3', { t: 1, court: 1, pose: 'ecarte' }], ['ismael', 700, 'joie1', { t: -1 }]] }, a: ['Je suis trop contente de le voir !', 'soleil'], b: ['Je suis content de la voir !', 'soleil'] },
      { t: 'Le câlin', s: { v: [130, 710], g: [['ismael', 540, 'gene', { t: 1, pose: 'bas' }], ['zoe', 426, 'joie3', { t: 1, pose: 'serre' }]] }, a: ['Je lui montre que je l’aime bien.', 'coeur'], b: ['Au secours, un python !', 'python'] },
      { t: 'Juste après', s: { v: [130, 710], g: [['zoe', 320, 'inquiet', { t: 1 }], ['ismael', 660, 'inquiet', { t: -1 }]] }, a: ['Il ne m’aime plus.', 'cassecoeur'], b: ['Si je le dis, elle ne m’aimera plus.', 'cassecoeur'] }],
    suite: { q: 'Quel bonjour pourraient-ils inventer ?', s: { v: [240, 600], g: [['zoe', 430, 'calme', { t: 1, pose: 'gratte' }], ['ismael', 650, 'joie1', { t: -1 }]] }, c: [
      { t: 'Se taper dans la main', i: 'claque', dit: 'Clac ! Ça fait du bruit, c’est joyeux, et personne n’est écrasé.', s: { v: [240, 600], g: [['zoe', 455, 'joie', { t: 1, pose: 'signe' }], ['ismael', 625, 'joie', { t: -1, pose: 'haut' }]] } },
      { t: 'Un salut secret', i: 'silence', dit: 'Coude, genou, cri de mouette. Personne d’autre ne connaît la suite.', s: { v: [240, 600], g: [['zoe', 450, 'joie3', { t: 1, pose: 'hanches' }], ['ismael', 635, 'joie3', { t: -1, pose: 'hanches' }]] } },
      { t: 'Un signe, de loin', i: 'signe', dit: 'Zoé agite le bras si fort qu’on la voit du bout de la rue.', s: { v: [200, 640], g: [['zoe', 320, 'joie3', { t: 1, pose: 'signe' }], ['ismael', 730, 'joie1', { t: -1, pose: 'signe' }]] } }] },
    fin: { t: 'Et les câlins de Zoé ? Elle les garde pour ceux qui les aiment. Sa grand-mère en redemande.', s: { v: [240, 600], g: [['zoe', 440, 'fier', { t: 1 }], ['ismael', 640, 'joie', { t: -1 }]] } },
    vrai: { t: 'Demande à quelqu’un : « Comment aimes-tu qu’on te dise bonjour ? » Et dis-lui comment toi, tu aimes.', i: 'signe' } });
})();

/* ---------------------------------------------------------------- 4. Le chien sur le chemin (deux tailles pour un seul chien) */
(function () {
  var ma = { v: [270, 640], g: [['kenji', 780, 'peur', { t: -1, y: 354 }], ['maud', 400, 'calme', { t: 1 }]], chien: [570, 1] };
  var ke = { v: [330, 600], g: [['maud', 420, 'calme', { t: 1, z: .84, y: 420 }], ['kenji', 800, 'peur3', { t: -1, y: 354 }]], chien: [610, 1.9, 1] };
  L.push({ id: 'biscuit', titre: 'Le chien sur le chemin', tout: 1, lieu: 'parc', meubles: [['banc', 780]],
    couv: { v: [420, 540], g: [['kenji', 800, 'peur', { t: -1, y: 354 }]], chien: [590, 1.5] },
    a: { qui: 'maud', pas: [
      { t: 'Tu es Maud. Tu promènes Biscuit, ton chien. Il adore tout le monde.', p: 'C’est le chien le plus doux du quartier.', i: 'coeur', s: { v: [200, 580], g: [['maud', 390, 'joie1', { t: 1 }]], chien: [580, 1] } },
      { t: 'Kenji arrive. Dès qu’il voit Biscuit, hop ! Il grimpe sur le banc.', p: 'Il est drôle, lui. Biscuit ne lui a rien fait.', i: 'biscuit', s: sc(ma, { g: [['kenji', 780, 'peur', { t: -1, y: 354 }], ['maud', 400, 'surprise', { t: 1, pose: 'bas' }]] }) },
      { regarde: 'Où veux-tu regarder ?', s: ma, c: [
        { x: 780, y: 172, n: 'Les yeux de Kenji', t: 'Ils ne quittent pas Biscuit une seule seconde.' },
        { x: 780, y: 252, n: 'Les mains de Kenji', t: 'Elles tremblent un peu. Il les a mises devant sa bouche.' },
        { x: 556, y: 366, n: 'Biscuit', t: 'Il tire vers Kenji, la langue dehors. Lui, il a surtout envie de jouer.' }] },
      { essaie: 'Que fais-tu ?', s: ma, c: [
        { t: 'Dire : « N’aie pas peur ! »', i: 'parole', dit: 'Kenji voudrait bien ! Mais la peur n’obéit pas, même quand on lui parle poliment.', s: ma },
        { t: 'Approcher Biscuit pour le montrer', i: 'biscuit', dit: 'Kenji se fait tout petit. Encore un pas, et il grimpe dans l’arbre.', s: sc(ma, { g: [['kenji', 810, 'peur3', { t: -1, y: 354 }], ['maud', 440, 'joie1', { t: 1 }]], chien: [650, 1] }) },
        { t: 'Demander : « On recule jusqu’où ? »', i: 'recule', dit: '« Encore… encore… là ! » Et Kenji redescend du banc.', s: { v: [190, 730], g: [['maud', 280, 'joie1', { t: 1 }], ['kenji', 800, 'soulage', { t: -1 }]], chien: [430, 1] } }] }],
      devine: { q: 'À ton avis, que voit Kenji quand il regarde Biscuit ?', c: [{ t: 'Un petit chien doux', i: 'biscuit' }, { t: 'Un chien malade', i: 'pansement' }, { t: 'Un chien énorme', i: 'dents' }], vrai: 'Kenji voyait un chien énorme, avec beaucoup, beaucoup de dents.' } },
    b: { qui: 'kenji', pas: [
      { t: 'Tu es Kenji. Tu te promènes au parc en chantonnant.', p: 'La la la… Quel beau temps !', i: 'soleil', s: { v: [330, 580], g: [['kenji', 640, 'joie', { t: -1, pose: 'marche' }]] } },
      { t: 'Et tout à coup, il est là. Énorme.', p: 'Des dents ! Il y en a au moins cent !', i: 'dents', s: { v: [330, 600], g: [['kenji', 800, 'peur3', { t: -1 }]], chien: [560, 2.3, 1] } },
      { t: 'Te voilà debout sur le banc. Tes jambes ont décidé toutes seules.', p: 'Mon cœur fait autant de bruit qu’un tambour.', i: 'tambour', s: ke },
      { essaie: 'Que fais-tu ?', s: ke, c: [
        { t: 'Faire semblant que tout va bien', i: 'promis', dit: 'Tu sifflotes, debout sur un banc, tout blanc. Maud n’y comprend rien.', s: sc(ke, { g: [['maud', 420, 'surprise', { t: 1, z: .84, y: 420, pose: 'bas' }], ['kenji', 800, 'gene', { t: 1, y: 354 }]] }) },
        { t: 'Crier : « Va-t’en, sale chien ! »', i: 'crier', dit: 'Maud serre Biscuit contre elle. Elle est blessée, et toi, tu as toujours aussi peur.', s: sc(ke, { g: [['maud', 420, 'tristesse', { t: -1, z: .84, y: 420 }], ['kenji', 800, 'colere3', { t: -1, y: 354 }]], chien: [560, 1.6, 1] }) },
        { t: 'Dire : « J’ai peur. Tu peux reculer ? »', i: 'recule', dit: 'Maud recule aussitôt. Et c’est curieux : à chaque pas, le chien rétrécit.', s: { v: [290, 640], g: [['maud', 390, 'joie1', { t: 1, z: .9 }], ['kenji', 810, 'soulage', { t: -1, y: 354 }]], chien: [530, 1.1] } }] }],
      devine: { q: 'À ton avis, que pense Maud ?', c: [{ t: '« Mon chien est très doux »', i: 'coeur' }, { t: '« Biscuit, attaque ! »', i: 'dents' }, { t: '« Kenji est bête »', i: 'rire' }], vrai: 'Maud pensait que Biscuit était le chien le plus doux du quartier. Elle ne savait pas que Kenji avait peur des chiens.' } },
    ensemble: [
      { t: 'Le chien, en vrai', s: { v: [185, 730], g: [['maud', 300, 'joie1', { t: 1 }], ['kenji', 790, 'peur', { t: -1, y: 354 }]], chien: [530, 1.1] }, a: ['Il est si petit, si doux.', 'biscuit'], b: ['Il est si grand, si près.', 'dents'] },
      { t: 'La question', s: { v: [185, 730], g: [['maud', 300, 'surprise', { t: 1, pose: 'gratte' }], ['kenji', 790, 'inquiet', { t: -1, y: 354 }]], chien: [530, 1.1] }, a: ['Pourquoi grimpe-t-il là-haut ?', 'question'], b: ['Pourquoi ne retient-elle pas son chien ?', 'question'] },
      { t: 'La solution', s: { v: [185, 730], g: [['maud', 300, 'calme', { t: 1 }], ['kenji', 790, 'inquiet', { t: -1, y: 354 }]], chien: [530, 1.1] }, a: ['Si je dis qu’il est gentil, ça ira.', 'parole'], b: ['Si elle recule un peu, ça ira.', 'recule'] }],
    suite: { q: 'Et maintenant, que peuvent-ils faire ?', s: { v: [100, 820], g: [['maud', 230, 'calme', { t: 1 }], ['kenji', 800, 'calme', { t: -1 }]], chien: [390, 1.1] }, c: [
      { t: 'Parler de loin, Biscuit en laisse', i: 'laisse', dit: '« Il ronfle ? » demande Kenji. « Comme un tracteur ! » répond Maud.', s: { v: [100, 820], g: [['maud', 230, 'joie', { t: 1 }], ['kenji', 800, 'joie1', { t: -1 }]], chien: [390, 1.1] } },
      { t: 'Lancer une balle, très loin', i: 'balle', dit: 'Biscuit court, rapporte, court, rapporte. Kenji ne le caresse pas, mais il rit.', s: { v: [100, 820], g: [['maud', 230, 'joie', { t: 1 }], ['kenji', 800, 'joie', { t: -1, pose: 'signe' }]], chien: [470, 1.1], o: [['balle', 600, 330, 50]] } },
      { t: 'Se dire au revoir', i: 'signe', dit: 'On a le droit de ne pas aimer les chiens. « À demain, Kenji ! » « À demain… de loin ! »', s: { v: [100, 820], g: [['maud', 230, 'joie1', { t: 1, pose: 'signe' }], ['kenji', 800, 'joie1', { t: -1, pose: 'signe' }]], chien: [390, 1.1] } }] },
    fin: { t: 'Quelques jours plus tard, Kenji demande : « Je peux toucher une oreille ? Une seule. » Elle est toute douce.', s: { v: [250, 620], g: [['maud', 400, 'joie1', { t: 1 }], ['kenji', 710, 'joie1', { t: -1, pose: 'recule' }]], chien: [570, 1.1] } },
    vrai: { t: 'Demande à quelqu’un de quoi il a un peu peur. Écoute sans rire, et sans dire « mais ce n’est rien ».', i: 'ecoute' } });
})();

/* ---------------------------------------------------------------- 5. Vite, vite, vite ! (un papa pressé, une enfant accroupie) */
(function () {
  var pa = { v: [230, 640], g: [['papa', 400, 'inquiet', { t: 1 }], ['anouk', 660, 'calme', { t: 1, assis: 1, pose: 'chut' }]], o: [['escargot', 760, 456, 46]] };
  var an = { v: [440, 480], g: [['papa', 530, 'colere1', { t: 1, z: 1.75 }], ['anouk', 690, 'inquiet', { t: 1, assis: 1, z: 1 }]], o: [['escargot', 810, 458, 76]] };
  L.push({ id: 'escargot', titre: 'Vite, vite, vite !', lieu: 'jardin',
    couv: { v: [280, 580], g: [['papa', 420, 'surprise', { t: 1, pose: 'hanches' }], ['anouk', 650, 'joie1', { t: 1, assis: 1, pose: 'chut' }]], o: [['escargot', 754, 456, 62]] },
    a: { qui: 'papa', pas: [
      { t: 'Cette fois, tu es le papa ! Il est tard, et l’école ferme sa porte dans dix minutes.', p: 'Le sac, le goûter… Mais où sont les clés ?', i: 'cles', s: { v: [170, 620], g: [['papa', 440, 'inquiet', { t: -1, pose: 'gratte' }]], o: [['sac', 560, 450, 80]] } },
      { t: 'Ta fille Anouk est accroupie sur le chemin. Elle ne bouge plus.', p: 'Elle le fait exprès, ou quoi ?', i: 'montre', s: sc(pa, { g: [['papa', 400, 'colere1', { t: 1 }], ['anouk', 660, 'calme', { t: 1, assis: 1, pose: 'chut' }]], o: [] }) },
      { regarde: 'Souffle un coup. Où veux-tu regarder ?', s: pa, c: [
        { x: 660, y: 344, n: 'Le visage d’Anouk', t: 'Un doigt sur la bouche, elle fait : « Chut… » Elle est très sérieuse.' },
        { x: 640, y: 440, n: 'Ses chaussures', t: 'Elles ne bougent pas d’un millimètre. Anouk retient même son souffle.' },
        { x: 762, y: 436, n: 'Par terre', t: 'Il y a une petite boule brune sur le chemin. Et elle avance !' }] },
      { essaie: 'Que fait le papa ?', s: pa, c: [
        { t: 'Crier : « On est en retard ! »', i: 'crier', dit: 'Anouk se fâche aussi. Vous voilà fâchés tous les deux, et toujours en retard.', s: sc(pa, { g: [['papa', 400, 'colere3', { t: 1 }], ['anouk', 660, 'colere', { t: -1 }]] }) },
        { t: 'Avancer d’un grand pas', i: 'chaussure', dit: '« Stop ! » hurle Anouk. « Tu vas l’écraser ! » Écraser qui ? Ton pied reste en l’air.', s: sc(pa, { g: [['papa', 480, 'surprise', { t: 1, court: 1 }], ['anouk', 660, 'peur', { t: -1, pose: 'recule' }]] }) },
        { t: 'Demander : « Que regardes-tu ? »', i: 'question', dit: '« Lui. Il traverse. Il a presque fini. » Un escargot ! Tu ne l’avais pas vu du tout.', s: sc(pa, { g: [['papa', 420, 'surprise', { t: 1, pose: 'bas' }], ['anouk', 660, 'joie1', { t: -1, assis: 1, pose: 'tend' }]] }) }] }],
      devine: { q: 'À ton avis, pourquoi Anouk ne bougeait-elle pas ?', c: [{ t: 'Elle n’aime pas l’école', i: 'partir' }, { t: 'Elle protège quelqu’un', i: 'coeur' }, { t: 'Elle n’a rien entendu', i: 'silence' }], vrai: 'Anouk protégeait un escargot. Elle avait peur qu’on marche dessus.' } },
    b: { qui: 'anouk', pas: [
      { t: 'Tu es Anouk. Sur le chemin, quelqu’un est en train de traverser.', p: 'Il porte sa maison sur son dos. Et lui, il n’est jamais en retard.', i: 'escargot', s: { v: [520, 420], g: [['anouk', 660, 'joie1', { t: 1, assis: 1, z: 1 }]], o: [['escargot', 830, 458, 96]] } },
      { t: 'Papa va, vient, retourne ses poches. Ses grandes chaussures passent tout près.', p: 'Attention ! Il ne regarde pas où il marche.', i: 'chaussure', s: an },
      { regarde: 'Vu d’en bas, où veux-tu regarder ?', s: { v: [330, 600], g: [['papa', 470, 'inquiet', { t: -1, pose: 'gratte' }], ['anouk', 690, 'calme', { t: -1, assis: 1 }]], o: [['escargot', 800, 456, 62], ['cles', 872, 462, 44]] }, c: [
        { x: 470, y: 180, n: 'Le visage de Papa', t: 'Ses sourcils font le toit d’une maison. C’est curieux, pour quelqu’un de fâché.' },
        { x: 786, y: 420, n: 'L’escargot', t: 'Il a avancé d’une main. Bravo, lui !' },
        { x: 886, y: 442, n: 'Dans l’herbe', t: 'Quelque chose brille, juste à côté de l’escargot. On dirait… des clés !' }] },
      { essaie: 'Que fais-tu ?', s: { v: [330, 600], g: [['papa', 470, 'colere1', { t: 1 }], ['anouk', 690, 'inquiet', { t: -1, assis: 1 }]], o: [['escargot', 800, 456, 62], ['cles', 872, 462, 44]] }, c: [
        { t: 'Ne rien dire et rester là', i: 'silence', dit: 'De là-haut, Papa ne voit que toi, qui ne bouges pas. Il soupire comme un train.', s: { v: [330, 600], g: [['papa', 470, 'colere', { t: 1 }], ['anouk', 690, 'gene', { t: 1, assis: 1, pose: 'bas' }]], o: [['escargot', 800, 456, 62], ['cles', 872, 462, 44]] } },
        { t: 'Demander : « Tu es fâché ? »', i: 'question', dit: '« Non… je suis inquiet. J’ai peur d’être en retard. » Vus d’en bas, ça se ressemble beaucoup.', s: { v: [330, 600], g: [['papa', 470, 'inquiet', { t: 1 }], ['anouk', 690, 'surprise', { t: -1 }]], o: [['escargot', 800, 456, 62], ['cles', 872, 462, 44]] } },
        { t: 'Dire : « Papa, regarde par terre ! »', i: 'loupe', dit: 'Papa se penche. Il découvre l’escargot. Et ses clés, dans l’herbe, juste à côté !', s: { v: [330, 600], g: [['papa', 500, 'joie3', { t: 1 }], ['anouk', 690, 'joie', { t: 1 }]], o: [['escargot', 800, 456, 62], ['cles', 872, 462, 44]] } }] }],
      devine: { q: 'À ton avis, pourquoi Papa faisait-il cette tête ?', c: [{ t: 'Il déteste les escargots', i: 'escargot' }, { t: 'Il est inquiet', i: 'montre' }, { t: 'Il est fâché contre Anouk', i: 'orage' }], vrai: 'Papa était surtout inquiet : il ne trouvait plus ses clés, et l’heure tournait.' } },
    ensemble: [
      { t: 'Sur le chemin', s: { v: [215, 720], g: [['papa', 330, 'inquiet', { t: 1, court: 1 }], ['anouk', 650, 'calme', { t: 1, assis: 1, pose: 'chut' }]], o: [['escargot', 770, 456, 60], ['cles', 852, 462, 44]] }, a: ['Vite, vite, vite !', 'montre'], b: ['Doucement, doucement…', 'escargot'] },
      { t: 'Le mur', s: { v: [215, 720], g: [['papa', 380, 'colere1', { t: 1 }], ['anouk', 650, 'colere1', { t: -1, assis: 1 }]], o: [['escargot', 770, 456, 60], ['cles', 852, 462, 44]] }, a: ['Elle ne m’écoute pas.', 'crier'], b: ['Il ne regarde pas.', 'loupe'] },
      { t: 'Le trésor', s: { v: [215, 720], g: [['papa', 380, 'inquiet', { t: -1, pose: 'gratte' }], ['anouk', 650, 'joie1', { t: 1, assis: 1 }]], o: [['escargot', 770, 456, 60], ['cles', 852, 462, 44]] }, a: ['Où sont passées ces clés ?', 'cles'], b: ['Elles brillent, là, dans l’herbe.', 'cles'] }],
    suite: { q: 'Et maintenant, que peuvent-ils faire ?', s: { v: [260, 640], g: [['papa', 430, 'joie1', { t: 1 }], ['anouk', 670, 'joie1', { t: -1 }]], o: [['escargot', 790, 456, 62]] }, c: [
      { t: 'Porter l’escargot dans l’herbe', i: 'escargot', dit: 'Anouk le pose sous une feuille. Dix secondes en tout. Papa les a comptées.', s: { v: [260, 640], g: [['papa', 430, 'joie1', { t: 1 }], ['anouk', 690, 'fier', { t: 1, pose: 'tient', tient: 'escargot', taille: 52 }]] } },
      { t: 'Faire la course jusqu’à l’école', i: 'chaussure', dit: 'Papa perd. Il dit que c’est à cause du cartable.', s: { v: [260, 640], g: [['papa', 420, 'joie3', { t: 1, court: 1 }], ['anouk', 720, 'joie3', { t: 1, court: 1 }]] } },
      { t: 'Se lever cinq minutes plus tôt', i: 'reveil', dit: 'C’est décidé : cinq minutes chaque matin, rien que pour regarder par terre.', s: { v: [260, 640], g: [['papa', 430, 'fier', { t: 1 }], ['anouk', 670, 'joie', { t: -1 }]], o: [['escargot', 790, 456, 62]] } }] },
    fin: { t: 'Ils arrivent juste à temps. Le soir, l’escargot a presque fini de traverser le jardin. Il a l’air très fier.', s: { v: [330, 600], g: [['papa', 460, 'joie1', { t: 1 }], ['anouk', 680, 'joie', { t: 1 }]], o: [['escargot', 830, 458, 96]] } },
    vrai: { t: 'Demande à un adulte : « À quoi tu penses, quand on se dépêche ? » Et raconte-lui à quoi tu penses, toi.', i: 'montre' } });
})();

/* ---------------------------------------------------------------- 6. L'invitation (un malentendu parfait) */
(function () {
  var ja = { v: [210, 640], g: [['noe', 660, 'inquiet', { t: 1, pose: 'tient', tient: 'enveloppe', taille: 56 }], ['jade', 370, 'inquiet', { t: 1 }]] };
  var no = { v: [250, 640], g: [['jade', 400, 'tristesse1', { t: -1 }], ['noe', 680, 'inquiet', { t: -1 }]] };
  L.push({ id: 'invitation', titre: 'L’enveloppe bleue', lieu: 'classe',
    couv: { v: [230, 600], g: [['jade', 380, 'inquiet', { t: -1 }], ['noe', 660, 'inquiet', { t: 1, pose: 'tient', tient: 'enveloppe', taille: 60 }]] },
    a: { qui: 'jade', pas: [
      { t: 'Tu es Jade. Ce lundi, Noé distribue des enveloppes bleues à toute la classe.', p: 'Son anniversaire ! On est amis depuis toujours.', i: 'anniv', s: sc(ja, { g: [['felix', 800, 'joie', { t: -1, z: .92, y: 424 }], ['noe', 660, 'joie1', { t: 1, pose: 'tient', tient: 'enveloppe', taille: 56 }], ['jade', 370, 'joie', { t: 1 }]] }) },
      { t: 'Il passe devant toi. Il te regarde… et il ne te donne rien.', p: 'Et moi ?', i: 'enveloppe', s: sc(ja, { g: [['noe', 580, 'inquiet', { t: -1, pose: 'tient', tient: 'enveloppe', taille: 56 }], ['jade', 370, 'surprise', { t: 1, pose: 'bas' }]] }) },
      { t: 'Plus tard, il parle avec les autres. Tu t’approches : tout le monde se tait.', p: 'Ils parlaient de moi. J’en suis sûre.', i: 'silence', s: { v: [250, 660], g: [['felix', 660, 'gene', { t: -1, z: .94, y: 424, pose: 'bas' }], ['rosa', 830, 'neutre', { t: -1, z: .94, y: 424 }], ['noe', 740, 'gene', { t: 1 }], ['jade', 400, 'tristesse1', { t: 1 }]] } },
      { regarde: 'Où veux-tu regarder ?', s: sc(ja, { o: [['sac', 270, 448, 86]] }), c: [
        { x: 660, y: 250, n: 'Le visage de Noé', t: 'Il détourne les yeux. Il n’a pas l’air méchant. Il a l’air… triste ?' },
        { x: 660, y: 336, n: 'Les enveloppes', t: 'Une fusée dessinée à la main. Chacune a dû lui prendre du temps.' },
        { x: 270, y: 410, n: 'Ton sac', t: 'Un cahier, un goûter, une gomme. Ton livre, tu l’as rendu à la bibliothèque vendredi soir.' }] },
      { essaie: 'Que fais-tu ?', s: ja, c: [
        { t: 'Dire partout que tu n’iras pas', i: 'crier', dit: 'La phrase fait le tour de la classe. Elle arrive à Noé en dernier, et elle lui reste dans la gorge.', s: sc(ja, { g: [['noe', 660, 'tristesse', { t: 1 }], ['jade', 370, 'colere1', { t: -1 }]] }) },
        { t: 'Attendre qu’il vienne te parler', i: 'sablier', dit: 'Tu attends. Lui aussi. À ce jeu-là, on peut devenir très vieux.', s: sc(ja, { g: [['noe', 660, 'decu', { t: 1 }], ['jade', 370, 'decu', { t: -1 }]] }) },
        { t: 'Demander : « J’ai fait quelque chose ? »', i: 'question', dit: 'Noé ouvre des yeux immenses. « Toi ? Mais… c’est toi qui ne m’as pas répondu ! »', s: sc(ja, { g: [['noe', 640, 'surprise', { t: -1 }], ['jade', 370, 'gene', { t: 1 }]] }) }] }],
      devine: { q: 'À ton avis, pourquoi Noé n’a-t-il rien donné à Jade ?', c: [{ t: 'Il est fâché', i: 'orage' }, { t: 'Il l’a oubliée', i: 'question' }, { t: 'Il l’a déjà invitée', i: 'enveloppe' }], vrai: 'Noé avait invité Jade la toute première, en cachant l’enveloppe dans son livre.' } },
    b: { qui: 'noe', pas: [
      { t: 'Tu es Noé. Vendredi, tu as écrit une invitation avant toutes les autres : celle de Jade.', p: 'Elle, c’est la première de la liste.', i: 'etoile', s: { v: [250, 600], g: [['noe', 540, 'fier', { t: 1, pose: 'tient', tient: 'enveloppe', taille: 64 }]] } },
      { t: 'En cachette, tu la glisses dans le livre posé sur sa table.', p: 'Elle va la trouver ce soir. Quelle surprise !', i: 'limace', s: { v: [250, 600], g: [['noe', 420, 'joie', { t: 1, pose: 'tend', tient: 'enveloppe', taille: 52 }]], m: [['table', 600]], d: [['limace', 580, 344, 70]] } },
      { t: 'Lundi, tu donnes les autres. Jade te regarde, et elle ne te dit rien. Rien du tout.', p: 'Elle ne veut pas venir. Et elle n’ose pas me le dire.', i: 'cassecoeur', s: sc(no, { g: [['jade', 400, 'surprise', { t: 1, pose: 'bas' }], ['noe', 660, 'inquiet', { t: -1, pose: 'tient', tient: 'enveloppe', taille: 56 }]] }) },
      { regarde: 'Où veux-tu regarder ?', s: { v: [250, 660], g: [['felix', 820, 'inquiet', { t: -1, z: .94, y: 424 }], ['jade', 480, 'tristesse1', { t: -1 }], ['noe', 680, 'inquiet', { t: -1 }]], m: [['table', 340]] }, c: [
        { x: 480, y: 262, n: 'Le visage de Jade', t: 'Ses lèvres sont serrées. On dirait que c’est elle qui attend quelque chose.' },
        { x: 340, y: 340, n: 'La table de Jade', t: 'Elle est vide. Tiens, le livre n’est plus là.' },
        { x: 820, y: 262, n: 'Les copains', t: 'Ils demandent : « Et Jade, elle vient ? » Mais la voilà qui approche, alors ils se taisent.' }] },
      { essaie: 'Que fais-tu ?', s: no, c: [
        { t: 'Ne plus lui parler non plus', i: 'silence', dit: 'Jade ne te parle plus. Tu ne parles plus à Jade. Chacun croit que c’est l’autre qui a commencé.', s: sc(no, { g: [['jade', 400, 'colere1', { t: -1 }], ['noe', 680, 'colere1', { t: 1 }]] }) },
        { t: 'Envoyer un copain demander', i: 'equipe', dit: 'Le message passe par trois personnes. À l’arrivée, il paraît que tu déménages au pôle Nord.', s: { v: [250, 660], g: [['jade', 390, 'surprise', { t: 1 }], ['felix', 560, 'joie1', { t: -1, z: .94, y: 424 }], ['noe', 780, 'gene', { t: -1 }]] } },
        { t: '« Tu as trouvé mon enveloppe ? »', i: 'enveloppe', dit: '« Quelle enveloppe ? » Vous vous regardez. Puis vous criez ensemble : « Le livre ! »', s: sc(no, { g: [['jade', 420, 'surprise', { t: 1 }], ['noe', 660, 'surprise', { t: -1 }]] }) }] }],
      devine: { q: 'À ton avis, pourquoi Jade n’a-t-elle rien dit ?', c: [{ t: 'Elle ne veut pas venir', i: 'stop' }, { t: 'Elle n’a rien trouvé', i: 'loupe' }, { t: 'Elle est malade', i: 'pansement' }], vrai: 'Jade n’avait jamais vu l’enveloppe. Elle avait rendu le livre à la bibliothèque.' } },
    ensemble: [
      { t: 'Lundi matin', s: { v: [170, 760], g: [['jade', 300, 'inquiet', { t: 1 }], ['noe', 600, 'inquiet', { t: -1, pose: 'tient', tient: 'enveloppe', taille: 56 }]], o: [['limace', 836, 258, 62]] }, a: ['Il ne m’a pas invitée.', 'cassecoeur'], b: ['Elle ne m’a pas répondu.', 'cassecoeur'] },
      { t: 'Quand tout le monde se tait', s: { v: [170, 760], g: [['jade', 300, 'tristesse1', { t: -1 }], ['noe', 600, 'gene', { t: -1 }]], o: [['limace', 836, 258, 62]] }, a: ['Ils disent du mal de moi.', 'parole'], b: ['Pourvu qu’elle vienne…', 'anniv'] },
      { t: 'Pendant ce temps, sur l’étagère', s: { v: [170, 760], g: [['jade', 300, 'decu', { t: -1 }], ['noe', 600, 'decu', { t: 1 }]], o: [['enveloppe', 838, 216, 52], ['limace', 836, 258, 62]] }, a: ['Il a changé.', 'question'], b: ['Elle a changé.', 'question'] }],
    suite: { q: 'Comment peuvent-ils se retrouver ?', s: { v: [230, 640], g: [['jade', 400, 'surprise', { t: 1, pose: 'bas' }], ['noe', 660, 'surprise', { t: -1, pose: 'bas' }]] }, c: [
      { t: 'Courir à la bibliothèque', i: 'limace', dit: 'Le livre s’appelle « La vie secrète des limaces ». L’enveloppe dormait à la page douze.', s: { v: [230, 640], g: [['jade', 400, 'joie3', { t: 1, pose: 'tient', tient: 'enveloppe', taille: 60 }], ['noe', 660, 'joie3', { t: -1, pose: 'tient', tient: 'limace', taille: 66 }]] } },
      { t: 'Se raconter ce qu’on a cru', i: 'ecoute', dit: '« Moi, j’ai cru que… » « Non, moi, j’ai cru que… » C’est un peu gênant, et ça fait un bien fou.', s: { v: [230, 640], g: [['jade', 420, 'gene', { t: 1 }], ['noe', 640, 'soulage', { t: -1 }]] } },
      { t: 'Refaire une enveloppe', i: 'enveloppe', dit: 'Celle-ci, Noé la donne de la main à la main. Avec une fusée plus grosse.', s: { v: [230, 640], g: [['jade', 640, 'joie', { t: -1 }], ['noe', 400, 'joie1', { t: 1, pose: 'tend', tient: 'enveloppe', taille: 70 }]] } }] },
    fin: { t: 'Samedi, Jade arrive la première. Dans son paquet, il y a un livre. Sur les limaces, évidemment.', s: { v: [230, 640], g: [['jade', 410, 'joie3', { t: 1, pose: 'tient', tient: 'limace', taille: 66 }], ['noe', 660, 'joie3', { t: -1 }]] } },
    vrai: { t: 'Attends-tu une réponse de quelqu’un ? Va lui poser la question toi-même, de vive voix.', i: 'enveloppe' } });
})();

/* ---------------------------------------------------------------- 7. Le surnom (rire pour cacher) */
(function () {
  var th = { v: [220, 620], g: [['theo', 390, 'joie1', { t: 1 }], ['idris', 650, 'joie1', { t: 1, pose: 'poings' }]] };
  var id = { v: [230, 620], g: [['theo', 400, 'joie1', { t: 1, z: 1.08, pose: 'signe' }], ['idris', 670, 'decu', { t: 1, pose: 'poings' }]] };
  L.push({ id: 'surnom', titre: 'Le surnom', lieu: 'cour',
    couv: { v: [230, 600], g: [['theo', 400, 'joie3', { t: 1 }], ['idris', 650, 'gene', { t: 1, pose: 'poings' }]] },
    a: { qui: 'theo', pas: [
      { t: 'Tu es Théo. Tu trouves des surnoms à tout le monde. Idris, c’est « Microbe ».', p: 'Il est petit, il est rapide : c’est parfait !', i: 'microbe', s: sc(th, { g: [['theo', 390, 'fier', { t: 1 }], ['idris', 680, 'calme', { t: -1, court: 1 }]], o: [['ballonfoot', 770, 446, 56]] }) },
      { t: '« Allez, Microbe ! » Toute l’équipe rit. Idris rit aussi.', p: 'Il adore ça. Je suis drôle, quand même.', i: 'rire', s: { v: [200, 680], dit: ['theo', 'Allez,', 'Microbe !'], g: [['felix', 560, 'joie3', { t: 1, z: .94, y: 422 }], ['theo', 380, 'joie3', { t: 1 }], ['idris', 740, 'joie1', { t: -1 }]] } },
      { regarde: 'Idris rit. Mais regarde mieux.', s: th, c: [
        { x: 650, y: 304, n: 'Son visage', t: 'La bouche rit. Les yeux, eux, regardent ailleurs.' },
        { x: 706, y: 384, n: 'Ses mains', t: 'Ses poings sont tout serrés.' },
        { x: 632, y: 446, n: 'Ses pieds', t: 'Ils sont collés au sol. Ces pieds-là n’ont plus envie de courir.' }] },
      { essaie: 'Que fais-tu ?', s: th, c: [
        { t: 'Le dire encore plus fort', i: 'crier', dit: 'Les rires aussi sont plus forts. Idris sort du terrain. « Je vais boire », dit-il.', s: sc(th, { g: [['theo', 390, 'joie3', { t: 1 }], ['idris', 740, 'tristesse1', { t: 1 }]] }) },
        { t: 'L’appeler par son prénom', i: 'coeur', dit: '« Idris, à toi ! » Il lève la tête d’un coup. Ça faisait longtemps.', s: sc(th, { dit: ['theo', 'Idris,', 'à toi !'], g: [['theo', 390, 'joie1', { t: 1 }], ['idris', 660, 'surprise', { t: -1 }]] }) },
        { t: 'Demander : « Ce surnom te plaît ? »', i: 'question', dit: 'Idris hésite. Il faut du courage pour répondre. « Non. Pas du tout. »', s: sc(th, { g: [['theo', 390, 'surprise', { t: 1, pose: 'bas' }], ['idris', 660, 'inquiet', { t: -1 }]] }) }] }],
      devine: { q: 'À ton avis, pourquoi Idris riait-il ?', c: [{ t: 'Pour cacher sa peine', i: 'cache' }, { t: 'Parce que c’est drôle', i: 'rire' }, { t: 'On le chatouillait', i: 'main' }], vrai: 'Idris riait pour que personne ne voie que ça lui faisait mal.' } },
    b: { qui: 'idris', pas: [
      { t: 'Tu es Idris. Un jour, Théo t’a appelé « Microbe ». Le lendemain, toute la classe le disait.', p: 'Un microbe, on s’en débarrasse avec du savon.', i: 'microbe', s: { v: [250, 580], g: [['theo', 380, 'joie1', { t: 1, z: 1.05 }], ['idris', 660, 'tristesse1', { t: 1 }]] } },
      { t: '« Allez, Microbe ! » Tout le monde rit. Alors tu ris aussi.', p: 'Si je ris, ça passera plus vite.', i: 'cache', s: { v: [220, 660], dit: ['theo', 'Allez,', 'Microbe !'], g: [['felix', 540, 'joie3', { t: 1, z: 1, y: 422 }], ['theo', 370, 'joie3', { t: 1, z: 1.1 }], ['idris', 740, 'gene', { t: 1, pose: 'poings' }]] } },
      { regarde: 'Et si tu regardais Théo ?', s: sc(id, { o: [['gourde', 290, 448, 84]] }), c: [
        { x: 400, y: 228, n: 'Son visage', t: 'Il te sourit vraiment. C’est presque plus difficile que s’il était méchant.' },
        { x: 290, y: 410, n: 'Sa gourde', t: 'Quelqu’un y a dessiné une patate, avec un cœur. Bizarre…' },
        { x: 486, y: 256, n: 'Sa main', t: 'Elle est levée pour que tu tapes dedans. Il te croit content.' }] },
      { essaie: 'Que fais-tu ?', s: id, c: [
        { t: '« Arrête. Ça ne me fait pas rire. »', i: 'stop', dit: 'Théo devient tout rouge. « Mais… tu riais ! » Oui. Et maintenant, il sait.', s: sc(id, { g: [['theo', 400, 'gene', { t: 1, z: 1.08 }], ['idris', 670, 'colere1', { t: -1, pose: 'hanches' }]] }) },
        { t: 'Lui trouver un surnom pire', i: 'crier', dit: '« Grande Asperge ! » Tout le monde rit, sauf deux personnes : Théo, et toi.', s: { v: [220, 660], dit: ['idris', 'Grande', 'Asperge !'], g: [['felix', 540, 'joie3', { t: 1, y: 422 }], ['theo', 370, 'tristesse1', { t: 1, z: 1.1 }], ['idris', 740, 'decu', { t: -1 }]] } },
        { t: 'En parler à la maîtresse', i: 'adulte', dit: 'Elle écoute jusqu’au bout. « Veux-tu que je sois là quand tu lui parleras ? » À deux, c’est moins dur.', s: { v: [250, 600], g: [['maitresse', 420, 'calme', { t: 1, pose: 'joint' }], ['idris', 660, 'soulage', { t: -1 }]] } }] }],
      devine: { q: 'À ton avis, que pense Théo ?', c: [{ t: '« Je veux lui faire mal »', i: 'orage' }, { t: '« Il adore ce surnom »', i: 'rire' }, { t: '« Il est trop petit »', i: 'microbe' }], vrai: 'Théo croyait qu’Idris adorait ce surnom. Il ne voulait pas blesser, et pourtant ça blessait.' } },
    ensemble: [
      { t: 'Les rires', s: { v: [130, 710], g: [['theo', 310, 'joie3', { t: 1 }], ['idris', 670, 'gene', { t: 1, pose: 'poings' }]] }, a: ['Il rit, donc il aime ça.', 'rire'], b: ['Je ris, comme ça on ne voit rien.', 'cache'] },
      { t: 'Le secret de la gourde', s: { v: [130, 710], g: [['theo', 310, 'joie1', { t: 1 }], ['idris', 670, 'surprise', { t: -1, pose: 'bas' }]], o: [['gourde', 200, 448, 90]] }, a: ['Chez moi, on m’appelle Patate. Ça veut dire : on t’aime.', 'patate'], b: ['Moi, Microbe, ça me dit : tu ne comptes pas.', 'microbe'] },
      { t: 'Les deux sont vrais', s: { v: [130, 710], g: [['theo', 310, 'gene', { t: 1 }], ['idris', 670, 'neutre', { t: -1 }]] }, a: ['Je ne voulais pas lui faire mal.', 'coeur'], b: ['Ça faisait mal quand même.', 'cassecoeur'] }],
    suite: { q: 'Comment Théo peut-il réparer ?', s: { v: [230, 620], g: [['theo', 410, 'gene', { t: 1 }], ['idris', 660, 'neutre', { t: -1 }]] }, c: [
      { t: 'Demander comment il veut s’appeler', i: 'question', dit: '« Idris. C’est mon nom, et je l’aime bien. » C’est simple, et c’est noté.', s: { v: [230, 620], g: [['theo', 410, 'joie1', { t: 1 }], ['idris', 660, 'fier', { t: -1 }]] } },
      { t: 'Demander pardon devant l’équipe', i: 'equipe', dit: 'Il l’avait dit devant tous, il le répare devant tous. Ses oreilles sont rouges, mais sa voix tient bon.', s: { v: [200, 680], g: [['felix', 560, 'surprise', { t: -1, z: .94, y: 422, pose: 'bas' }], ['theo', 380, 'gene', { t: 1, pose: 'coeur' }], ['idris', 740, 'soulage', { t: -1 }]] } },
      { t: 'Prévenir les autres', i: 'main', dit: 'Au premier « Microbe », Théo répond : « Il s’appelle Idris. » Il n’y en a pas eu de deuxième.', s: { v: [200, 680], g: [['felix', 280, 'gene', { t: 1, z: .94, y: 422 }], ['theo', 500, 'calme', { t: -1, pose: 'hanches' }], ['idris', 740, 'joie1', { t: -1 }]] } }] },
    fin: { t: '« Et toi, tu veux qu’on t’appelle Patate ? » demande Idris. « Ah non ! Ça, c’est réservé à mon papi. »', s: { v: [230, 620], g: [['theo', 410, 'joie3', { t: 1 }], ['idris', 660, 'joie3', { t: -1 }]], o: [['patate', 536, 446, 72]] } },
    vrai: { t: 'Connais-tu quelqu’un qui a un surnom ? Demande-lui, en tête à tête, s’il l’aime vraiment.', i: 'coeur', plus: 'Si des moqueries reviennent souvent, dis-le à un adulte de confiance. En France, on peut aussi appeler le 3018, c’est gratuit.' } });
})();

/* ---------------------------------------------------------------- 8. Le pull qui pique (dire la vérité avec douceur) */
(function () {
  var el = { v: [210, 660], g: [['mamie', 690, 'inquiet', { t: -1, pans: 1, pose: 'joint' }], ['elio', 390, 'gene', { t: 1, pull: 1, pose: 'gratte' }]] };
  var mm = { v: [270, 640], g: [['elio', 420, 'gene', { t: 1, pull: 1, pose: 'gratte' }], ['mamie', 700, 'inquiet', { t: -1 }]] };
  L.push({ id: 'pull', titre: 'Le pull qui pique', lieu: 'salon',
    couv: { v: [230, 640], g: [['mamie', 690, 'joie1', { t: -1 }], ['elio', 410, 'gene', { t: 1, pull: 1, pose: 'gratte' }]] },
    a: { qui: 'elio', pas: [
      { t: 'Tu es Élio. C’est ton anniversaire. Mamie te tend un gros paquet tout mou.', p: 'Mou ? Alors, ce n’est pas le robot.', i: 'robot', s: { v: [210, 660], g: [['mamie', 690, 'joie', { t: -1, pose: 'coeur' }], ['elio', 400, 'inquiet', { t: 1, pose: 'tient', tient: 'paquetmou', taille: 92 }]] } },
      { t: 'C’est un pull. Avec un hérisson dessus. Et il pique comme un vrai hérisson.', p: 'Au secours. Et tout le monde me regarde.', i: 'herisson', s: el },
      { regarde: 'Avant de répondre, où veux-tu regarder ?', s: el, c: [
        { x: 390, y: 356, n: 'Le pull', t: 'Des centaines de petites mailles, une par une. Et ton prénom brodé, à l’intérieur.' },
        { x: 690, y: 356, n: 'Les mains de Mamie', t: 'Elle a un pansement sur le pouce.' },
        { x: 690, y: 226, n: 'Le visage de Mamie', t: 'Elle attend. Elle respire à peine.' }] },
      { essaie: 'Que dis-tu ?', s: el, c: [
        { t: '« Je l’adore ! Je l’adore ! »', i: 'promis', dit: 'Mamie est ravie. Elle te promet le bonnet, l’écharpe et les chaussettes. Assortis.', s: sc(el, { g: [['mamie', 690, 'joie3', { t: -1 }], ['elio', 390, 'peur', { t: 1, pull: 1 }]] }) },
        { t: 'Faire la grimace', i: 'grimace', dit: 'Mamie ne dit rien. Elle plie le papier cadeau, lentement, en tout petits carrés.', s: sc(el, { g: [['mamie', 690, 'tristesse1', { t: 1, pose: 'joint' }], ['elio', 390, 'degout', { t: 1, pull: 1 }]] }) },
        { t: 'Dire merci, et dire qu’il pique', i: 'coeur', dit: '« Merci d’avoir fait tout ça pour moi. Il est drôle, ce hérisson ! Mais… il pique. » Mamie éclate de rire.', s: sc(el, { g: [['mamie', 690, 'joie3', { t: -1 }], ['elio', 390, 'soulage', { t: 1, pull: 1 }]] }) }] }],
      devine: { q: 'À ton avis, à quoi pense Mamie ?', c: [{ t: '« Il est mal élevé »', i: 'orage' }, { t: '« Et si ça ne lui plaisait pas ? »', i: 'question' }, { t: '« J’ai faim »', i: 'anniv' }], vrai: 'Mamie avait peur que le pull ne plaise pas. Elle y pensait depuis trois semaines.' } },
    b: { qui: 'mamie', pas: [
      { t: 'Cette fois, tu es la mamie ! Depuis trois semaines, tu tricotes en secret, le soir.', p: 'Petit, il aimait tant les hérissons !', i: 'herisson', s: { v: [400, 560], g: [['mamie', 700, 'joie1', { t: -1, pose: 'tient', tient: 'aiguilles', taille: 84 }]] } },
      { t: 'Aïe ! Tu te piques le pouce. Tu défais une manche, et tu recommences.', p: 'Et s’il était trop grand, maintenant, pour les hérissons ?', i: 'pansement', s: { v: [400, 560], g: [['mamie', 700, 'inquiet', { t: -1, pose: 'tient', tient: 'pull', taille: 96 }]] } },
      { t: 'Le grand jour ! Élio ouvre le paquet. Son sourire met deux secondes à arriver.', p: 'Deux secondes… C’est long, deux secondes.', i: 'sablier', s: sc(mm, { g: [['elio', 420, 'neutre', { t: 1, pose: 'tient', tient: 'pull', taille: 92 }], ['mamie', 700, 'inquiet', { t: -1 }]] }) },
      { essaie: 'Que dit la mamie ?', s: mm, c: [
        { t: '« Il te plaît, hein ? »', i: 'pull', dit: 'Élio dit oui très vite, en se grattant le cou. Ce n’est pas tout à fait un oui.', s: sc(mm, { g: [['elio', 420, 'gene', { t: -1, pull: 1 }], ['mamie', 700, 'inquiet', { t: -1 }]] }) },
        { t: '« Dis-moi la vérité, je suis solide »', i: 'ecoute', dit: '« Il est beau… et il pique. » Voilà, c’est dit. Et le plafond ne s’est pas écroulé.', s: sc(mm, { g: [['elio', 420, 'soulage', { t: 1, pull: 1 }], ['mamie', 700, 'joie1', { t: -1 }]] }) },
        { t: 'Raconter le pull de ta grand-mère', i: 'livre', dit: '« Le mien était vert. Il piquait tant que je l’ai donné à l’épouvantail ! » Élio rit, et il ose tout te dire.', s: sc(mm, { g: [['elio', 420, 'joie3', { t: 1, pull: 1 }], ['mamie', 700, 'joie', { t: -1 }]] }) }] }],
      devine: { q: 'À ton avis, pourquoi Élio ne dit-il pas la vérité ?', c: [{ t: 'Il a peur de faire de la peine', i: 'cassecoeur' }, { t: 'Il a perdu sa voix', i: 'silence' }, { t: 'Il adore ce pull', i: 'coeur' }], vrai: 'Élio avait peur de faire de la peine à Mamie. Alors il se grattait en silence.' } },
    ensemble: [
      { t: 'Le paquet est ouvert', s: { v: [160, 700], g: [['elio', 330, 'gene', { t: 1, pull: 1, pose: 'gratte' }], ['mamie', 680, 'inquiet', { t: -1 }]] }, a: ['Il faut que j’aie l’air content.', 'promis'], b: ['Pourvu qu’il soit content !', 'question'] },
      { t: 'Les deux secondes', s: { v: [160, 700], g: [['elio', 330, 'inquiet', { t: 1, pull: 1 }], ['mamie', 680, 'neutre', { t: -1 }]] }, a: ['Si je le dis, elle aura de la peine.', 'cassecoeur'], b: ['Il n’ose pas me le dire.', 'silence'] },
      { t: 'Le vrai cadeau', s: { v: [160, 700], g: [['elio', 330, 'surprise', { t: 1, pull: 1, pose: 'coeur' }], ['mamie', 680, 'repos', { t: -1, pose: 'coeur' }]] }, a: ['Elle a pensé à moi, à chaque maille.', 'pull'], b: ['Je pensais à lui, à chaque maille.', 'coeur'] }],
    suite: { q: 'Que faire du hérisson ?', s: { v: [230, 640], g: [['elio', 410, 'joie1', { t: 1, pose: 'tient', tient: 'pull', taille: 92 }], ['mamie', 680, 'joie1', { t: -1 }]] }, c: [
      { t: 'En faire un coussin', i: 'coussin', dit: 'On le remplit, on le ferme. Le hérisson ne pique plus personne, et il garde le lit.', s: { v: [230, 640], g: [['elio', 410, 'joie', { t: 1 }], ['mamie', 680, 'fier', { t: -1 }]], o: [['coussin', 545, 446, 110]] } },
      { t: 'Mettre un t-shirt dessous', i: 'tshirt', dit: 'Avec un t-shirt en dessous, ça pique beaucoup moins. Le dimanche seulement : c’est un accord.', s: { v: [230, 640], g: [['elio', 410, 'fier', { t: 1, pull: 1 }], ['mamie', 680, 'joie1', { t: -1 }]] } },
      { t: 'Apprendre à tricoter', i: 'aiguilles', dit: 'Élio fait six mailles en une heure. Il ne regarde plus jamais un pull de la même façon.', s: { v: [230, 640], g: [['elio', 410, 'surprise', { t: 1, pose: 'tient', tient: 'aiguilles', taille: 78 }], ['mamie', 680, 'joie', { t: -1 }]] } }] },
    fin: { t: 'L’année d’après, Mamie demande d’abord : « Qu’est-ce qui te ferait plaisir ? » « Un après-midi avec toi. Sans laine ! »', s: { v: [230, 640], g: [['elio', 430, 'joie3', { t: 1 }], ['mamie', 670, 'joie3', { t: -1 }]] } },
    vrai: { t: 'Pense à un cadeau que tu as reçu. Demande à la personne comment elle l’a choisi.', i: 'cadeau' } });
})();

window.DeuxCotes = L;
})();
