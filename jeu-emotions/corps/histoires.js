/* Mon corps est à moi — les situations, en trois marches.
   Une situation : { id, lieu, t: ce qui se passe, q: question, s: scène, c: [{ t, i: dessin, ok, r: ce que l'on apprend, s: la scène après }] }.
   Une réponse qui ne va pas est expliquée, sans reproche, et l'on essaie autrement. Aucun mot qui fait peur ; rien n'est demandé sur la vie de l'enfant ; rien n'est gardé.
   Les sources : outils-jeux/sources.md, « Mon corps est à moi ». Ne pas changer une phrase sans les relire.
   Une scène : { g: [[qui, x, visage, { pose, t }]], o: [[objet, x, bas, taille]], dit: [qui, ligne, ligne] } */
(function () {
'use strict';
window.MonCorps = {
  /* ------------------------------ 1. deux images, une phrase, tout est dit à voix haute */
  1: [
    { id: 'calin', lieu: 'parc', t: 'Lila est contente de voir Anouk. Elle a envie d’un câlin.', q: 'Que fait Lila ?',
      s: { g: [['lila', 350, 'joie', { t: 1, pose: 'ecarte' }], ['anouk', 620, 'calme', { t: -1 }]] }, c: [
      { t: 'Elle demande : « Je peux ? »', i: 'question', ok: 1, r: 'Anouk dit oui ! Un câlin, c’est bien quand on en a envie toutes les deux.', s: { g: [['lila', 430, 'joie1', { t: 1, pose: 'serre' }], ['anouk', 545, 'joie1', { t: -1, pose: 'coeur' }]] } },
      { t: 'Elle la serre, sans demander.', i: 'serrer', r: 'Oh ! Anouk est surprise. Elle n’était pas prête. Avant un câlin, on demande.', s: { g: [['lila', 400, 'gene', { t: 1 }], ['anouk', 640, 'surprise', { t: -1, pose: 'recule' }]] } }] },
    { id: 'non', lieu: 'cour', t: 'Aujourd’hui, Anouk n’a pas envie d’un câlin.', q: 'Que fait Lila ?',
      s: { g: [['lila', 350, 'calme', { t: 1 }], ['anouk', 620, 'calme', { t: -1, pose: 'recule' }]], dit: ['anouk', 'Non, pas', 'maintenant.'] }, c: [
      { t: 'Elle le fait quand même.', i: 'serrer', r: 'Anouk n’est pas contente. Quand quelqu’un dit non, on s’arrête.', s: { g: [['lila', 400, 'gene', { t: 1 }], ['anouk', 640, 'colere1', { t: -1, pose: 'croise' }]] } },
      { t: 'Elle lui fait coucou.', i: 'signe', ok: 1, r: 'Anouk lui fait coucou aussi. On peut être amies sans câlin.', s: { g: [['lila', 350, 'joie', { t: 1, pose: 'signe' }], ['anouk', 620, 'joie1', { t: -1, pose: 'signe' }]] } }] },
    { id: 'bisou', lieu: 'salon', t: 'Mamie demande un bisou. Lila aime Mamie, mais elle n’a pas envie d’un bisou.', q: 'Que peut faire Lila ?',
      s: { g: [['lila', 350, 'gene', { t: 1, pose: 'dos' }], ['mamie', 620, 'joie1', { t: -1 }]], dit: ['mamie', 'Un bisou ?'] }, c: [
      { t: 'Dire : « Non merci, Mamie. »', i: 'non', ok: 1, r: 'Mamie dit : « D’accord ! » On a le droit de dire non, même à quelqu’un que l’on aime. Et l’on s’aime toujours.', s: { g: [['lila', 350, 'joie1', { t: 1, pose: 'signe' }], ['mamie', 620, 'joie1', { t: -1, pose: 'signe' }]] } },
      { t: 'Faire le bisou quand même.', i: 'bisou', r: 'Lila n’est pas à l’aise. Elle n’est pas obligée. Son corps est à elle.', s: { g: [['lila', 440, 'tristesse1', { t: 1, pose: 'joint' }], ['mamie', 620, 'surprise', { t: -1 }]] } }] },
    { id: 'chatouilles', lieu: 'chambre', t: 'Oscar chatouille Idris. Idris rit, et il dit stop.', q: 'Que fait Oscar ?',
      s: { g: [['oscar', 390, 'joie1', { t: 1, pose: 'tend' }], ['idris', 560, 'joie', { t: -1, pose: 'recule' }]], dit: ['idris', 'Stop !'] }, c: [
      { t: 'Il continue, puisque Idris rit.', i: 'continue', r: 'Idris n’aime plus le jeu. On peut rire et avoir envie que ça s’arrête. Stop veut dire stop.', s: { g: [['oscar', 400, 'gene', { t: 1 }], ['idris', 600, 'colere1', { t: -1, pose: 'croise' }]] } },
      { t: 'Il s’arrête tout de suite.', i: 'stop', ok: 1, r: 'Idris est content : Oscar l’a écouté. Ils choisissent un autre jeu.', s: { g: [['oscar', 340, 'joie1', { t: 1 }], ['idris', 620, 'joie', { t: -1, pose: 'haut' }]], o: [['cubes', 480, 450, 90]] } }] },
    { id: 'porte', lieu: 'salon', t: 'Félix est aux toilettes. Zoé voudrait y aller aussi.', q: 'Que fait Zoé ?',
      s: { g: [['zoe', 370, 'calme', { t: 1 }]], o: [['porte', 620, 452, 270]] }, c: [
      { t: 'Elle frappe et elle attend.', i: 'frapper', ok: 1, r: 'Félix est tranquille. Aux toilettes, on a le droit d’être seul.', s: { g: [['zoe', 370, 'joie1', { t: 1, pose: 'joint' }]], o: [['porte', 620, 452, 270]], voix: [620, 'J’ai presque fini !'] } },
      { t: 'Elle ouvre la porte.', i: 'ouvrir', r: 'Félix est gêné. Il crie : « Ferme ! » Quand la porte est fermée, on frappe d’abord.', s: { g: [['zoe', 370, 'gene', { t: 1, pose: 'bouche' }]], o: [['porte', 620, 452, 270]], voix: [620, 'Ferme !'] } }] },
    { id: 'ventre', lieu: 'classe', t: 'Un grand a dit à Kenji : « C’est un secret, ne le dis à personne. » Depuis, Kenji a mal au ventre.', q: 'Que peut faire Kenji ?',
      s: { g: [['kenji', 480, 'inquiet', { pose: 'coeur' }]], o: [['noeud', 590, 300, 90]] }, c: [
      { t: 'Le garder pour lui.', i: 'bouche', r: 'Kenji a encore mal au ventre. Un secret qui rend triste, on le dit à un adulte.', s: { g: [['kenji', 480, 'tristesse1', { pose: 'coeur' }]], o: [['noeud', 590, 300, 120]] } },
      { t: 'Le dire à sa maîtresse.', i: 'oreille', ok: 1, r: 'La maîtresse l’écoute et va l’aider. Kenji se sent mieux. Il a bien fait de parler.', s: { g: [['kenji', 380, 'soulage', { t: 1 }], ['maitresse', 600, 'calme', { t: -1, pose: 'coeur' }]] } }] }
  ],
  /* ------------------------------ 2. trois réponses */
  2: [
    { id: 'maillot', lieu: 'jardin', t: 'Ce qui est sous le maillot de bain, c’est privé.', q: 'Qu’est-ce que ça veut dire ?',
      s: { g: [['noe', 360, 'calme', { t: 1, pose: 'gratte' }]], o: [['maillots', 610, 400, 220]] }, c: [
      { t: 'C’est à moi : personne n’y touche et personne ne le regarde pour jouer.', i: 'cadenas', ok: 1, r: 'Oui. Pour te laver ou te soigner, un adulte de confiance peut t’aider. Il t’explique ce qu’il fait, et tu peux poser des questions.' },
      { t: 'C’est sale, il ne faut pas en parler.', i: 'bouche', r: 'Pas du tout ! Toutes les parties du corps sont normales. Tu peux en parler à un adulte de confiance.' },
      { t: 'On peut le montrer, si c’est un jeu.', i: 'oeil', r: 'Non, même pour jouer. Et si quelqu’un te le demande, tu dis non et tu le racontes à un adulte de confiance.' }] },
    { id: 'piqure', lieu: 'salon', t: 'Chez le docteur, Idris doit avoir une piqûre. Il n’en a pas envie.', q: 'Qu’est-ce qui peut l’aider ?',
      s: { g: [['idris', 380, 'inquiet', { t: 1, pose: 'joint' }], ['papa', 600, 'calme', { t: -1 }]], o: [['pansement', 480, 250, 80]] }, c: [
      { t: 'Partir en courant.', i: 'partir', r: 'Idris a le droit d’avoir peur. Mais ce soin le protège : mieux vaut le dire, et demander de l’aide.' },
      { t: 'Ne rien dire du tout.', i: 'bouche', r: 'Si Idris ne dit rien, personne ne sait qu’il a peur. Il peut en parler.' },
      { t: 'Demander pourquoi, choisir le bras et tenir la main de Papa.', i: 'question', ok: 1, r: 'Le docteur explique, et Papa reste là. Pour se soigner, on ne choisit pas tout, mais on a le droit de comprendre.', s: { g: [['idris', 430, 'soulage', { t: 1, pose: 'tend' }], ['papa', 580, 'joie1', { t: -1 }]] } }] },
    { id: 'avis', lieu: 'cour', t: 'Noé a dit oui pour jouer à la bagarre. Au milieu du jeu, il ne veut plus.', q: 'A-t-il le droit d’arrêter ?',
      s: { g: [['noe', 370, 'gene', { t: 1, pose: 'recule' }], ['felix', 600, 'joie', { t: -1, pose: 'haut' }]] }, c: [
      { t: 'Non : il a dit oui, il doit finir.', i: 'continue', r: 'Un oui n’est pas pour toujours. On peut dire oui, puis non.' },
      { t: 'Oui : on peut changer d’avis.', i: 'stop', ok: 1, r: 'Oui, à tout moment, et sans dire pourquoi. Félix s’arrête, et ils jouent à autre chose.', s: { g: [['noe', 370, 'joie1', { t: 1, pose: 'tend' }], ['felix', 600, 'joie1', { t: -1 }]], o: [['ballon', 485, 452, 80]] } },
      { t: 'Il doit faire semblant de s’amuser.', i: 'masque', r: 'S’il fait semblant, Félix ne peut pas savoir. Noé peut le dire : « J’arrête. »' }] },
    { id: 'surprise', lieu: 'salon', t: 'Trois enfants ont un secret.', q: 'Lequel peut-on garder ?',
      s: { g: [['anouk', 270, 'joie', { pose: 'chut' }], ['theo', 480, 'inquiet', { pose: 'dos' }], ['rosa', 690, 'tristesse1', { pose: 'joint' }]], v: [130, 700] }, c: [
      { t: '« On m’a fait mal, et je ne dois pas le dire. »', i: 'noeud', r: 'Celui-là, on le dit, même si l’on a promis. Un secret ne doit jamais faire mal.' },
      { t: '« On m’a touché comme je n’aime pas, et c’est notre secret. »', i: 'cadenas', r: 'Celui-là, on le dit, même si l’on a promis. Et ce n’est jamais la faute de l’enfant.' },
      { t: '« On prépare l’anniversaire de Papa. Chut ! »', i: 'gateau', ok: 1, r: 'Oui ! C’est une surprise : elle rend content, et bientôt tout le monde la saura.', s: { g: [['anouk', 370, 'joie', { t: 1, pose: 'haut' }], ['papa', 610, 'joie1', { t: -1, pose: 'bouche' }]], o: [['gateau', 485, 452, 100]] } }] },
    { id: 'bonbons', lieu: 'parc', t: 'Un grand donne des bonbons à Rosa. Il dit : « Si tu gardes notre secret, tu en auras d’autres. »', q: 'Que fait Rosa ?',
      s: { g: [['rosa', 480, 'gene', { pose: 'recule' }]], o: [['cadeau', 620, 452, 90]] }, c: [
      { t: 'Elle s’en va et le raconte à un adulte de confiance.', i: 'oreille', ok: 1, r: 'Oui. Un adulte de confiance ne demande pas à un enfant de garder un secret qui le gêne.', s: { g: [['rosa', 380, 'soulage', { t: 1 }], ['mamie', 600, 'calme', { t: -1, pose: 'coeur' }]] } },
      { t: 'Elle garde le secret, puisqu’il y a un cadeau.', i: 'cadeau', r: 'Un cadeau ne t’oblige à rien. Même après l’avoir pris, tu peux tout raconter.' },
      { t: 'Elle le raconte seulement à son doudou.', i: 'doudou', r: 'Un doudou console bien, mais il ne peut pas aider. Un adulte, oui.' }] },
    { id: 'occupe', lieu: 'salon', t: 'Théo veut dire une chose importante. Mais Papa est pressé, il n’écoute pas.', q: 'Que fait Théo ?',
      s: { g: [['theo', 370, 'inquiet', { t: 1, pose: 'tend' }], ['papa', 620, 'calme', { t: 1, pose: 'marche' }]] }, c: [
      { t: 'Il n’en parle plus jamais.', i: 'bouche', r: 'Ce serait dommage : Papa n’a pas compris que c’était important. Théo peut réessayer.' },
      { t: 'Il recommence, ou il va voir un autre adulte.', i: 'oreille', ok: 1, r: 'Oui ! On recommence jusqu’à ce que quelqu’un écoute vraiment.', s: { g: [['theo', 370, 'soulage', { t: 1 }], ['maitresse', 600, 'joie1', { t: -1, pose: 'coeur' }]] } },
      { t: 'Il se dit que ce n’est pas grave.', i: 'masque', r: 'Si cela le gêne, alors cela compte. Ce que l’on ressent est important.' }] }
  ],
  /* ------------------------------ 3. les amis, les images, et aider quelqu'un */
  3: [
    { id: 'silence', lieu: 'cour', t: 'Zoé demande à Ismaël : « Je peux te tenir la main ? » Il ne répond pas et regarde ses pieds.', q: 'Qu’est-ce que Zoé comprend ?',
      s: { g: [['zoe', 370, 'joie1', { t: 1, pose: 'tend' }], ['ismael', 610, 'gene', { t: 1, pose: 'dos' }]] }, c: [
      { t: 'Il n’a pas dit non, donc c’est oui.', i: 'continue', r: 'Certains n’osent pas dire non. Ne rien dire, hésiter, ce n’est pas un oui.' },
      { t: 'Elle doit le redemander encore et encore.', i: 'crier', r: 'À force d’insister, on obtient parfois un faux oui. Un vrai oui est libre.' },
      { t: 'Ce n’est pas un oui : elle ne prend pas sa main.', i: 'stop', ok: 1, r: 'Oui. Sans un vrai oui, c’est non. Elle lui dit : « Pas de souci ! »', s: { g: [['zoe', 370, 'joie1', { t: 1 }], ['ismael', 610, 'soulage', { t: -1 }]] } }] },
    { id: 'pression', lieu: 'parc', t: 'Félix dit à Jade : « Si tu étais vraiment mon amie, tu le ferais. » Jade n’en a pas envie.', q: 'Que peut-elle répondre ?',
      s: { g: [['felix', 370, 'colere1', { t: 1, pose: 'hanches' }], ['jade', 610, 'gene', { t: -1, pose: 'joint' }]] }, c: [
      { t: '« Je suis ton amie, et c’est non. »', i: 'non', ok: 1, r: 'Les deux sont vrais en même temps. Un ami peut être déçu, mais il accepte un non.', s: { g: [['felix', 370, 'decu', { t: 1 }], ['jade', 610, 'calme', { t: -1, pose: 'hanches' }]] } },
      { t: '« Bon, d’accord, mais juste une fois. »', i: 'masque', r: 'Ce oui n’est pas libre : il vient de la peur de perdre un ami. Jade a le droit de dire non, même maintenant.' },
      { t: 'Elle invente une excuse.', i: 'question', r: 'C’est permis, si dire non est trop difficile ! Mais elle n’a pas besoin d’excuse : « Non » suffit.' }] },
    { id: 'photo', lieu: 'classe', t: 'Théo a pris une photo de Maud avec une drôle de tête. Il veut l’envoyer à la classe.', q: 'Que doit-il faire ?',
      s: { g: [['theo', 360, 'joie', { t: 1, pose: 'tient' }], ['maud', 620, 'inquiet', { t: -1 }]], o: [['photo', 360, 260, 80]] }, c: [
      { t: 'L’envoyer à un seul copain.', i: 'photo', r: 'Ce copain peut l’envoyer à toute l’école. Une fois partie, une photo ne se rattrape plus.' },
      { t: 'Demander à Maud. Si c’est non, il l’efface.', i: 'question', ok: 1, r: 'Oui. L’image de quelqu’un est à lui, comme son corps.', s: { g: [['theo', 370, 'joie1', { t: 1 }], ['maud', 610, 'joie1', { t: -1, pose: 'signe' }]] } },
      { t: 'L’envoyer : c’est pour rire.', i: 'continue', r: 'Pour que ce soit drôle, il faut que Maud rie aussi.' }] },
    { id: 'message', lieu: 'chambre', t: 'Dans un jeu en ligne, quelqu’un que Jade ne connaît pas lui demande une photo d’elle, « sans le dire à personne ».', q: 'Que fait Jade ?',
      s: { g: [['jade', 400, 'inquiet', { t: 1, pose: 'tient' }]], o: [['ecran', 610, 410, 170]] }, c: [
      { t: 'Elle n’envoie rien et montre le message à un adulte.', i: 'oreille', ok: 1, r: 'Oui. Quand quelqu’un demande le silence, c’est justement le moment d’en parler. Et Jade n’a rien fait de mal.', s: { g: [['jade', 380, 'soulage', { t: 1 }], ['papa', 600, 'calme', { t: -1, pose: 'coeur' }]] } },
      { t: 'Elle envoie une photo sans son visage.', i: 'photo', r: 'Non : rien du tout. Et si la photo est déjà partie, on peut le dire : un adulte aidera, sans se fâcher contre elle.' },
      { t: 'Elle efface tout et n’en parle pas.', i: 'bouche', r: 'Ne rien envoyer, c’est très bien. Mais garder le message et le montrer aide à protéger Jade, et d’autres enfants.' }] },
    { id: 'confidence', lieu: 'cour', t: 'Élio dit à Noé : « Quelqu’un me fait du mal. Promets-moi de ne rien dire. »', q: 'Que peut répondre Noé ?',
      s: { g: [['elio', 370, 'tristesse1', { t: 1, pose: 'joint' }], ['noe', 610, 'inquiet', { t: -1, pose: 'coeur' }]] }, c: [
      { t: '« Promis, je ne dirai rien. »', i: 'bouche', r: 'Noé veut être un bon ami. Mais ce secret-là est trop lourd pour deux enfants. Il faut un adulte.' },
      { t: '« Je te crois. Viens, on va le dire ensemble à un adulte. »', i: 'oreille', ok: 1, r: 'C’est ce qui aide le plus : croire, et ne pas laisser Élio seul. Trouver une solution, c’est le travail des adultes.', s: { g: [['elio', 300, 'soulage', { t: 1 }], ['noe', 450, 'calme', { t: 1, pose: 'tend' }], ['maitresse', 650, 'calme', { t: -1, pose: 'coeur' }]], v: [160, 640] } },
      { t: 'Il le raconte à toute la classe.', i: 'crier', r: 'Élio lui a fait confiance. On le dit à un adulte qui peut aider, pas à tout le monde.' }] },
    { id: 'faute', lieu: 'jardin', t: 'Quelqu’un a fait à Ismaël une chose qu’il ne voulait pas. Il n’a pas réussi à dire non.', q: 'Qu’est-ce qui est vrai ?',
      s: { g: [['ismael', 480, 'tristesse1', { pose: 'joint' }]] }, c: [
      { t: 'C’est un peu sa faute.', i: 'noeud', r: 'Non, jamais. Parfois, la surprise ou la peur empêche de parler. La faute est à celui qui l’a fait.' },
      { t: 'C’est trop tard pour en parler.', i: 'sablier', r: 'Ce n’est jamais trop tard : demain, dans un mois, dans dix ans.' },
      { t: 'Ce n’est pas sa faute, et il peut en parler.', i: 'oreille', ok: 1, r: 'Oui. Ce n’est jamais la faute de l’enfant. Et il peut en parler quand il veut.', s: { g: [['ismael', 380, 'soulage', { t: 1 }], ['mamie', 600, 'calme', { t: -1, pose: 'coeur' }]] } }] },
    { id: 'numero', lieu: 'salon', t: 'En France, le 119 est le numéro des enfants en danger ou qui ont un doute.', q: 'Qui répond ?',
      s: { g: [['elio', 380, 'calme', { t: 1, pose: 'tend' }]], o: [['telephone', 610, 430, 190]] }, c: [
      { t: 'Une personne dont le métier est d’écouter et d’aider.', i: 'oreille', ok: 1, r: 'Oui, le jour et la nuit. C’est gratuit, et l’appel ne se voit pas sur la facture.' },
      { t: 'Une machine qui enregistre.', i: 'telephone', r: 'Non : on parle à une vraie personne, à toute heure.' },
      { t: 'On se fait gronder si ce n’est pas grave.', i: 'crier', r: 'Non. On peut appeler même sans être sûr. Personne ne gronde un enfant qui demande de l’aide.' }] }
  ]
};
})();
