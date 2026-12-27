/* Le pays des émotions — les petites histoires. Un habitant vit quelque chose ; l'enfant se demande ce qu'il ressent, puis choisit ce qu'il fait pour lui, et voit ce que cela change.
   Rien n'est noté : ni bonne ni mauvaise réponse, ni points, ni niveau. Un choix qui n'aide pas montre seulement ce qui se passe ; on peut revenir et en essayer un autre.
   Une histoire : { id, titre, icone, lieu, debut: [pages], ressent: { qui, dit }, agir: { q, c: [{ t, i: dessin, dit, g }] }, fin: page, parler: question pour en parler ensemble }
   Une page : { t: texte, g: [[habitant, visage], …], o: objet }. « moi » est le personnage du joueur, là où il agit. */
(function () {
'use strict';
var D = window.Decors, E = '#3d3357';
function svg(d) { return '<svg class="objet" viewBox="0 0 100 100" aria-hidden="true" focusable="false">' + d + '</svg>'; }
Object.assign(D.O, {
  doudou: svg('<g stroke="#a8754c" stroke-width="3"><circle cx="28" cy="24" r="12" fill="#d9a877"/><circle cx="72" cy="24" r="12" fill="#d9a877"/><ellipse cx="50" cy="74" rx="26" ry="22" fill="#d9a877"/><circle cx="50" cy="40" r="27" fill="#e9bf92"/></g><ellipse cx="50" cy="50" rx="12" ry="9" fill="#fff3df"/><g fill="' + E + '"><circle cx="40" cy="36" r="3.5"/><circle cx="60" cy="36" r="3.5"/><ellipse cx="50" cy="46" rx="4.5" ry="3"/></g><path d="M36 66l28 0-14 8z" fill="#ff7d6b"/>'),
  coeur: svg('<path d="M50 86C20 64 8 48 12 32c4-16 26-20 38-2 12-18 34-14 38 2 4 16-8 32-38 54z" fill="#ff8fa8"/><path d="M26 32c2-6 8-8 13-6" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round"/>'),
  parole: svg('<path d="M10 18h80q6 0 6 6v38q0 6-6 6H50L28 88V68H10q-6 0-6-6V24q0-6 6-6z" fill="#9a84dd"/><g fill="#fff"><circle cx="30" cy="43" r="6"/><circle cx="50" cy="43" r="6"/><circle cx="70" cy="43" r="6"/></g>'),
  rire: svg('<circle cx="50" cy="50" r="42" fill="#ffe08a"/><g fill="none" stroke="' + E + '" stroke-width="6" stroke-linecap="round"><path d="M24 42q8-10 16 0M60 42q8-10 16 0"/></g><path d="M28 56h44q-4 24-22 24T28 56z" fill="#a53a4f"/>'),
  silence: svg('<circle cx="50" cy="50" r="42" fill="#ffe08a"/><g fill="none" stroke="' + E + '" stroke-width="6" stroke-linecap="round"><path d="M26 44q8 7 16 0M58 44q8 7 16 0M38 66q12 8 24 0"/></g>'),
  ecoute: svg('<path d="M30 40c0-34 48-34 48 0 0 22-20 22-22 40-2 14-22 14-24 0" fill="#ffd9b8" stroke="#d98f5c" stroke-width="6" stroke-linecap="round"/><path d="M42 42c0-18 24-18 24 0 0 10-10 10-12 18" fill="none" stroke="#d98f5c" stroke-width="6" stroke-linecap="round"/><path d="M12 30q-6 14 0 28M20 36q-3 8 0 16" fill="none" stroke="#9a84dd" stroke-width="5" stroke-linecap="round"/>'),
  loupe: svg('<circle cx="42" cy="42" r="28" fill="#dff3fb" stroke="' + E + '" stroke-width="8"/><path d="M63 63l24 24" stroke="#e98a5c" stroke-width="14" stroke-linecap="round"/>'),
  main: svg('<path d="M30 92C18 78 10 62 14 56c4-5 10 0 16 8V24c0-9 12-9 12 0v24V14c0-9 12-9 12 0v34V20c0-9 12-9 12 0v32V32c0-8 11-8 11 0v32c0 12-6 20-12 28z" fill="#ffc9a3" stroke="#d98f5c" stroke-width="4" stroke-linejoin="round"/>'),
  adulte: svg('<circle cx="38" cy="26" r="16" fill="#ffc9a3"/><path d="M12 92V66q0-20 26-20t26 20v26z" fill="#3fbfa6"/><circle cx="76" cy="54" r="11" fill="#ffc9a3"/><path d="M60 92V80q0-12 16-12t16 12v12z" fill="#ffd166"/>'),
  telephone: svg('<rect x="26" y="6" width="48" height="88" rx="10" fill="' + E + '"/><rect x="32" y="16" width="36" height="62" rx="3" fill="#dff3fb"/><rect x="36" y="22" width="22" height="12" rx="5" fill="#9a84dd"/><rect x="42" y="39" width="22" height="12" rx="5" fill="#3fbfa6"/><rect x="36" y="56" width="22" height="12" rx="5" fill="#9a84dd"/><circle cx="50" cy="86" r="4" fill="#fff"/>'),
  stop: svg('<path d="M32 8h36l24 24v36L68 92H32L8 68V32z" fill="#ff7d6b" stroke="#fff" stroke-width="5"/><path d="M28 50h44" stroke="#fff" stroke-width="12" stroke-linecap="round"/>'),
  cache: svg('<path d="M14 40h72v50H14z" fill="#d9a877"/><path d="M8 30h84v14H8z" fill="#c08b58"/><path d="M40 60h20" stroke="#8a5f38" stroke-width="6" stroke-linecap="round"/><path d="M34 26q-8-10 0-18M66 26q8-10 0-18" fill="none" stroke="#b9a4f0" stroke-width="5" stroke-linecap="round"/>')
});

window.Histoires = {
4: [
  { id: 'tour', titre: 'La tour est tombée', icone: ['mina', 'tristesse'], lieu: '',
    debut: [{ t: 'Mina construit une très haute tour.', g: [['mina', 'joie']], o: 'puzzle' }, { t: 'Patatras ! Tout est par terre.', g: [['mina', 'surprise']], o: 'cubes' }],
    ressent: { qui: 'mina', dit: 'J’avais mis tellement de temps…' },
    agir: { q: 'Que peux-tu faire pour Mina ?', c: [
      { t: 'Ramasser les cubes avec elle', i: 'cubes', dit: 'Vous ramassez les cubes un par un. À deux, c’est moins triste !', g: [['mina', 'joie1'], ['moi', '']] },
      { t: 'T’asseoir à côté d’elle', i: 'silence', dit: 'Tu ne dis rien. Tu es là, tout simplement. Mina pose sa tête sur ton épaule.', g: [['mina', 'repos'], ['moi', '']] },
      { t: 'Dire « ce n’est rien »', i: 'parole', dit: 'Pour Mina, ce n’est pas rien. Elle est encore triste.', g: [['mina', 'tristesse'], ['moi', '']] }] },
    fin: { t: 'Un peu plus tard, Mina recommence. Sa tour est différente, et elle lui plaît aussi.', g: [['mina', 'fier'], ['moi', '']], o: 'puzzle' },
    parler: 'Et toi, est-ce que quelque chose que tu avais fait s’est déjà cassé ?' },
  { id: 'doudou', titre: 'Où est Doudou ?', icone: ['bao', 'tristesse'], lieu: '',
    debut: [{ t: 'Bao va toujours partout avec Doudou.', g: [['bao', 'joie1']], o: 'doudou' }, { t: 'Mais ce soir, Doudou n’est plus là !', g: [['bao', 'inquiet']], o: 'lune' }],
    ressent: { qui: 'bao', dit: 'Sans lui, la nuit me paraît très grande.' },
    agir: { q: 'Que peux-tu faire pour Bao ?', c: [
      { t: 'Chercher avec lui', i: 'loupe', dit: 'Sous le lit ? Non. Derrière la porte ? Non. Bao respire mieux : il ne cherche plus tout seul.', g: [['bao', 'joie1'], ['moi', '']] },
      { t: 'Lui prêter ton doudou', i: 'doudou', dit: 'Bao le serre fort. « Ce n’est pas le mien, mais il est très doux. Merci ! »', g: [['bao', 'soulage'], ['moi', '']], o: 'doudou' },
      { t: 'Lui demander de raconter', i: 'ecoute', dit: 'Bao raconte où il a joué aujourd’hui. Et tout à coup : « Le jardin ! »', g: [['bao', 'surprise'], ['moi', '']] }] },
    fin: { t: 'Doudou était dans l’herbe du jardin, sous le toboggan. Il est un peu mouillé, et très attendu !', g: [['bao', 'joie3'], ['moi', '']], o: 'doudou' },
    parler: 'Et toi, qu’est-ce qui t’aide à t’endormir ?' },
  { id: 'orage', titre: 'Le grand orage', icone: ['zelie', 'peur'], lieu: '',
    debut: [{ t: 'Le ciel devient tout noir.', g: [['zelie', 'inquiet']], o: 'pluie' }, { t: 'Boum ! Le tonnerre gronde. Zélie se cache.', g: [['zelie', 'peur']], o: 'orage' }],
    ressent: { qui: 'zelie', dit: 'Mon cœur bat très vite.' },
    agir: { q: 'Que peux-tu faire pour Zélie ?', c: [
      { t: 'Lui tendre la main', i: 'main', dit: 'Zélie prend ta main. Elle a encore un peu peur, mais elle n’est plus seule.', g: [['zelie', 'inquiet'], ['moi', '']] },
      { t: 'Dire « n’aie pas peur »', i: 'parole', dit: 'Zélie voudrait bien ! Mais la peur ne s’en va pas quand on le lui demande.', g: [['zelie', 'peur'], ['moi', '']] },
      { t: 'Souffler doucement avec elle', i: 'silence', dit: 'Vous soufflez longtemps, comme sur une soupe chaude. Son cœur se calme.', g: [['zelie', 'repos'], ['moi', '']] }] },
    fin: { t: 'L’orage s’éloigne. Le soleil revient, et l’herbe sent bon la pluie.', g: [['zelie', 'joie'], ['moi', '']], o: 'soleil' },
    parler: 'Et toi, de quoi as-tu peur quelquefois ? Qui peut t’aider ?' },
  { id: 'banc', titre: 'La nouvelle', icone: ['nour', 'gene'], lieu: 'cour',
    debut: [{ t: 'Nour arrive dans une nouvelle école.', g: [['nour', 'gene']], o: 'valise' }, { t: 'Les autres jouent. Nour regarde, assise sur le banc.', g: [['nour', 'inquiet'], ['tom', 'joie']], o: 'ballonfoot' }],
    ressent: { qui: 'nour', dit: 'Je ne connais personne, ici.' },
    agir: { q: 'Que peux-tu faire pour Nour ?', c: [
      { t: 'L’inviter à jouer', i: 'ballonfoot', dit: '« Tu veux jouer avec nous ? » Nour se lève d’un bond.', g: [['nour', 'joie'], ['moi', ''], ['tom', 'joie1']], o: 'ballonfoot' },
      { t: 'Lui faire un petit signe', i: 'main', dit: 'Nour te répond d’un tout petit signe. C’est un début !', g: [['nour', 'joie1'], ['moi', '']] },
      { t: 'T’asseoir et dire ton prénom', i: 'parole', dit: '« Moi, c’est Nour. » Elle parle tout bas. Elle a le temps, et toi aussi.', g: [['nour', 'soulage'], ['moi', '']] }] },
    fin: { t: 'Le lendemain, c’est Nour qui te cherche dans la cour.', g: [['nour', 'joie3'], ['moi', '']], o: 'soleil' },
    parler: 'Et toi, comment aimes-tu qu’on t’accueille quand tu ne connais personne ?' }
],
7: [
  { id: 'equipes', titre: 'Le dernier choisi', icone: ['tom', 'gene'], lieu: 'cour',
    debut: [{ t: 'On fait les équipes. Un par un, les noms sont appelés.', g: [['tom', 'joie1'], ['pilou', 'joie'], ['zelie', 'joie']], o: 'equipe' }, { t: 'À la fin, il ne reste que Tom. « Oh non, pas lui ! » dit quelqu’un.', g: [['tom', 'gene'], ['pilou', 'joie1']], o: 'ballonfoot' }],
    ressent: { qui: 'tom', dit: 'J’aurais voulu disparaître dans mes chaussures.' },
    agir: { q: 'Que fais-tu ?', c: [
      { t: 'Dire « Viens avec nous, Tom ! »', i: 'equipe', dit: 'Tom relève la tête. Une seule phrase, dite devant tout le monde, et il court déjà.', g: [['tom', 'soulage'], ['moi', '']] },
      { t: 'Rire avec les autres', i: 'rire', dit: 'Tom rit aussi, mais seulement avec la bouche. Tu remarques ses yeux. Il est encore temps de changer d’avis.', g: [['tom', 'tristesse'], ['moi', ''], ['pilou', 'joie']] },
      { t: 'Aller lui parler après le jeu', i: 'parole', dit: '« Ce n’était pas gentil, tout à l’heure. » Tom souffle : quelqu’un l’a vu.', g: [['tom', 'joie1'], ['moi', '']] }] },
    fin: { t: 'La fois suivante, vous tirez les équipes au sort. Personne n’est le dernier.', g: [['tom', 'joie'], ['moi', ''], ['pilou', 'joie']], o: 'de' },
    parler: 'Comment pourrait-on faire des équipes sans que personne ait mal ?' },
  { id: 'secret', titre: 'Le secret de Mina', icone: ['mina', 'inquiet'], lieu: 'cour',
    debut: [{ t: 'Mina te confie un secret : la nuit, elle dort encore avec une petite lumière.', g: [['mina', 'gene'], ['moi', '']], o: 'lune' }, { t: 'Bao arrive en courant. « Qu’est-ce qu’elle t’a dit ? Allez, dis-moi ! »', g: [['bao', 'joie'], ['moi', '']] }],
    ressent: { qui: 'mina', dit: 'Je t’ai fait confiance. J’espère que tu ne diras rien.' },
    agir: { q: 'Que réponds-tu à Bao ?', c: [
      { t: '« C’est à Mina de le raconter »', i: 'coeur', dit: 'Bao hausse les épaules et passe à autre chose. Mina, elle, te sourit de loin.', g: [['mina', 'soulage'], ['moi', '']] },
      { t: 'Tout lui répéter', i: 'parole', dit: 'Le soir, trois personnes le savent. Mina ne dit plus rien. Tu peux aller la voir et lui demander pardon.', g: [['mina', 'tristesse'], ['moi', ''], ['bao', 'joie1']] },
      { t: 'Ne rien répondre', i: 'silence', dit: 'Bao insiste un peu, puis il oublie. Le secret est toujours bien gardé.', g: [['mina', 'joie1'], ['moi', '']] }] },
    fin: { t: 'Garder un secret qui rend heureux ou un peu gêné, c’est un cadeau. Un secret qui fait peur ou qui fait mal, il faut toujours le dire à un adulte de confiance.', g: [['mina', 'joie'], ['moi', '']], o: 'adulte' },
    parler: 'À quel adulte pourrais-tu confier un secret trop lourd ?' },
  { id: 'moquerie', titre: 'Le dessin de Bao', icone: ['bao', 'gene'], lieu: '',
    debut: [{ t: 'Bao montre le cheval qu’il a dessiné. Il y a passé toute la matinée.', g: [['bao', 'fier'], ['tom', 'calme']], o: 'dessin' }, { t: 'Tom éclate de rire. « On dirait une patate ! »', g: [['bao', 'surprise'], ['tom', 'joie3']], o: 'dessin' }],
    ressent: { qui: 'bao', dit: 'Je n’ai plus envie de montrer mes dessins.' },
    agir: { q: 'Que fais-tu ?', c: [
      { t: 'Dire à Bao ce que tu aimes', i: 'coeur', dit: '« J’aime sa crinière au vent. » Bao regarde son dessin autrement.', g: [['bao', 'joie1'], ['moi', '']], o: 'dessin' },
      { t: 'Dire à Tom que ça blesse', i: 'stop', dit: 'Tom ne s’en était pas rendu compte. « Pardon, Bao. Je voulais juste faire rire. »', g: [['bao', 'soulage'], ['moi', ''], ['tom', 'gene']] },
      { t: 'Regarder ailleurs', i: 'silence', dit: 'Bao plie son dessin en quatre. Il pense que tout le monde est d’accord avec Tom.', g: [['bao', 'tristesse'], ['tom', 'joie1']] }] },
    fin: { t: 'Le lendemain, Bao dessine encore. Et Tom lui demande : « Tu m’apprends les crinières ? »', g: [['bao', 'fier'], ['tom', 'joie1'], ['moi', '']], o: 'dessin' },
    parler: 'Quelle est la différence entre rire avec quelqu’un et rire de quelqu’un ?' },
  { id: 'pardon', titre: 'C’était un accident', icone: ['zelie', 'surprise'], lieu: '',
    debut: [{ t: 'Zélie te prête son vélo tout neuf.', g: [['zelie', 'joie'], ['moi', '']], o: 'velo' }, { t: 'Tu tombes. Toi, ça va. Mais la sonnette est cassée, et Zélie n’a rien vu.', g: [['moi', '']], o: 'velo' }],
    ressent: { qui: 'moi', dit: '' },
    agir: { q: 'Que fais-tu ?', c: [
      { t: 'Le lui dire tout de suite', i: 'parole', dit: 'Zélie est fâchée, un moment. Puis elle dit : « Merci de me l’avoir dit. »', g: [['zelie', 'colere1'], ['moi', '']] },
      { t: 'Cacher la sonnette', i: 'cache', dit: 'Zélie cherche partout. Ton ventre est tout serré. Le dire maintenant est plus dur, mais c’est encore possible.', g: [['zelie', 'inquiet'], ['moi', '']] },
      { t: 'Proposer de réparer ensemble', i: 'trousse', dit: '« J’ai cassé ta sonnette. On la répare ? » Zélie va chercher un tournevis.', g: [['zelie', 'soulage'], ['moi', '']] }] },
    fin: { t: 'La sonnette fait un drôle de bruit, maintenant : « Dring-pouet ! » Vous en riez tous les deux.', g: [['zelie', 'joie3'], ['moi', '']], o: 'velo' },
    parler: 'Qu’est-ce qui est le plus difficile quand on demande pardon ?' }
],
9: [
  { id: 'cava', titre: '« Ça va »', icone: ['nour', 'tristesse1'], lieu: 'cour',
    debut: [{ t: 'Depuis lundi, Nour ne mange presque rien à la cantine.', g: [['nour', 'tristesse1'], ['moi', '']], o: 'gouter' }, { t: 'Tu lui demandes si ça va. « Oui, oui », répond Nour sans lever les yeux.', g: [['nour', 'neutre'], ['moi', '']] }],
    ressent: { qui: 'nour', dit: 'Si je commence à parler, je vais pleurer.' },
    agir: { q: 'Que fais-tu ?', c: [
      { t: '« Je suis là, quand tu voudras »', i: 'coeur', dit: 'Nour hoche la tête. Le lendemain, c’est elle qui vient : son chat est très malade.', g: [['nour', 'tristesse'], ['moi', '']], o: 'chat' },
      { t: 'Insister jusqu’à ce qu’elle parle', i: 'parole', dit: 'Nour se lève et part. Une question posée trop fort ressemble à une porte qu’on pousse.', g: [['nour', 'colere1'], ['moi', '']] },
      { t: 'Déjeuner près d’elle, sans rien demander', i: 'gouter', dit: 'Vous mangez en silence. Au dessert, Nour murmure : « Mon chat est malade. »', g: [['nour', 'tristesse1'], ['moi', '']], o: 'chat' }] },
    fin: { t: 'Tu ne peux pas guérir le chat. Mais Nour n’est plus seule avec sa peur, et elle en a aussi parlé à ses parents.', g: [['nour', 'soulage'], ['moi', '']], o: 'chat' },
    parler: 'Quand tu vas mal, préfères-tu qu’on te pose des questions ou qu’on reste près de toi ?' },
  { id: 'rumeur', titre: 'Le message qui circule', icone: ['tom', 'inquiet'], lieu: '',
    debut: [{ t: 'Un message arrive : « Il paraît que Tom a triché. Fais passer ! »', g: [['moi', '']], o: 'telephone' }, { t: 'Le lendemain, Tom entre dans la classe. Les conversations s’arrêtent.', g: [['tom', 'inquiet'], ['zelie', 'neutre'], ['bao', 'neutre']] }],
    ressent: { qui: 'tom', dit: 'Tout le monde sait quelque chose sur moi, sauf moi.' },
    agir: { q: 'Que fais-tu du message ?', c: [
      { t: 'Ne pas le faire passer', i: 'stop', dit: 'Une rumeur vit de ceux qui la répètent. Avec toi, elle s’arrête.', g: [['tom', 'neutre'], ['moi', '']], o: 'telephone' },
      { t: 'Le transférer « juste pour savoir »', i: 'telephone', dit: 'Dix minutes plus tard, vingt personnes l’ont lu. Personne ne sait si c’est vrai.', g: [['tom', 'tristesse'], ['moi', '']], o: 'telephone' },
      { t: 'En parler à Tom et à un adulte', i: 'adulte', dit: 'Tom est blessé, mais soulagé de savoir. Un professeur l’aide à arrêter la rumeur.', g: [['tom', 'soulage'], ['moi', '']] }] },
    fin: { t: 'On apprend que tout venait d’une blague mal comprise. Plusieurs élèves vont voir Tom pour s’excuser.', g: [['tom', 'joie1'], ['zelie', 'gene'], ['bao', 'gene']] },
    parler: 'Avant de faire passer un message, quelles questions pourrait-on se poser ?' },
  { id: 'entredeux', titre: 'Entre deux amis', icone: ['pilou', 'colere1'], lieu: 'cour',
    debut: [{ t: 'Pilou et Mina préparent un exposé. Pilou n’a pas fait sa partie.', g: [['pilou', 'gene'], ['mina', 'colere1']], o: 'livre' }, { t: 'Ils ne se parlent plus. Chacun te demande : « Tu es de quel côté ? »', g: [['pilou', 'colere1'], ['mina', 'colere']] }],
    ressent: { qui: 'pilou', dit: 'Mon petit frère était à l’hôpital. Je n’ai pas osé le dire.' },
    agir: { q: 'Que fais-tu ?', c: [
      { t: 'Écouter chacun à son tour', i: 'ecoute', dit: 'Mina apprend ce qui est arrivé au petit frère. Pilou découvre qu’elle a travaillé seule jusque tard. Aucun des deux ne savait.', g: [['pilou', 'soulage'], ['moi', ''], ['mina', 'surprise']] },
      { t: 'Choisir le camp de Mina', i: 'parole', dit: 'Mina est contente, sur le moment. Pilou s’éloigne, avec ce qu’il n’a pas dit.', g: [['mina', 'joie1'], ['moi', ''], ['pilou', 'tristesse']] },
      { t: 'Dire que tu tiens aux deux', i: 'coeur', dit: '« Je ne choisis pas. Mais je peux être là pendant que vous parlez. » Ils acceptent.', g: [['pilou', 'neutre'], ['moi', ''], ['mina', 'neutre']] }] },
    fin: { t: 'L’exposé est un peu court, mais ils le présentent ensemble. Comprendre l’autre n’oblige pas à être d’accord sur tout.', g: [['pilou', 'joie1'], ['mina', 'joie1']], o: 'livre' },
    parler: 'Peut-on être fâché contre quelqu’un et tenir à lui en même temps ?' },
  { id: 'motsdebao', titre: 'Les mots de Bao', icone: ['bao', 'joie1'], lieu: '',
    debut: [{ t: 'Bao bégaie : certains mots mettent du temps à sortir.', g: [['bao', 'joie1'], ['moi', '']], o: 'parole' }, { t: 'Aujourd’hui, il veut raconter quelque chose. « J-j-j’ai v-v-vu… »', g: [['bao', 'gene'], ['moi', '']] }],
    ressent: { qui: 'bao', dit: 'Je sais très bien ce que je veux dire. Il me faut juste un peu de temps.' },
    agir: { q: 'Que fais-tu ?', c: [
      { t: 'Attendre en le regardant', i: 'ecoute', dit: '« … une b-baleine ! En vrai ! » Il a pu finir son histoire, avec ses mots à lui.', g: [['bao', 'joie'], ['moi', '']] },
      { t: 'Finir la phrase à sa place', i: 'parole', dit: '« Tu as vu un film ? » Non, ce n’était pas ça. Bao se tait. Tu voulais l’aider, et il s’est senti effacé.', g: [['bao', 'tristesse1'], ['moi', '']] },
      { t: 'Lui demander ce qui l’aide', i: 'main', dit: '« Qu’on ne me d-dise pas de me calmer. Qu’on écoute, c’est tout. » Maintenant, tu sais.', g: [['bao', 'soulage'], ['moi', '']] }] },
    fin: { t: 'Aider, ce n’est pas toujours faire à la place de l’autre. Souvent, c’est demander, puis écouter la réponse.', g: [['bao', 'joie'], ['moi', '']], o: 'coeur' },
    parler: 'T’est-il arrivé qu’on veuille t’aider sans te demander ton avis ?' }
]
};
/* Quand l'enfant dit ce que l'autre ressent, sa réponse est toujours reçue : on ne devine pas les gens, on leur demande. */
window.Histoires.sentir = { 4: ['tristesse', 'peur', 'colere', 'surprise', 'joie'], 7: ['tristesse', 'gene', 'colere', 'inquiet', 'joie'], 9: ['tristesse', 'inquiet', 'colere', 'gene', 'soulage'] };
window.Histoires.noms = { tristesse: 'De la tristesse', peur: 'De la peur', colere: 'De la colère', surprise: 'De la surprise', joie: 'De la joie', gene: 'De la gêne', inquiet: 'De l’inquiétude', soulage: 'Du soulagement' };
})();
