// Le voyage dans le corps — ce qu'on y apprend. Chaque phrase dite à l'enfant est ici ; la table des faits
// (outils/LISEZMOI.md) les reprend un par un avec leur vérification.

// Ce qu'on peut toucher. mailles : les objets de corps.glb ; reperes : des points (pour ce qui n'a pas de maille).
// c : « c'est » ou « ce sont ». role : ce que ça fait (dit quand on le touche par erreur). ou / ou4 : l'indice pour le trouver.
export const CIBLES = {
  coeur:     { nom: 'le cœur', c: 'c’est', mailles: ['coeur'], role: 'il pompe le sang',
               ou: 'Le cœur est dans la poitrine, entre les deux poumons, un peu tourné vers ton côté gauche.', ou4: 'Le cœur est tout rouge, au milieu de la poitrine.' },
  poumons:   { nom: 'les poumons', c: 'ce sont', mailles: ['poumon_g', 'poumon_d'], role: 'ils se remplissent d’air',
               ou: 'Les poumons sont les deux grands sacs roses de la poitrine.', ou4: 'Les poumons sont roses, de chaque côté du cœur.' },
  cerveau:   { nom: 'le cerveau', c: 'c’est', mailles: ['cerveau'], role: 'il pense et commande le corps',
               ou: 'Le cerveau est dans la tête, à l’abri du crâne.', ou4: 'Le cerveau est tout en haut, dans la tête.' },
  estomac:   { nom: 'l’estomac', c: 'c’est', mailles: ['estomac'], role: 'il brasse les aliments et les réduit en bouillie',
               ou: 'L’estomac est la poche orange, en haut du ventre.', ou4: 'L’estomac est la poche orange, dans le ventre.' },
  oesophage: { nom: 'l’œsophage', c: 'c’est', mailles: ['oesophage'], role: 'il fait descendre les aliments vers l’estomac',
               ou: 'L’œsophage est le tuyau lisse qui descend derrière la trachée, jusqu’à l’estomac.' },
  trachee:   { nom: 'la trachée', c: 'c’est', mailles: ['trachee'], role: 'c’est le tuyau de l’air',
               ou: 'La trachée est le tuyau bleu à anneaux, dans le cou.' },
  grele:     { nom: 'l’intestin grêle', nom4: 'l’intestin', c: 'c’est', mailles: ['grele'], role: 'c’est un très long tuyau replié',
               ou: 'L’intestin grêle est le long tuyau fin, replié au milieu du ventre.', ou4: 'L’intestin est le long tuyau replié, en bas du ventre.' },
  gros:      { nom: 'le gros intestin', c: 'c’est', mailles: ['gros'], role: 'il reprend l’eau de ce qui reste',
               ou: 'Le gros intestin est le tuyau large et bosselé qui encadre l’intestin grêle.' },
  foie:      { nom: 'le foie', c: 'c’est', mailles: ['foie'], role: 'il aide à digérer et nettoie le sang', ou: 'Le foie est le gros organe brun, juste sous les poumons.' },
  arteres:   { nom: 'les artères', c: 'ce sont', mailles: ['arteres'], role: 'elles emportent le sang du cœur vers le corps',
               ou: 'Les artères sont dessinées en rouge.' },
  veines:    { nom: 'les veines', c: 'ce sont', mailles: ['veines'], role: 'elles ramènent le sang au cœur', ou: 'Les veines sont dessinées en bleu.' },
  crane:     { nom: 'le crâne', c: 'c’est', mailles: ['os_crane'], role: 'il protège le cerveau', ou: 'Le crâne, c’est l’os de la tête.', ou4: 'Regarde tout en haut : l’os de la tête.' },
  cotes:     { nom: 'les côtes', c: 'ce sont', mailles: ['os_cotes'], role: 'elles protègent le cœur et les poumons',
               ou: 'Les côtes forment une cage dans la poitrine.', ou4: 'Les côtes sont dans la poitrine, comme une cage.' },
  colonne:   { nom: 'la colonne vertébrale', c: 'c’est', mailles: ['os_colonne'], role: 'elle tient le dos droit',
               ou: 'La colonne vertébrale est la pile de petits os au milieu du dos.' },
  bassin:    { nom: 'le bassin', c: 'c’est', mailles: ['os_bassin'], role: 'il relie les jambes au dos', ou: 'Le bassin est le gros os des hanches.' },
  bras:      { nom: 'les os du bras', c: 'ce sont', mailles: ['os_bras_g', 'os_bras_d'], role: 'ils vont de l’épaule aux doigts',
               ou: 'Les os du bras partent de l’épaule.', ou4: 'Les os du bras sont sur les côtés.' },
  femur:     { nom: 'le fémur', nom4: 'un os de la jambe', c: 'c’est', mailles: ['os_femur_g', 'os_femur_d'], role: 'c’est l’os de la cuisse',
               ou: 'Le fémur est l’os de la cuisse, entre la hanche et le genou.', ou4: 'Les os de la jambe sont tout en bas.' },
  jambe:     { nom: 'le tibia et le péroné', nom4: 'un os de la jambe', c: 'ce sont', mailles: ['os_jambe_g', 'os_jambe_d'], role: 'ce sont les os du bas de la jambe',
               ou: 'Ces os vont du genou au pied.', ou4: 'Les os de la jambe sont tout en bas.' },
  yeux:      { nom: 'les yeux', c: 'ce sont', mailles: ['oeil_g', 'oeil_d'], role: 'ils servent à voir', ou: 'Les yeux sont au milieu du visage.' },
  nez:       { nom: 'le nez', c: 'c’est', reperes: ['nez'], rayon: .03, role: 'il sert à sentir les odeurs', ou: 'Le nez est au milieu du visage.' },
  oreilles:  { nom: 'les oreilles', c: 'ce sont', reperes: ['oreille_g', 'oreille_d'], rayon: .035, role: 'elles servent à entendre', ou: 'Les oreilles sont de chaque côté de la tête.' },
  langue:    { nom: 'la langue', c: 'c’est', mailles: ['langue'], reperes: ['langue'], rayon: .03, role: 'elle sert à goûter', ou: 'La langue est dans la bouche.' },
  bouche:    { nom: 'la bouche', c: 'c’est', reperes: ['bouche'], rayon: .045, role: 'les dents y croquent les aliments', ou: 'La bouche est en bas du visage.', ou4: 'La bouche est sur le visage : elle sourit !' },
  mains:     { nom: 'la peau des mains', c: 'c’est', reperes: ['main_g', 'main_d'], rayon: .06, role: 'la peau sert à toucher', ou: 'Touche une main : sa peau sent ce qui est doux ou piquant.' },
  biceps:    { nom: 'le biceps', c: 'c’est', role: 'quand il tire, le bras se plie', ou: 'Le biceps est devant, du côté où le bras se plie.' },
  triceps:   { nom: 'le triceps', c: 'c’est', role: 'quand il tire, le bras se tend', ou: 'Le triceps est derrière le bras.' }
};

// Ce qu'on voit du corps selon le moment.
const ORG = ['cerveau', 'coeur', 'poumon_g', 'poumon_d', 'trachee', 'foie', 'oesophage', 'estomac', 'grele', 'gros'];
const OS = ['os_crane', 'os_colonne', 'os_cotes', 'os_bassin', 'os_bras_g', 'os_bras_d', 'os_femur_g', 'os_femur_d', 'os_jambe_g', 'os_jambe_d'];
export const COUCHES = { organes: ORG, os: OS, vaisseaux: ['arteres', 'veines'] };
const TOUS_OS = ['crane', 'cotes', 'colonne', 'bassin', 'bras', 'femur', 'jambe'];

// Les missions. Une mission = des étapes, puis un fait à retenir.
// Étapes : touche (trouver sur le corps), tape (toucher plusieurs fois : le cœur bat, les poumons se gonflent),
// trajet (toucher dans l'ordre : le mobile avance), choix (une question), tunnel (piloter dans un vaisseau), bras (les muscles).
export const MISSIONS = {
  4: [
    { id: 'coeur', titre: 'Le cœur', vignette: 'coeur', fait: 'Ton cœur bat tout le temps, même quand tu dors.', etapes: [
      { t: 'touche', vue: 'torse', montre: ['organes'], cible: 'coeur', parmi: ['coeur', 'poumons', 'estomac'], dis: 'Où est le cœur ? Touche-le !', oui: 'Oui ! C’est le cœur.' },
      { t: 'tape', vue: 'poitrine', montre: ['organes'], cible: 'coeur', n: 4, effet: 'bat', dis: 'Touche le cœur pour l’écouter battre.', oui: 'Boum-boum, boum-boum ! Il bat tout seul.' }
    ] },
    { id: 'poumons', titre: 'Les poumons', vignette: 'poumons', fait: 'Quand tu respires, tes poumons se remplissent d’air.', etapes: [
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'poumons', parmi: ['coeur', 'poumons', 'estomac', 'cerveau'], dis: 'Où sont les poumons ? Touche-les !', oui: 'Oui ! Voilà les deux poumons.' },
      { t: 'tape', vue: 'poitrine', montre: ['organes'], cible: 'poumons', n: 3, effet: 'gonfle', dis: 'Touche les poumons pour les gonfler d’air.', oui: 'Ils se gonflent, puis ils se vident.' }
    ] },
    { id: 'pomme', titre: 'La pomme', vignette: 'pomme', fait: 'Ce que tu manges descend dans ton estomac, puis dans ton intestin.', etapes: [
      { t: 'trajet', vue: 'haut', montre: ['organes'], fantome: ['coeur', 'poumon_g', 'poumon_d', 'foie', 'trachee'], mobile: 'bouchee', chemin: 'digestion', guide: true,
        parmi: ['bouche', 'estomac', 'grele', 'cerveau', 'coeur'], suite: [
          { cible: 'bouche', dis: 'Miam, une pomme ! Touche la bouche pour croquer.' },
          { cible: 'estomac', dis: 'La bouchée descend. Touche l’estomac !' },
          { cible: 'grele', dis: 'Et après ? Touche l’intestin, le long tuyau.', jusqua: 'gros_fin' }
        ], oui: 'Quel voyage, cette pomme !' }
    ] },
    { id: 'cerveau', titre: 'Le cerveau', vignette: 'cerveau', fait: 'Ton cerveau est dans ta tête. Il te sert à penser.', etapes: [
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'cerveau', parmi: ['coeur', 'poumons', 'estomac', 'cerveau'], dis: 'Où est le cerveau ? Touche-le !', oui: 'Oui ! Le cerveau est dans la tête.' },
      { t: 'tape', vue: 'tete', montre: ['organes'], cible: 'cerveau', n: 3, effet: 'idee', dis: 'Touche le cerveau pour lui donner des idées !', oui: 'Que d’idées là-dedans !' }
    ] },
    { id: 'os', titre: 'Les os', vignette: 'crane', fait: 'Tes os sont durs. Ils te tiennent debout.', etapes: [
      { t: 'touche', vue: 'corps', montre: ['os'], cible: 'crane', parmi: TOUS_OS, dis: 'Voici tes os ! Touche l’os de la tête.', oui: 'Oui ! C’est le crâne.' },
      { t: 'touche', vue: 'corps', montre: ['os'], cible: ['femur', 'jambe'], parmi: TOUS_OS, dis: 'Touche un os de la jambe.', oui: 'Oui ! Un grand os de la jambe.' },
      { t: 'touche', vue: 'corps', montre: ['os'], cible: 'cotes', parmi: TOUS_OS, dis: 'Touche les côtes, dans la poitrine.', oui: 'Oui ! Les côtes font une cage.' }
    ] },
    { id: 'sang', titre: 'Le sang', vignette: 'globule', fait: 'Ton cœur pousse le sang partout dans ton corps.', etapes: [
      { t: 'touche', vue: 'corps', montre: ['organes', 'vaisseaux'], fantome: ['poumon_g', 'poumon_d', 'foie', 'estomac', 'grele', 'gros', 'trachee', 'oesophage', 'cerveau'],
        cible: 'coeur', parmi: ['coeur', 'cerveau', 'estomac'], dis: 'Le sang part du cœur. Touche le cœur !', oui: 'En route, dans le sang !' },
      { t: 'tunnel', mode: 'bulles', n: 5, dis: 'Glisse ton doigt pour attraper cinq bulles bleues.', oui: 'Bravo, capitaine !' }
    ] },
    { id: 'muscles', titre: 'Les muscles', vignette: 'muscle', fait: 'Tes muscles tirent sur tes os pour te faire bouger.', etapes: [
      { t: 'bras', guide: true, suite: [
        { cible: 'biceps', dis: 'Voici un bras. Touche le muscle qui brille !' },
        { cible: 'triceps', dis: 'Le bras s’est plié ! Touche l’autre muscle.' },
        { cible: 'biceps', dis: 'Il s’est tendu ! Encore une fois.' }
      ], oui: 'Les muscles tirent, et le bras bouge.' }
    ] },
    { id: 'tour', titre: 'Le grand tour', vignette: 'sousmarin', fait: 'Cœur, poumons, estomac, cerveau, os : tu connais ton corps !', etapes: [
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'coeur', parmi: ['coeur', 'poumons', 'estomac', 'cerveau', 'grele'], dis: 'Où est le cœur ?', oui: 'Oui ! Le cœur.' },
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'estomac', parmi: ['coeur', 'poumons', 'estomac', 'cerveau', 'grele'], dis: 'Où est l’estomac ?', oui: 'Oui ! L’estomac.' },
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'poumons', parmi: ['coeur', 'poumons', 'estomac', 'cerveau', 'grele'], dis: 'Où sont les poumons ?', oui: 'Oui ! Les poumons.' },
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'cerveau', parmi: ['coeur', 'poumons', 'estomac', 'cerveau', 'grele'], dis: 'Où est le cerveau ?', oui: 'Oui ! Le cerveau.' },
      { t: 'touche', vue: 'corps', montre: ['os'], cible: TOUS_OS, parmi: TOUS_OS, dis: 'Et maintenant, touche un os !', oui: 'Oui ! Un os bien dur.' }
    ] }
  ],
  7: [
    { id: 'pompe', titre: 'Le cœur, une pompe', vignette: 'coeur', fait: 'Le cœur est un muscle creux, gros comme ton poing. Il pompe le sang sans jamais s’arrêter.', etapes: [
      { t: 'touche', vue: 'torse', montre: ['organes'], cible: 'coeur', parmi: ['coeur', 'poumons', 'estomac', 'foie'], dis: 'Trouve le cœur : il est dans la poitrine, entre les deux poumons.', oui: 'Oui ! Voilà le cœur.' },
      { t: 'tape', vue: 'poitrine', montre: ['organes'], cible: 'coeur', n: 4, effet: 'bat', dis: 'Touche-le quatre fois pour l’entendre battre.', oui: 'À chaque battement, il se serre et pousse le sang.' },
      { t: 'choix', vue: 'poitrine', montre: ['organes'], q: 'Le cœur se serre et se relâche. De quoi est-il fait ?', options: [
        { t: 'D’os', aide: 'Un os est dur et ne peut pas se serrer. Le cœur, lui, se contracte.' },
        { t: 'De muscle', ok: true },
        { t: 'D’air', aide: 'L’air est dans les poumons. Ce qui se contracte dans le corps, ce sont les muscles.' }
      ], oui: 'Oui : le cœur est un muscle.' }
    ] },
    { id: 'sang', titre: 'Le voyage du sang', vignette: 'globule', fait: 'Les artères emportent le sang du cœur vers tout le corps. Les veines le ramènent au cœur.', etapes: [
      { t: 'trajet', vue: 'corps', vuePetit: 'haut', montre: ['organes', 'vaisseaux'], fantome: ['foie', 'estomac', 'grele', 'gros', 'trachee', 'oesophage', 'cerveau'], mobile: 'sousmarin',
        parmi: ['coeur', 'poumons', 'arteres', 'veines', 'cerveau'], suite: [
          { cible: 'poumons', chemin: 'sang_poumons', de: 0, a: .5, dis: 'Ton sous-marin part du cœur. Le sang va d’abord chercher de l’oxygène : où ?' },
          { cible: 'coeur', chemin: 'sang_poumons', de: .5, a: 1, dis: 'Le sang est chargé d’oxygène. Il retourne vers la pompe : touche-la.' },
          { cible: 'arteres', chemin: 'sang_corps', dis: 'Le cœur l’envoie dans tout le corps. Par quels tuyaux part-il du cœur ?' },
          { cible: 'veines', chemin: 'sang_retour', dis: 'Le sang a donné de l’oxygène à tout le corps. Par quels tuyaux revient-il au cœur ?' }
        ], oui: 'La boucle est bouclée : le sang repart pour un tour.' },
      { t: 'choix', vue: 'corps', montre: ['organes', 'vaisseaux'], fantome: ['foie', 'estomac', 'grele', 'gros', 'trachee', 'oesophage', 'cerveau'],
        q: 'On dessine les veines en bleu. Mais le sang qui y coule, de quelle couleur est-il ?', options: [
          { t: 'Bleu', aide: 'Le bleu, c’est seulement pour le dessin. En vrai, le sang des veines est rouge sombre.' },
          { t: 'Toujours rouge', ok: true },
          { t: 'Vert', aide: 'Non ! Le sang humain est rouge : rouge vif avec beaucoup d’oxygène, rouge sombre avec peu.' }
        ], oui: 'Oui : rouge vif quand il porte beaucoup d’oxygène, rouge sombre quand il en a donné.' }
    ] },
    { id: 'air', titre: 'La respiration', vignette: 'poumons', fait: 'Dans les poumons, le sang prend l’oxygène de l’air et rejette le gaz carbonique.', etapes: [
      { t: 'trajet', vue: 'haut', vuePetit: 'cou', montre: ['organes'], fantome: ['coeur', 'foie', 'estomac', 'grele', 'gros', 'cerveau'], mobile: 'air', chemin: 'air',
        parmi: ['nez', 'trachee', 'oesophage', 'poumons', 'estomac', 'oreilles'], suite: [
          { cible: 'nez', dis: 'Tu inspires. Par où l’air entre-t-il le plus souvent ?' },
          { cible: 'trachee', dis: 'L’air descend dans le cou par un tuyau à anneaux. Lequel ?' },
          { cible: 'poumons', dis: 'La trachée se divise en deux. Où l’air arrive-t-il ?' }
        ], oui: 'Nez, trachée, poumons : c’est le chemin de l’air.' },
      { t: 'tape', vue: 'poitrine', montre: ['organes'], cible: 'poumons', n: 3, effet: 'gonfle', dis: 'Fais respirer les poumons : touche-les trois fois.', oui: 'Ils se gonflent quand l’air entre, et se vident quand il sort.' },
      { t: 'tunnel', mode: 'bulles', n: 8, co2: true, dis: 'Tu es dans le sang, tout près de l’air d’un poumon. Attrape 8 bulles d’oxygène (O₂) et laisse le gaz carbonique (CO₂).',
        aideCo2: 'Ça, c’est du gaz carbonique : le sang s’en débarrasse dans les poumons. Attrape les bulles bleues d’oxygène.', oui: 'Le sang est rechargé en oxygène !' }
    ] },
    { id: 'digestion', titre: 'La digestion', vignette: 'estomac', fait: 'Bouche, œsophage, estomac, intestin grêle, gros intestin : dans l’intestin grêle, les nutriments passent dans le sang.', etapes: [
      { t: 'trajet', vue: 'haut', montre: ['organes'], fantome: ['coeur', 'poumon_g', 'poumon_d', 'foie', 'cerveau'], mobile: 'bouchee', chemin: 'digestion', az: .55,
        parmi: ['bouche', 'oesophage', 'trachee', 'estomac', 'grele', 'gros'], suite: [
          { cible: 'bouche', dis: 'Une bouchée de pomme ! Les dents la croquent, la salive la mouille. Touche la bouche.' },
          { cible: 'oesophage', dis: 'Tu avales. Par quel tuyau la bouchée descend-elle ?' },
          { cible: 'estomac', dis: 'Elle arrive dans une poche qui la brasse et la réduit en bouillie. Laquelle ?' },
          { cible: 'grele', dis: 'La bouillie avance dans un tuyau fin, très long et replié. Lequel ?' },
          { cible: 'gros', dis: 'Ce qui reste passe dans un tuyau plus large, qui en reprend l’eau. Lequel ?', jusqua: 'gros_fin' }
        ], oui: 'La pomme a fait tout le chemin de la digestion.' },
      { t: 'touche', vue: 'ventre', montre: ['organes'], fantome: ['foie'], cible: 'grele', parmi: ['estomac', 'grele', 'gros'],
        dis: 'Où les nutriments, les bons éléments des aliments, passent-ils dans le sang ?', oui: 'Oui : à travers la paroi de l’intestin grêle.',
        aides: { estomac: 'L’estomac brasse les aliments, mais les nutriments passent dans le sang plus loin, dans un tuyau fin et très long.',
                 gros: 'Le gros intestin reprend surtout l’eau. Les nutriments sont passés dans le sang juste avant, dans le tuyau fin et replié.' } }
    ] },
    { id: 'squelette', titre: 'Le squelette', vignette: 'cotes', fait: 'Le squelette tient le corps et protège les organes. Un adulte a 206 os ; le plus long est le fémur.', etapes: [
      { t: 'touche', vue: 'corps', montre: ['os'], cible: 'crane', parmi: TOUS_OS, dis: 'Quel os protège ton cerveau, comme un casque ?', oui: 'Oui ! Le crâne protège le cerveau.' },
      { t: 'touche', vue: 'corps', montre: ['os'], cible: 'cotes', parmi: TOUS_OS, dis: 'Quels os forment une cage autour du cœur et des poumons ?', oui: 'Oui ! Les côtes forment la cage thoracique.' },
      { t: 'touche', vue: 'corps', vuePetit: 'haut', montre: ['os'], az: 2.3, cible: 'colonne', parmi: TOUS_OS, dis: 'Voici le dos. Quelle pile de petits os le tient droit ?', oui: 'Oui ! La colonne vertébrale, faite de vertèbres.' },
      { t: 'touche', vue: 'corps', montre: ['os'], cible: 'femur', parmi: TOUS_OS, dis: 'Quel est l’os le plus long du corps ? Il est dans la cuisse.', oui: 'Oui ! Le fémur.' },
      { t: 'choix', vue: 'corps', montre: ['os'], q: 'Combien d’os y a-t-il dans le corps d’un adulte ?', options: [
        { t: '20', aide: 'Bien plus ! Rien que dans une main, il y a 27 os.' },
        { t: '206', ok: true },
        { t: '5 000', aide: 'Pas autant ! Il y en a un peu plus de 200.' }
      ], oui: 'Oui : 206 os.' }
    ] },
    { id: 'muscles', titre: 'Les muscles', vignette: 'muscle', fait: 'Un muscle ne sait que tirer. Pour plier le bras, le biceps tire ; pour le tendre, c’est le triceps.', etapes: [
      { t: 'bras', suite: [
        { cible: 'biceps', dis: 'Voici un bras, vu de côté. Pour le plier, quel muscle doit tirer sur l’os ?' },
        { cible: 'triceps', dis: 'Le biceps a tiré : le bras s’est plié. Et pour le tendre à nouveau ?' },
        { cible: 'biceps', dis: 'Le triceps a tiré : le bras s’est tendu. Plie-le encore !' }
      ], oui: 'Les deux muscles travaillent chacun leur tour.' },
      { t: 'choix', monde: 'bras', q: 'Un muscle peut-il pousser un os ?', options: [
        { t: 'Oui, il pousse', aide: 'Un muscle ne sait que se raccourcir : il tire. C’est pour cela que les muscles vont souvent par deux.' },
        { t: 'Non, il tire seulement', ok: true }
      ], oui: 'Oui : un muscle tire, il ne pousse jamais.' }
    ] },
    { id: 'sens', titre: 'Les cinq sens', vignette: 'oeil', fait: 'La vue, l’ouïe, l’odorat, le goût et le toucher : les nerfs portent leurs messages au cerveau, qui les comprend.', etapes: [
      { t: 'touche', vue: 'buste', vuePetit: 'visage', peau: 1, langue: true, cible: 'nez', parmi: ['yeux', 'nez', 'oreilles', 'langue', 'mains'], image: 'fleur', signal: true, dis: 'Avec quoi sens-tu le parfum d’une fleur ?', oui: 'Le nez : c’est l’odorat.' },
      { t: 'touche', vue: 'buste', vuePetit: 'visage', peau: 1, langue: true, cible: 'oreilles', parmi: ['yeux', 'nez', 'oreilles', 'langue', 'mains'], image: 'musique', signal: true, dis: 'Avec quoi entends-tu la musique ?', oui: 'Les oreilles : c’est l’ouïe.' },
      { t: 'touche', vue: 'buste', vuePetit: 'visage', peau: 1, langue: true, cible: 'yeux', parmi: ['yeux', 'nez', 'oreilles', 'langue', 'mains'], image: 'arcenciel', signal: true, dis: 'Avec quoi vois-tu l’arc-en-ciel ?', oui: 'Les yeux : c’est la vue.' },
      { t: 'touche', vue: 'buste', vuePetit: 'visage', peau: 1, langue: true, cible: 'langue', parmi: ['yeux', 'nez', 'oreilles', 'langue', 'mains'], image: 'citron', signal: true, dis: 'Avec quoi sais-tu que le citron est acide ?', oui: 'La langue : c’est le goût.' },
      { t: 'touche', vue: 'buste', peau: 1, langue: true, cible: 'mains', parmi: ['yeux', 'nez', 'oreilles', 'langue', 'mains'], image: 'plume', signal: true, dis: 'Avec quoi sens-tu qu’une plume est douce ?', oui: 'La peau : c’est le toucher.' },
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'cerveau', parmi: ['cerveau', 'coeur', 'estomac', 'poumons'], dis: 'Tous ces messages voyagent par les nerfs. Quel organe les reçoit et les comprend ?', oui: 'Oui ! Le cerveau.' }
    ] },
    { id: 'defenses', titre: 'Les défenses', vignette: 'blanc', fait: 'Les globules blancs défendent ton corps contre les microbes. Les globules rouges, eux, transportent l’oxygène.', etapes: [
      { t: 'tunnel', mode: 'microbes', n: 8, dis: 'Alerte ! Des microbes sont entrés dans le sang. Touche-les : le globule blanc ira les avaler.',
        aideRouge: 'Ça, c’est un globule rouge : il transporte l’oxygène, il faut le laisser passer. Ici, les microbes sont dessinés en vert ou en violet.', oui: 'Plus un seul microbe !' },
      { t: 'choix', monde: 'tunnel', q: 'Quel est le travail des globules rouges ?', options: [
        { t: 'Chasser les microbes', aide: 'Ça, c’est le travail des globules blancs.' },
        { t: 'Transporter l’oxygène', ok: true },
        { t: 'Digérer les aliments', aide: 'La digestion se fait dans l’estomac et l’intestin, pas dans le sang.' }
      ], oui: 'Oui : ils portent l’oxygène des poumons à tout le corps.' }
    ] },
    { id: 'voyage', titre: 'Le grand voyage', vignette: 'sousmarin', fait: 'Le sang, l’air, les aliments, les os, les muscles, les sens et les défenses : dans ton corps, tout travaille ensemble.', etapes: [
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'coeur', parmi: ['coeur', 'poumons', 'estomac', 'cerveau', 'grele', 'gros', 'foie'], dis: 'Dernier voyage, sans indice ! Quel organe pompe le sang ?', oui: 'Le cœur !' },
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'poumons', parmi: ['coeur', 'poumons', 'estomac', 'cerveau', 'grele', 'gros', 'foie'], dis: 'Où le sang se charge-t-il en oxygène ?', oui: 'Dans les poumons !' },
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'grele', parmi: ['coeur', 'poumons', 'estomac', 'cerveau', 'grele', 'gros', 'foie'], dis: 'Où les nutriments passent-ils dans le sang ?', oui: 'Dans l’intestin grêle !' },
      { t: 'touche', vue: 'haut', montre: ['organes'], cible: 'cerveau', parmi: ['coeur', 'poumons', 'estomac', 'cerveau', 'grele', 'gros', 'foie'], dis: 'Quel organe reçoit les messages des cinq sens ?', oui: 'Le cerveau !' },
      { t: 'touche', vue: 'corps', montre: ['os'], cible: 'cotes', parmi: TOUS_OS, dis: 'Quels os protègent le cœur et les poumons ?', oui: 'Les côtes !' },
      { t: 'tunnel', mode: 'bulles', n: 10, co2: true, vite: true, dis: 'Un dernier tour dans le sang, plus vite ! Attrape 10 bulles d’oxygène (O₂), pas le gaz carbonique (CO₂).',
        aideCo2: 'Ça, c’est du gaz carbonique : le sang le rejette dans les poumons. Vise les bulles bleues.', oui: 'Mission accomplie, capitaine !' }
    ] }
  ]
};

// Les petites images des questions sur les sens (dessinées ici, sans fichier).
export const IMAGES = {
  fleur: '<svg viewBox="0 0 48 48"><path d="M24 26v18" stroke="#3f9a62" stroke-width="4" stroke-linecap="round"/><g fill="#ff7fa8"><circle cx="24" cy="10" r="7"/><circle cx="13" cy="18" r="7"/><circle cx="35" cy="18" r="7"/><circle cx="17" cy="30" r="7"/><circle cx="31" cy="30" r="7"/></g><circle cx="24" cy="21" r="6" fill="#ffd34a"/></svg>',
  musique: '<svg viewBox="0 0 48 48"><path d="M18 36V10l22-5v26" fill="none" stroke="#5b6fe0" stroke-width="4" stroke-linejoin="round"/><ellipse cx="12" cy="37" rx="7" ry="5.5" fill="#5b6fe0"/><ellipse cx="34" cy="32" rx="7" ry="5.5" fill="#5b6fe0"/></svg>',
  arcenciel: '<svg viewBox="0 0 48 48" fill="none" stroke-width="5"><path d="M4 38a20 20 0 0 1 40 0" stroke="#ef5468"/><path d="M9 38a15 15 0 0 1 30 0" stroke="#ffc93c"/><path d="M14 38a10 10 0 0 1 20 0" stroke="#4fb86a"/><path d="M19 38a5 5 0 0 1 10 0" stroke="#5b8fe6"/></svg>',
  citron: '<svg viewBox="0 0 48 48"><path d="M6 26c0-12 12-20 24-17 4-4 9-1 8 3 6 9 2 24-12 28-5 4-10 1-9-3-7-1-11-6-11-11z" fill="#ffd93c" stroke="#e0a800" stroke-width="2.5" stroke-linejoin="round"/><path d="M15 21c2-5 7-8 12-8" fill="none" stroke="#fff6b0" stroke-width="3" stroke-linecap="round"/></svg>',
  plume: '<svg viewBox="0 0 48 48"><path d="M8 42C12 22 22 8 40 5c2 16-8 30-26 33z" fill="#9fd8f0" stroke="#4a9fc8" stroke-width="2.5" stroke-linejoin="round"/><path d="M6 44C14 30 24 18 36 10" fill="none" stroke="#4a9fc8" stroke-width="2.5" stroke-linecap="round"/></svg>'
};
