/* La vue d'ensemble du cahier, et ce qui se relie. Rien ici ne change le programme : on range ses parties, on ne les réécrit pas.
 *   branches : par programme, trois à cinq grandes familles d'un mot, chacune avec le numéro de ses parties (dans l'ordre de programmes/). Un programme absent d'ici, ou court, montre ses parties telles quelles.
 *   ponts    : [une ligne, une autre, la phrase qui dit pourquoi elles s'éclairent]. Seulement ce qui est vrai pour ces deux lignes ; l'autre bout peut être dans une autre matière.
 * Une partie ou une ligne ajoutée au programme se range ici ; verifier.js dit ce qui manque ou ne mène nulle part. */
(function (monde) {
  'use strict';
  var B = {
    'fr-cp-maths': [['Nombres', 0], ['Calculs', 1, 2, 3], ['Mesures', 4, 5], ['Espace', 6, 7], ['Données', 8]],
    'fr-ce1-maths': [['Nombres', 0, 1], ['Calculs', 2, 3, 4], ['Mesures', 5, 6, 7], ['Espace', 8, 9, 10], ['Données', 11]],
    'fr-ce2-maths': [['Nombres', 0, 1], ['Calculs', 2, 3, 4], ['Mesures', 5, 6, 7, 8], ['Espace', 9, 10], ['Données', 11]],
    'fr-cm1-maths': [['Nombres', 0, 1, 2], ['Calculs', 3, 4, 5], ['Mesures', 6, 7, 8], ['Espace', 9, 10], ['Données', 11, 12]],
    'fr-cm2-maths': [['Nombres', 0, 1, 2], ['Calculs', 3, 4, 5, 6], ['Mesures', 7, 8], ['Espace', 9, 10], ['Données', 11, 12]],
    'fr-cp-francais': [['Écouter', 0], ['Lire', 1, 2, 3, 4, 5], ['Phrases', 6, 7], ['Mots', 8], ['Comprendre', 9]],
    'fr-ce1-francais': [['Lire', 0, 1, 2, 8], ['Phrases', 3, 4], ['Verbes', 5], ['Mots', 7], ['Écrire', 6, 9]],
    'fr-ce2-francais': [['Lire', 0, 1], ['Mots', 2, 3], ['Phrases', 4, 5, 6], ['Verbes', 7, 8], ['Écrire', 9, 10, 11]],
    'fr-cm1-francais': [['Lire', 0], ['Mots', 1], ['Phrases', 2], ['Verbes', 3], ['Écrire', 4, 5]],
    'fr-cm2-francais': [['Lire', 0], ['Mots', 1], ['Phrases', 2], ['Verbes', 3], ['Écrire', 4, 5]]
  };
  var P = {
    'fr-ps-maths': [['voirps', 'taperps', 'Trois lapins, trois coups de tambour.']],
    'fr-ps-francais': [['nommerps', 'famillesps', 'Le lapin est un animal.']],
    'fr-ms-maths': [['voirms', 'decomposerms', 'Cinq, c’est deux et encore trois.']],
    'fr-ms-francais': [['contrairesms', 'placesms', 'Devant, c’est le contraire de derrière.']],
    'fr-gs-maths': [['suivant', 'piste', 'Un de plus, c’est une case plus loin.'], ['composer', 'ensemble', 'Deux et trois font toujours cinq.']],
    'fr-cp-maths': [['bourse', 'compter', 'Un billet de 10 €, c’est un paquet de dix.'], ['balance', 'symboles', 'Une balance bien droite, c’est le signe =.'], ['regle', 'droite', 'Une règle est une ligne des nombres.'], ['fois', 'pb3', 'Trois fois cinq, c’est trois paquets de cinq.']],
    'fr-ce1-maths': [['fracun', 'heure', 'Un quart d’heure, c’est un quart du tour.'], ['centimes', 'relation', 'Cent centimes font un euro, comme cent unités font une centaine.'], ['commut', 'tablesx', '3 × 5 et 5 × 3 : un seul résultat à retenir.']],
    'fr-ce2-maths': [['division', 'tablesx', '4 × 6 = 24, donc 24 ÷ 4 = 6.'], ['perimetre', 'fois48', 'Le tour d’un carré, c’est 4 fois un côté.'], ['unites', 'relation', 'Mille mètres font un kilomètre.'], ['egalfrac', 'uniteduree', 'Une demi-heure, c’est deux quarts d’heure.']],
    'fr-cm1-maths': [['fracdroite', 'dixiemes', '3/10 et 0,3 : le même nombre.'], ['aire', 'tables', '3 rangées de 4 carreaux : 3 × 4.'], ['virgule', 'prix', '1,25 € : un euro et 25 centièmes d’euro.'], ['multiples', 'divreste', 'Quand il ne reste rien, c’est un multiple.'], ['angles', 'perp', 'Deux droites perpendiculaires font un angle droit.']],
    'fr-cm2-maths': [['fracde', 'pourcent', '25 %, c’est 25/100 : un quart.'], ['aire', 'decideci', 'Longueur fois largeur, même avec des virgules.'], ['milliemes', 'masses', 'Un gramme, c’est 0,001 kilogramme.'], ['angles', 'secteurs', 'Un quart de disque : un angle de 90 degrés.'], ['fr-cm2-maths/boucle', 'fr-cm2-sciences/boucleS', 'Répéter un ordre sans le réécrire.']],
    'fr-cp-francais': [['sujetF', 'verbeplurielF', 'Ils sont plusieurs : le verbe change.'], ['pronomF', 'quiF', '« Il » prend la place d’un nom.']],
    'fr-ce1-francais': [['sujetloinF', 'erpresentF', 'Le sujet commande la fin du verbe.'], ['homoaF', 'avoirtempsF', '« a », c’est le verbe avoir.'], ['homoetF', 'etretempsF', '« est », c’est le verbe être.']],
    'fr-ce2-francais': [['famillesmotsF', 'muettefinaleF', '« grande » fait entendre le d de « grand ».'], ['roleF', 'sujetverbeF', 'Trouver le sujet, puis accorder le verbe.'], ['pcetreF', 'adjectifecritF', 'Avec « être », le participe s’accorde comme un adjectif.']],
    'fr-cm1-francais': [['composeF', 'ontF', '« Ils ont mangé » : « ont », c’est le verbe avoir.'], ['accordgroupeF', 'participeetreF', 'Avec « être », le participe s’accorde comme un adjectif.']],
    'fr-cm2-francais': [['codcoi5F', 'avoir5F', 'Le COD est devant : le participe s’accorde avec lui.'], ['relatifs5F', 'expansions5F', '« qui ronronne » complète le nom « chat ».']],
    'fr-cp-sciences': [['thermoS', 'glaceS', 'À zéro degré, l’eau gèle.'], ['vivantS', 'besoinsS', 'Tout ce qui vit a des besoins.'], ['fr-cp-sciences/thermoS', 'fr-cp-maths/droite', 'Le thermomètre est une ligne des nombres debout.']],
    'fr-ce1-sciences': [['circuitS', 'conduireS', 'Un objet qui conduit laisse passer le courant.'], ['planterS', 'regimeS', 'La plante pousse, puis un animal la mange.']],
    'fr-ce2-sciences': [['robotsS', 'ordiS', 'Dans un robot, il y a un ordinateur.'], ['fr-ce2-sciences/sablierS', 'fr-ce2-maths/durees', 'Le sablier mesure une durée.']],
    'fr-cm1-sciences': [['dissoudreS', 'separerS', 'Dissous, le sel est toujours là : on peut le retrouver.']],
    'fr-cm2-sciences': [['lumiereS', 'luneS', 'La Lune ne brille pas : le Soleil l’éclaire.'], ['boucle2S', 'energieS', 'La pile donne l’énergie, le circuit la conduit.']],
    'fr-cp-histgeo': [['fr-cp-histgeo/mesurerH', 'fr-cp-maths/heure', 'L’horloge mesure le temps.'], ['fr-cp-histgeo/planH', 'fr-cp-maths/plan', 'Un plan montre les choses vues d’en haut.']],
    'fr-ce1-histgeo': [['fr-ce1-histgeo/datesH', 'fr-ce1-maths/droite', 'Une frise est une ligne des nombres : les dates s’y suivent.'], ['globeH', 'mondeH', 'La carte est le globe mis à plat.']],
    'fr-ce2-histgeo': [['romeH', 'gauleH', 'Rome conquiert la Gaule.'], ['neoH', 'paysagesH', 'Les premiers champs ont changé les paysages.']],
    'fr-cm1-histgeo': [['roisH', 'an1789H', 'En 1789, Louis XVI est roi.'], ['explorerH', 'mangerH', 'La tomate vient d’Amérique.']],
    'fr-cm2-histgeo': [['fr-cm2-histgeo/usineH', 'fr-cm2-sciences/energieS', 'La machine à vapeur tire son énergie du charbon.'], ['guerre39H', 'europeH', 'Après la guerre, des pays d’Europe choisissent de s’unir.']]
  };
  var tous = []; Object.keys(P).forEach(function (c) { P[c].forEach(function (x) { tous.push([/\//.test(x[0]) ? x[0] : c + '/' + x[0], /\//.test(x[1]) ? x[1] : c + '/' + x[1], x[2]]); }); });
  // de(ligne) : les ponts qui en partent, l'autre bout en second
  monde.Familles = { branches: B, ponts: tous, de: function (cle) { return tous.filter(function (x) { return x[0] === cle || x[1] === cle; }).map(function (x) { return x[0] === cle ? x : [x[1], x[0], x[2]]; }); } };
})(typeof module === 'object' && module.exports ? module.exports : window);
