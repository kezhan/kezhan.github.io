// L'atelier des guirlandes : six étapes, une par année d'école (K52). Chargé après grands.js, dans la même écriture.
// Un défi garde pour toujours sa série (4, 7 ou 9) et son numéro : c'est ainsi que la progression est enregistrée. Les nouveaux vont à la fin.
// Nouveautés :
//   M0..M3   hélice (un petit moteur), B0 B1  sonnette ; elles comptent comme une ampoule
//   A0d      ampoule dévissée au départ : un appui la revisse
//   but.sens       le sens voulu de chaque hélice : 1 comme une montre, -1 à l'envers
//   ordre: 'libre' les pièces du tiroir vont dans n'importe quel trou
//   symboles       tout le plan est dessiné avec les signes des schémas
//   tri            pas de circuit : des objets à ranger dans des boîtes (tri.js) ; avec banc, chaque objet s'essaie d'abord entre deux pinces
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(require('./grands.js'));
  else fabrique(racine.Defis);
})(this, function (D) {
  'use strict';
  D['4'].push(
    { titre: 'Électrique ou pas ?',
      dire: 'Range chaque objet : est-ce qu’il a besoin d’électricité pour marcher ?',
      bravo: 'Bravo ! Sans électricité, la lampe, la télévision et l’aspirateur s’arrêtent. Les prises, c’est pour les adultes !',
      tri: { boites: [['oui', 'avec électricité', 'eclair'], ['non', 'sans électricité', 'main']], objets: ['lampe:oui', 'tele:oui', 'aspi:oui', 'ballon:non', 'livre:non', 'ciseaux:non'] } },
    { titre: 'La pile a disparu', montre: true,
      dire: 'L’ampoule dort : il n’y a rien pour pousser le courant. Pose la pile dans le trou !',
      astuce: 'Le petit fil ne suffit pas : c’est la pile qui donne le courant. Pose-la dans le trou !',
      bravo: 'Oui ! La pile donne le courant, et l’ampoule se réveille.',
      plan: ['L1 A0   L2',
             'L0 [P0] L3'], plus: ['I1'] },
    { titre: 'L’hélice', geste: true,
      dire: 'Tourne les fils posés sur un rond. Le courant fera tourner l’hélice !',
      bravo: 'Elle tourne ! Le courant peut faire de la lumière, et aussi du mouvement.',
      plan: ['L1*3 M0 L2',
             'L0   P0 L3*1'] },
    { titre: 'Pile, prise ou rien ?',
      dire: 'Où chaque objet prend-il sa force : dans une pile, à une prise, ou nulle part ?',
      bravo: 'Bravo ! Une pile se transporte partout. Une prise est très forte, et dangereuse : on n’y met jamais les doigts.',
      tri: { boites: [['pile', 'une pile', 'pile'], ['prise', 'une prise', 'prise'], ['non', 'rien', 'main']], objets: ['torche:pile', 'telecommande:pile', 'frigo:prise', 'lavelinge:prise', 'velo:non', 'ciseaux:non'] } },
    { titre: 'La sonnette', geste: true,
      dire: 'Ding dong ! Pose le fil qui manque, puis appuie sur le bouton pour faire sonner la cloche.',
      bravo: 'Ding dong ! Quand on appuie sur une sonnette, on ferme le chemin du courant.',
      plan: ['L1 B0 [I1] L2',
             'L0 P0 S0   L3'] },
    { titre: 'L’ampoule dévissée', geste: true,
      dire: 'Les fils sont bien mis, et pourtant tout est éteint ! Cherche l’ampoule qui n’est pas bien vissée, et touche-la.',
      bravo: 'Bien vu ! Une ampoule mal vissée fait un trou dans le chemin, comme un fil coupé.',
      plan: ['L1 A0 A0d L2',
             'I0 .  .   I0',
             'L0 I1 P0  L3'] }
  );
  D['7'].push(
    { titre: 'Le banc d’essai',
      dire: 'Touche un objet pour l’essayer entre les deux pinces. L’ampoule brille ? Alors il laisse passer le courant. Range-le !',
      bravo: 'Tous les objets en métal laissent passer le courant : ce sont des conducteurs. Les autres l’arrêtent : ce sont des isolants.',
      tri: { banc: true, boites: [['oui', 'conducteur : ça passe', 'passe'], ['non', 'isolant : ça bloque', 'bloque']], objets: ['cle:oui', 'cuillere:oui', 'piece:oui', 'trombone:oui', 'gomme:non', 'ficelle:non', 'bouchon:non', 'regle:non'] } },
    { titre: 'Trois pannes',
      dire: 'Plus rien ne marche ! Il y a trois pannes dans ce circuit. Trouve-les et répare tout.',
      bravo: 'Une ampoule dévissée, un fil de travers, un interrupteur ouvert : un seul trou dans la boucle, et tout s’éteint.',
      plan: ['L1   A0d I1 L2~',
             'I0*1 .   .  S1',
             'L0   I1  P0 L3'] },
    { titre: 'La lampe de poche', ordre: 'libre',
      dire: 'Fabrique une lampe de poche : pose la pile et l’ampoule, tourne le fil, puis allume.',
      astuce: 'Il reste un trou dans la boucle. Pose la pile et l’ampoule : l’ordre n’a pas d’importance !',
      bravo: 'Une pile, une ampoule, un bouton et une boucle : il y a tout cela dans une lampe de poche.',
      plan: ['L1 I1   [A0] L2',
             'S1 .    .    I0',
             'L0 [P0] I1   L3*1'] },
    { titre: 'Un bouton pour tout',
      dire: 'Un seul bouton doit allumer l’ampoule ET l’hélice, ou tout éteindre. Où le poser ?',
      astuce: 'Cherche le fil où passe TOUT le courant, avant qu’il se sépare : c’est là qu’il faut le bouton.',
      bravo: 'Près de la pile, tout le courant passe par le même fil : le bouton commande tout d’un coup.',
      but: { logique: [function (a) { return a; }, function (a) { return a; }] },
      plan: ['L1 [I1] A0   L2',
             'T0 [I1] M0   T2',
             'L0 P0   [S0] L3'] },
    { titre: 'Dans l’autre sens',
      dire: 'Fais tourner l’hélice dans le sens de la flèche. Regarde bien la pile !',
      astuce: 'L’hélice change de sens quand le courant arrive par l’autre côté. Touche la pile pour la retourner !',
      bravo: 'En retournant la pile, on retourne le courant, et l’hélice change de sens. Une ampoule, elle, brille dans les deux sens !',
      but: { sens: [-1] },
      plan: ['L1   M0   I1 L2',
             'I0*1 .    .  I0',
             'L0   P0*2 I1 L3'] }
  );
  D['9'].push(
    { titre: 'Le langage des schémas', symboles: true,
      dire: 'Les électriciens dessinent chaque pièce avec un signe. Il manque l’ampoule : quel signe la montre ?',
      astuce: 'L’ampoule est un rond avec une croix. Deux traits, un long et un court, c’est la pile.',
      bravo: 'Le rond avec une croix : l’ampoule. Un trait long et un trait court : la pile, et le + est du côté du long.',
      plan: ['L1   [A0] I1 L2',
             'I0*1 .    .  I0',
             'L0   P0   S0 L3*2'], plus: ['P0', 'S0'] },
    { titre: 'Lire un schéma', symboles: true,
      dire: 'Ce schéma est à finir : deux ampoules en dérivation, bien brillantes, et un interrupteur pour les deux.',
      astuce: 'Chaque ampoule doit avoir son propre chemin : pose les fils à trois branches aux deux croisements.',
      bravo: 'Tu as fini le schéma ! Dans tous les pays, ces signes veulent dire la même chose.',
      but: { fort: true },
      plan: ['L1   I1 A0   L2',
             '[T0] I1 [A0] [T2]',
             'L0*3 P0 S0   L3'] }
  );

  D.ETAPES = [
    { nom: 'Le chemin du courant', l: [['4', 0], ['4', 1], ['4', 2], ['4', 11], ['4', 3], ['4', 12], ['4', 4], ['4', 10]] },
    { nom: 'Boutons, sonnette et guirlandes', l: [['4', 5], ['4', 13], ['4', 6], ['4', 14], ['4', 7], ['4', 15], ['4', 8], ['4', 9]] },
    { nom: 'La boucle et les conducteurs', l: [['7', 0], ['7', 1], ['7', 10], ['7', 2], ['7', 12], ['7', 3], ['7', 11]] },
    { nom: 'Série, dérivation et moteur', l: [['7', 4], ['7', 5], ['7', 14], ['7', 6], ['7', 13], ['7', 8], ['7', 9]] },
    { nom: 'Schémas, piles et raccourcis', l: [['7', 7], ['9', 10], ['9', 0], ['9', 11], ['9', 3], ['9', 5]] },
    { nom: 'Les boutons qui commandent', l: [['9', 1], ['9', 2], ['9', 4], ['9', 6], ['9', 7], ['9', 8], ['9', 9]] }
  ];
  return D;
});
