/* La machine à remonter le temps, à 3 ans : une mission très courte par époque, trois questions, deux images, et tout est dit.
 * Une question : { q, bon, faux, oui, non }. Les réussites sont gardées à part (fait[3]) : ensuite, les vraies missions attendent, toutes neuves. */
(function () {
  'use strict';
  const H = window.Histoire;
  const deux = (id, titre, dit, souvenir, note, questions) => ({ id: id, ep: id, type: 'deux', titre: titre, consigne: 'Écoute, puis touche la bonne image.', dit: dit, n: 3, questions: questions, souvenir: souvenir, note: note });
  const M3 = [
    deux('p', `Le mammouth`, `Bienvenue chez les mammouths !`, 'mammouth', `Le mammouth est un gros animal d'il y a très, très longtemps.`, [
      { q: `Où est le mammouth ?`, bon: 'mammouth', faux: 'chat', oui: `Oui ! C'est le gros mammouth, avec ses longs poils.`, non: `Ça, c'est un chat. Le mammouth est très gros, avec une trompe.` },
      { q: `Où est le feu ?`, bon: 'feu', faux: 'collier', oui: `Oui ! Le feu réchauffe et il éclaire.`, non: `Ça, c'est un collier. Le feu est orange et il brille.` },
      { q: `Où est la tente en peau ?`, bon: 'tente', faux: 'voiture', oui: `Oui ! C'est la maison des chasseurs.`, non: `Ça, c'est une voiture. La tente est une petite maison.` },
      { q: `Où est le collier ?`, bon: 'collier', faux: 'sagaie', oui: `Oui ! Un joli collier de coquillages.`, non: `Ça, c'est une lance. Le collier se met autour du cou.` }
    ]),
    deux('e', `La pyramide`, `Nous voici en Égypte !`, 'pyramide', `La pyramide est une très grande construction en pierre.`, [
      { q: `Où est la pyramide ?`, bon: 'pyramide', faux: 'barque', oui: `Oui ! La pyramide est très grande, et pointue en haut.`, non: `Ça, c'est un bateau. La pyramide est pointue en haut.` },
      { q: `Où est le chat ?`, bon: 'chat', faux: 'scarabee', oui: `Oui ! C'est la statue d'un chat.`, non: `Ça, c'est un petit insecte. Cherche le chat, avec ses oreilles pointues.` },
      { q: `Où est le bateau ?`, bon: 'barque', faux: 'pain', oui: `Oui ! Le bateau avance sur l'eau.`, non: `Ça, c'est du pain. Le bateau va sur l'eau.` },
      { q: `Qu'est-ce qui se mange ?`, bon: 'pain', faux: 'jarre', oui: `Oui ! Le pain, c'est bon.`, non: `Ça, c'est un grand pot. Cherche ce que l'on peut manger.` }
    ]),
    deux('g', `Le village gaulois`, `Voici le village des Gaulois !`, 'chaumiere', `Les Gaulois vivaient dans des maisons en bois et en terre.`, [
      { q: `Où est la maison ?`, bon: 'chaumiere', faux: 'casque', oui: `Oui ! C'est la maison des Gaulois.`, non: `Ça, c'est un casque. Dans la maison, on dort et on mange.` },
      { q: `Où est le tonneau ?`, bon: 'tonneau', faux: 'bouclier', oui: `Oui ! Un gros tonneau en bois.`, non: `Ça, c'est un bouclier. Le tonneau est tout rond, comme une grosse boîte en bois.` },
      { q: `Que met-on sur la tête ?`, bon: 'casque', faux: 'amphore', oui: `Oui ! Le casque protège la tête.`, non: `Ça, c'est un grand pot. Cherche le casque.` },
      { q: `Où est la pièce ?`, bon: 'piece', faux: 'tonneau', oui: `Oui ! La pièce sert à payer.`, non: `Ça, c'est un tonneau. La pièce est petite et ronde.` }
    ]),
    deux('m', `Le château fort`, `Voici le château du chevalier !`, 'chateau', `Au château, il y avait des chevaliers.`, [
      { q: `Où est le château ?`, bon: 'chateau', faux: 'tente', oui: `Oui ! Le château a de grandes tours.`, non: `Ça, c'est une petite tente. Le château est grand, avec des tours.` },
      { q: `Où est la couronne ?`, bon: 'couronne', faux: 'heaume', oui: `Oui ! C'est la couronne du roi ou de la reine.`, non: `Ça, c'est le casque du chevalier. La couronne brille.` },
      { q: `Qu'est-ce qui éclaire la nuit ?`, bon: 'chandelle', faux: 'ecu', oui: `Oui ! La petite flamme éclaire.`, non: `Ça, c'est un bouclier. Cherche la petite flamme.` },
      { q: `Où est l'épée ?`, bon: 'epee', faux: 'couronne', oui: `Oui ! C'est l'épée du chevalier.`, non: `Ça, c'est une couronne. L'épée est longue et droite.` }
    ]),
    deux('d', `Le grand bateau`, `Les grands bateaux partent sur la mer !`, 'caravelle', `Le grand bateau avançait avec le vent.`, [
      { q: `Où est le grand bateau ?`, bon: 'caravelle', faux: 'auto', oui: `Oui ! Le vent pousse ses voiles.`, non: `Ça, c'est une voiture : elle roule. Le bateau va sur l'eau.` },
      { q: `Où est le livre ?`, bon: 'livre', faux: 'ancre', oui: `Oui ! Dans le livre, il y a des histoires.`, non: `Ça, c'est l'ancre du bateau. Le livre a des pages.` },
      { q: `Où est le maïs ?`, bon: 'mais', faux: 'boussole', oui: `Oui ! Le maïs a plein de petits grains jaunes.`, non: `Ça, c'est une boussole. Le maïs se mange.` },
      { q: `Où est l'ancre du bateau ?`, bon: 'ancre', faux: 'mais', oui: `Oui ! L'ancre est lourde : elle retient le bateau.`, non: `Ça, c'est du maïs. L'ancre est lourde et pointue.` }
    ]),
    deux('t', `Le train à vapeur`, `Tchou, tchou ! Voici le train !`, 'locomotive', `Le vieux train crachait un gros nuage de vapeur.`, [
      { q: `Où est le train ?`, bon: 'locomotive', faux: 'velo', oui: `Oui ! Tchou, tchou ! C'est le train à vapeur.`, non: `Ça, c'est un vélo. Le train est grand et il fume.` },
      { q: `Où est le vélo ?`, bon: 'velo', faux: 'telephone', oui: `Oui ! Le vélo a deux roues.`, non: `Ça, c'est un vieux téléphone. Le vélo a deux roues.` },
      { q: `Où est la fusée ?`, bon: 'fusee', faux: 'locomotive', oui: `Oui ! La fusée monte dans le ciel.`, non: `Ça, c'est le train : il roule. La fusée monte dans le ciel.` },
      { q: `Qu'est-ce qui sert à téléphoner ?`, bon: 'telephone', faux: 'ampoule', oui: `Oui ! Allô, allô ! C'est un vieux téléphone.`, non: `Ça, c'est une ampoule : elle éclaire. Cherche le téléphone.` }
    ])
  ];
  H.inseca([M3]); H.MISSIONS[3] = M3; H.AGES[3] = [3, 3.1, 3.2, 3.4, 3.6, 3.8];
})();
