// L'école des lettres : les toutes premières pages. Deux dessins à choisir ou un seul geste, et tout est dit à voix haute.
(function () {
  'use strict';
  var L = window.Lettres, G = L.GESTES;
  G.fil1 = 'M100 20 L100 280'; G.pluie1 = 'M160 20 L60 280'; G.route1 = 'M20 150 L420 150'; G.ruisseau1 = 'M20 170 C120 80 150 80 220 150 C290 220 320 220 420 130';
  G.rond1 = 'E150 150 120 125 270 -90'; G.baton1 = 'M100 10 L100 290'; G.pont1 = 'M30 280 C30 -60 330 -60 330 280'; G.bol1 = 'M30 30 C30 350 330 350 330 30';
  G.montagne1 = 'M30 280 L170 30 L310 280'; G.couche1 = 'M20 150 L320 150'; G.creux1 = 'M30 30 C30 350 270 350 270 30';
  function geste(id, dit) { return L.fiche('geste', id, '', dit); }
  // deux dessins : lequel ? puis on le trace
  function ou(genre, id, autre, texte, oui, non, dit) { var f = L.fiche(genre, id, genre === 'cap' ? id : '', dit || ''), n = {}; n[autre] = non; f.q = { images: genre, texte: texte, dit: texte, choix: [id, autre], bon: id, oui: oui, non: n }; return f; }
  L.PAGES['3'] = [
    { id: 'tombe', titre: 'Ça tombe', sous: 'De haut en bas', fiches: [geste('fil1', 'L’araignée descend sur son fil'), geste('pluie1', 'La pluie tombe, poussée par le vent')] },
    { id: 'roule', titre: 'Ça avance', sous: 'Tout le long', fiches: [geste('route1', 'La route : va jusqu’au bout'), geste('ruisseau1', 'Le ruisseau : suis l’eau')] },
    { id: 'rondtrait', titre: 'Rond ou trait ?', sous: 'Touche, puis dessine', fiches: [ou('geste', 'rond1', 'baton1', 'Où est le rond ?', 'Oui, il tourne ! Dessine le rond.', 'Ça, c’est un trait. Le rond est tout rond, comme un ballon.', 'Le rond'), ou('geste', 'baton1', 'couche1', 'Où est le trait debout ?', 'Oui, il est debout ! Dessine le trait.', 'Celui-là est couché. Cherche celui qui est debout.', 'Le trait debout')] },
    { id: 'saute', titre: 'Hop !', sous: 'On saute, on plonge', fiches: [geste('pont1', 'Le pont : monte, puis redescends'), geste('bol1', 'Le bol : descends, puis remonte')] },
    { id: 'montagne', titre: 'Pointu ou creux ?', sous: 'Touche, puis dessine', fiches: [ou('geste', 'montagne1', 'pont1', 'Où est la montagne pointue ?', 'Oui, elle pique ! Dessine la montagne.', 'Ça, c’est un pont tout rond. Cherche ce qui pique.', 'La montagne'), ou('geste', 'creux1', 'montagne1', 'Où est le trou ?', 'Oui, il est creux ! Dessine le trou.', 'Ça, c’est une montagne. Cherche ce qui est creux.', 'Le trou')] },
    { id: 'lettres', titre: 'Deux lettres', sous: 'O et I', fiches: [ou('cap', 'O', 'I', 'Où est la lettre O ? Elle est toute ronde.', 'Oui, c’est le O ! Dessine-le.', 'Ça, c’est le I, tout droit. Le O est tout rond.'), ou('cap', 'I', 'O', 'Où est la lettre I ? Elle est toute droite.', 'Oui, c’est le I ! Dessine-le.', 'Ça, c’est le O, tout rond. Le I est tout droit.')] }
  ];
  // le niveau où chaque page s'apprend d'habitude (pour Joueurs.avance) ; il se lit comme un âge
  L.NIVEAUX = { '3': [3, 3, 3, 3.2, 3.3, 3.5], '4': [3.6, 3.8, 4, 4.2, 4.5, 4.7, 5, 5.2, 5.4, 5.6, 5.8], '7': [6, 6.2, 6.4, 6.6, 6.8, 7, 7.2, 7.5, 7.8] };
})();
