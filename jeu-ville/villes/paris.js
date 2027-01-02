/* Paris, the centre: the islands, the Louvre, Notre-Dame. Its monuments, panels and street stories are in monuments.js, histoire.js and histoires-rues.js. */
export default {
  nom: 'Paris', pays: 'France', iso: 'fr', langues: ['fr'], gauche: false, centre: [48.85725, 2.342],
  dit: 'la Seine et ses îles', hop: 'Hop ! Paris. Le portail a mangé ta valise, mais il t’a gardé un croissant.', portail: 'luxembourg',
  drapeau: ['0 0 3 2', '<path fill="#EC1920" d="M0 0h3v2H0z"/><path fill="#fff" d="M0 0h2v2H0z"/><path fill="#051440" d="M0 0h1v2H0z"/>'],
  // The mission one does (faire2.js, « arpenter »): count one's steps across the two arms of the Seine, on the bridge of Notre-Dame and on the Petit Pont ; the banks are measured on the game's own plan, in its metres
  faire: { sorte: 'arpenter', qui: 'ahmes', nom: 'Ahmès', fait: 'paris-bras', ponts: [{ a: [491.5, 82.2], b: [459.5, 166.2] }, { a: [360.6, 421.9], b: [348.6, 450.9] }], chez: [496, 76],      // on the pavement of each bridge
    textes: {
      demande: 'Paris est né sur une île, au milieu de la Seine. Pourquoi là ? Mesurons le fleuve avec nos pas ! Va au bord du pont, près de la borne rouge, et traverse : je pose une planche à chaque pas.',
      deja: 'Un grand bras, un petit bras : l’île coupe le fleuve en deux, et chaque pont est plus court.',
      barre: 'Mesure le fleuve',
      va0: 'Va au bord du pont, à la borne rouge. Puis traverse sur le trottoir jusqu’à l’autre borne : je compte tes pas.',
      va: 'Va à la borne rouge, au bord du pont. Puis traverse jusqu’à l’autre borne, sans quitter le trottoir : je compte tes pas.',
      va2: 'Traverse l’île tout droit : l’étoile t’attend au bord du Petit Pont. Compte le petit bras, de borne à borne.',
      compte0: 'Un pas, une planche ! Marche jusqu’à l’autre bord.', compte: 'Un pas, une planche. Va jusqu’à l’autre borne : une mesure va d’un bord à l’autre.',
      quitte: 'Tu as quitté le trottoir du pont avant l’autre bord : le compte est perdu. Une mesure va d’un bord à l’autre. Reprends à la borne rouge.',
      compte1: 'D’un bord à l’autre, ton nombre de pas est :', compte2: 'Le petit bras, en nombre de pas :',
      merci1: 'C’est le grand bras de la Seine. Te voilà sur l’île ! De l’autre côté de l’île coule le petit bras.', oui1: 'Je vais compter le petit bras',
      fin0: 'Le fleuve est large ici, et tu l’as mesuré avec tes pas. Te voilà sur l’île où Paris est né.',
      fin1: 'Le petit bras est bien plus court que le grand. Avec une île au milieu, on traverse le fleuve en deux ponts plus courts au lieu d’un très long.',
      chezToi: 'Chez toi, mesure ta chambre en pas, d’un mur à l’autre.',
      pari: 'L’île coupe la Seine en deux bras. Le grand bras, au nord, est combien de fois plus large que le petit, au sud ? Fais ton pari, puis compte les deux.',
      p0: 'À peu près pareil', p1: 'Environ trois fois', p2: 'Environ dix fois',
      mesure: 'Le grand bras divisé par le petit, cela donne :', pariJuste: 'Ton pari était le bon.', pariFaux: 'Ton pari disait autre chose.',
      sens: 'Avec une île au milieu, on traverse en deux ponts plus courts plutôt qu’un très long : un pont court est plus facile à bâtir. Les premiers habitants vivaient sur l’île.' } },
  // Notre-Dame, seen from the square
  dessin: '<path d="M10 58V14h16v44zM38 58V14h16v44z" fill="#e8d9b8" stroke="#1d2340" stroke-width="2.4" stroke-linejoin="round"/><path d="M26 58V28h12v30z" fill="#dcc9a2" stroke="#1d2340" stroke-width="2.4"/><path d="M32 28V4M29 10h6" stroke="#1d2340" stroke-width="2.2" stroke-linecap="round"/><circle cx="32" cy="36" r="4.600" fill="#7a5bd0" stroke="#1d2340" stroke-width="2"/><path d="M14 58V48c0-5 8-5 8 0v10zM28 58v-9c0-5 8-5 8 0v9zM42 58V48c0-5 8-5 8 0v10z" fill="#6b4a2e" stroke="#1d2340" stroke-width="1.8"/><path d="M15 20v10M21 20v10M43 20v10M49 20v10" stroke="#1d2340" stroke-width="2.4" stroke-linecap="round"/><path d="M10 40h44" stroke="#1d2340" stroke-width="1.6"/>'
};
