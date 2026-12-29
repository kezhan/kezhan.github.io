/* The places of real life where the games belong: schools, stations, laboratories… One entry for each kind, only words here; the rooms are in lieux3d.js, the games of each in liens-jeux.js, the doors in villes/ID-lieux.json.
 * c: the colour ; guide: who welcomes ; court: on the front ; nom: inside and on the map ; mot: what the guide says. The insides are made up, and the game says so. */
export const LIEUX = {
  chezmoi: { c: '#c8553d', court: 'Chez moi', nom: 'Chez moi', mot: 'Bienvenue chez toi ! Sur l’étagère, il y a tous les jeux.' },
  ecolemusique: { c: '#8f3f8a', guide: 'lina', court: 'École de musique', nom: 'L’école de musique', mot: 'Entre ! Le violon s’accorde, le piano patiente, et le triangle s’ennuie.' },
  danse: { c: '#c9497a', guide: 'mei', court: 'Danse', nom: 'Le studio de danse', mot: 'Le miroir fait tout comme toi. C’est le meilleur élève.' },
  gym: { c: '#d9601e', guide: 'tom', court: 'Salle de sport', nom: 'La salle de sport', mot: 'On commence par s’échauffer. Mon lit appelle ça « se lever ».' },
  echecs: { c: '#4a3a5e', guide: 'galois', court: 'Club d’échecs', nom: 'Le club d’échecs et de jeux', mot: 'Chut, il réfléchit. Depuis mardi.' },
  musee: { c: '#8a5a12', guide: 'pharaon', court: 'Musée', nom: 'Le musée', mot: 'Ne touche pas aux statues. Elles sont très chatouilleuses.' },
  decouvertes: { c: '#1f7fb5', guide: 'archimede', court: 'Centre des sciences', nom: 'Le centre des sciences', mot: 'Ici, tu peux toucher à tout. C’est même le principe.' },
  labo: { c: '#1f8178', guide: 'curie', court: 'Laboratoire', nom: 'Le laboratoire', mot: 'Quand une expérience rate, on apprend quelque chose. J’ai beaucoup appris.' },
  biblio: { c: '#3f5f9f', guide: 'noether', court: 'Bibliothèque', nom: 'La bibliothèque', mot: 'On parle tout bas. Les livres, eux, crient à l’intérieur.' },
  banque: { c: '#2f6b4f', guide: 'alkhwarizmi', court: 'Banque', nom: 'La banque', mot: 'Le coffre est bien fermé. Même moi, je frappe avant d’entrer.' },
  station: { c: '#17458f', guide: 'tom', court: 'Station', nom: 'La station', mot: 'Le prochain départ est dans deux minutes. Ou dans une bonne idée.' },
  poste: { c: '#b8860b', guide: 'sami', court: 'Poste', nom: 'La poste', mot: 'Une lettre voyage couchée, dans le noir, et arrive de bonne humeur.' },
  docteur: { c: '#3f9a94', guide: 'mei', court: 'Docteur', nom: 'Le cabinet du docteur', mot: 'Tout va bien ? Parfait. C’est le meilleur moment pour poser des questions.' },
  planetarium: { c: '#2b2f6b', guide: 'galilee', court: 'Planétarium', nom: 'Le planétarium', mot: 'Il fait nuit ici, même à midi. Les étoiles apprécient.' },
  mairie: { c: '#a8452a', guide: 'noether', court: 'Mairie', nom: 'La mairie', mot: 'Ici, on décide ensemble. C’est plus long, mais on se fâche moins après.' },
  ecole: { c: '#d08a1e', guide: 'ahmes', court: 'École', nom: 'L’école', mot: 'La cloche dort encore. Profites-en, la classe est à toi.' },
  cafelangues: { c: '#c43a33', guide: 'mei', court: 'Café des langues', nom: 'Le café des langues', mot: 'Ici, on commande dans la langue que l’on veut. On reçoit parfois une surprise.' },
  theatre: { c: '#9c1f3a', guide: 'lina', court: 'Théâtre', nom: 'Le théâtre', mot: 'Le rideau est rouge, les acteurs sont verts : ils ont le trac.' },
  cinema: { c: '#3a2f5e', guide: 'tom', court: 'Cinéma', nom: 'Le cinéma', mot: 'Assieds-toi où tu veux. Le monsieur au grand chapeau vient de partir.' },
  atelier: { c: '#b87400', guide: 'mei', court: 'Atelier d’art', nom: 'L’atelier d’art', mot: 'Mets un tablier. La peinture saute toujours sur ceux qui n’en ont pas.' },
  chantier: { c: '#d99a1e', guide: 'archimede', court: 'Chantier', nom: 'Le chantier', mot: 'Attention à la marche. Elle n’est pas encore construite.' },
  caserne: { c: '#c2261c', guide: 'sami', court: 'Pompiers', nom: 'La caserne des pompiers', mot: 'Le camion est prêt, le café aussi. L’alarme choisit toujours le café.' },
  marche: { c: '#4f8f3a', guide: 'sami', court: 'Marché', nom: 'Le marché', mot: 'Goûtez, goûtez ! C’est de saison, comme moi.' },
  piscine: { c: '#1f93b5', guide: 'tom', court: 'Piscine', nom: 'La piscine', mot: 'L’eau est bonne. Elle dit la même chose de toi.' },
  voyages: { c: '#1f8f6b', guide: 'pharaon', court: 'Voyages', nom: 'L’agence de voyages', mot: 'Où va-t-on ? Moi, je conseille l’Égypte. Je connais quelqu’un là-bas.' }
};
