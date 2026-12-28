/* Histoire-géographie, CP, France : le programme de cycle 2 de 2026, en vigueur au CP depuis la rentrée 2026.
 * Le texte entier n'a pas pu être ouvert d'ici : tout vient d'extraits (outils-jeux/sources.md), d'où extrait: true partout.
 * « À relire dans le texte officiel : … » : l'idée est dans le programme, mais les mots exacts n'ont pas été vérifiés ; ce n'est jamais une citation.
 * histoires : la petite histoire vraie qui se lit à la fin d'une ligne, et où la suivre. suite : ce que le cahier ne travaille pas encore. */
(window.Programmes = window.Programmes || []).push({
  id: 'fr-cp-histgeo', pays: 'France', classe: 'CP', matiere: 'Histoire-géographie', max: 100, dessins: true,
  carte: { dit: 'Les jours, les familles, le plan de la classe, le grand globe.', dessin: '<svg viewBox="0 0 80 60" aria-hidden="true"><g fill="none" stroke="#1d2342" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><g transform="translate(-2 5)"><rect x="7" y="9" width="34" height="33" rx="3" fill="#ffffff"/><rect x="7" y="9" width="34" height="9" rx="3" fill="#e8504a"/><path d="M15 5v8M33 5v8" fill="none" stroke="#1d2342" stroke-width="3"/><rect x="12" y="23" width="4" height="4" rx="1" fill="#a5dcff" stroke="#1d2342" stroke-width="1"/><rect x="18.6" y="23" width="4" height="4" rx="1" fill="#a5dcff" stroke="#1d2342" stroke-width="1"/><rect x="25.2" y="23" width="4" height="4" rx="1" fill="#a5dcff" stroke="#1d2342" stroke-width="1"/><rect x="31.8" y="23" width="4" height="4" rx="1" fill="#a5dcff" stroke="#1d2342" stroke-width="1"/><rect x="12" y="31" width="4" height="4" rx="1" fill="#a5dcff" stroke="#1d2342" stroke-width="1"/><rect x="18.6" y="31" width="4" height="4" rx="1" fill="#ffd23f" stroke="#1d2342" stroke-width="1"/><rect x="25.2" y="31" width="4" height="4" rx="1" fill="#a5dcff" stroke="#1d2342" stroke-width="1"/><rect x="31.8" y="31" width="4" height="4" rx="1" fill="#a5dcff" stroke="#1d2342" stroke-width="1"/></g><g transform="translate(36 10) scale(.92)"><circle cx="24" cy="24" r="18" fill="#3f8fe8"/><path d="M12 13q8-6 12 0 3 6-4 8-2 8-7 3-5-6-1-11zM28 24q9-4 12 2-2 10-9 12-7-6-3-14z" fill="#4fb865"/></g></g></svg>' },
  source: { titre: 'Programme d’histoire-géographie du cycle 2, arrêté du 22 avril 2026, Bulletin officiel n° 22 du 28 mai 2026',
    url: 'https://www.education.gouv.fr/bo/2026/Hebdo22/MENE2608631A' },
  suite: 'Le programme demande aussi d’explorer l’école et le quartier : cela se fait à pied, avec les essais de chaque ligne.',
  histoires: {
    semaineH: ['En 1582, le calendrier avait pris du retard sur le Soleil. En Italie et en Espagne, on a donc sauté dix jours : on s’est couché le 4 octobre, et réveillé le 15 ! En France, on a sauté dix jours en décembre.', '../jeu-calendrier/', 'La ronde du temps'],
    ventsH: ['Il y a près de deux-mille ans, en Chine, un livre parle d’une cuillère de pierre qui tourne et s’arrête vers le sud. On l’appelait « celle qui montre le sud ». Bien plus tard, l’aiguille aimantée a guidé les bateaux.', '../jeu-matiere/', 'Le labo des petits savants']
  },
  parties: [
    { nom: 'Le temps', dessin: 'temps', extrait: true, lignes: [
      ['semaineH', 'Jours et mois', 'À relire dans le texte officiel : utiliser le calendrier : les jours, les mois, ce qui revient et ce qui n’arrive qu’une fois.', 'semaineH', 'jeu-calendrier', 'Chaque matin, barre le jour sur un calendrier. Combien de dodos avant la prochaine fête ?'],
      ['mesurerH', 'Mesurer le temps', 'À relire dans le texte officiel : connaitre les outils qui mesurent le temps, du sablier au calendrier.', 'mesurerH', 'jeu-horloge', 'Ferme les yeux et lève la main quand tu crois qu’une minute est passée. Quelqu’un regarde la montre.'],
      ['autrefoisH', 'Autrefois', 'À relire dans le texte officiel : comparer la vie d’autrefois et celle d’aujourd’hui.', 'autrefoisH', 'jeu-frise', 'Demande à une personne âgée à quoi elle jouait à ton âge. Joue à ce jeu avec elle.'],
      ['famillesH', 'Les générations', 'À relire dans le texte officiel : situer sa génération et celles d’avant.', 'famillesH', 'jeu-histoire', 'Colle ou dessine trois personnes sur une bande de papier : toi, un parent, un grand-parent.']
    ] },
    { nom: 'L’espace', dessin: 'espace', extrait: true, lignes: [
      ['planH', 'Le plan de la classe', 'À relire dans le texte officiel : lire et faire un plan de la classe.', 'planH', 'jeu-tresor', 'Dessine ta chambre vue du plafond. Cache un objet, fais une croix, et donne le plan à quelqu’un.'],
      ['ventsH', 'Nord, sud, est, ouest', 'À relire dans le texte officiel : connaitre les points cardinaux.', 'ventsH', 'jeu-matiere', 'Regarde où le Soleil se couche. Colle quatre papiers sur les murs : nord, sud, est, ouest.'],
      ['continentsH', 'Terres et océans', 'À relire dans le texte officiel : nommer les continents et les océans, sur le globe et le planisphère.', 'continentsH', 'jeu-3d-globe', 'Gonfle un ballon, dessine les continents au feutre. Où est ta maison ? Où est l’océan le plus grand ?']
    ] }
  ]
});
