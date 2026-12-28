/* Les vraies œuvres des films, réduites et converties, rien d'autre de changé. Toutes viennent de Wikimedia Commons ; l'auteur, la licence et la page d'origine sont affichés à la fin du film.
 * t : la taille du dessin des films (les endroits des scènes sont dans ces points) ; le fichier peut être plus fin. f : un fichier déjà ailleurs sur le site. ou : où est l'œuvre, sa taille. */
(function (racine) {
  'use strict';
  var C = 'https://commons.wikimedia.org/wiki/File:', V = {
    vague: { quoi: 'La Grande Vague de Kanagawa', par: 'Hokusai, vers 1831', ou: 'Une estampe de 25 cm sur 38', lic: 'domaine public', page: C + 'Tsunami_by_hokusai_19th_century.jpg', t: [960, 645] },
    nuit: { quoi: 'La Nuit étoilée', par: 'Vincent van Gogh, 1889', ou: 'Musée d’art moderne, New York', lic: 'domaine public', page: C + 'Van_Gogh_-_Starry_Night_-_Google_Art_Project.jpg', t: [960, 760] },
    perle: { quoi: 'La Jeune Fille à la perle', par: 'Johannes Vermeer, vers 1665', ou: 'Mauritshuis, La Haye', lic: 'domaine public', page: C + '1665_Girl_with_a_Pearl_Earring.jpg', t: [929, 1100] },
    joconde: { quoi: 'La Joconde', par: 'Léonard de Vinci, entre 1503 et 1519', ou: 'Musée du Louvre, Paris', lic: 'domaine public', page: C + 'Mona_Lisa,_by_Leonardo_da_Vinci,_from_C2RMF_retouched.jpg', t: [738, 1100] },
    echecs: { quoi: 'La Partie d’échecs', par: 'Sofonisba Anguissola, 1555', ou: 'Musée national, Poznań', lic: 'domaine public', page: C + 'The_Chess_Game_-_Sofonisba_Anguissola.jpg', t: [960, 758] },
    chauvet: { quoi: 'Les chevaux de la grotte Chauvet, sur sa copie exacte', par: 'Photo : Communication Grotte Chauvet 2', ou: 'Grotte Chauvet 2, Ardèche', lic: 'CC BY-SA 4.0', page: C + 'Panneau_des_chevaux-detail%C2%A9_Patrick_Aventurier_-_Grotte_Chauvet_2_Ard%C3%A8che.jpg', t: [960, 640] },
    pont: { quoi: 'Le Bord de la rivière à la fête de Qingming, le pont', par: 'Zhang Zeduan, début du 12e siècle', ou: 'Musée du Palais, Pékin', lic: 'domaine public', page: C + 'Along_the_River_During_the_Qingming_Festival_(detail_of_original).jpg', t: [960, 480] },
    rouleau: { quoi: 'Le rouleau entier, plus de cinq mètres de long', par: 'Zhang Zeduan, début du 12e siècle', ou: 'Musée du Palais, Pékin', lic: 'domaine public', page: C + 'Alongtheriver_QingMing.jpg', t: [1280, 60] },
    // la salle de tous les jours : de vraies photos, posées dans des films dessinés (vues)
    pleinelune: { quoi: 'La Lune, face tournée vers nous', par: 'NASA, JPL, USGS, sonde Galileo, 7 décembre 1992', ou: 'Photo recadrée, couleurs adoucies', lic: 'domaine public', page: C + 'Full_moon.jpeg', t: [900, 900] },
    doublearc: { quoi: 'Un arc-en-ciel double, en Alaska', par: 'Photo : Eric Rolph', ou: 'Parc national de Wrangell-Saint-Élie, États-Unis', lic: 'CC BY-SA 2.5', page: C + 'Double-alaskan-rainbow.jpg', t: [960, 504] },
    os: { quoi: 'Un os gravé de questions, règne de Wu Ding, vers 1200 avant notre ère', par: 'Photo : BabelStone', ou: 'Une omoplate, en Chine, à l’époque des Shang', lic: 'CC BY-SA 3.0', page: C + 'Shang_dynasty_inscribed_scapula.jpg', t: [840, 1294] }
  };
  V.adresse = function (id) { return V[id].f || 'vraies/' + id + '.webp'; }; Object.defineProperty(V, 'adresse', { enumerable: false });
  if (typeof module !== 'undefined') module.exports = V; else racine.Images = V;
})(typeof window === 'undefined' ? this : window);
