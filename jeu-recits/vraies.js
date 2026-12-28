/* Les vraies images. ou : celles du musée, servies de là-bas sans copie, ou les nôtres (vraies/), prises sur Wikimedia Commons par outils/images-vraies.py. Domaine public seulement ; l'auteur, la licence et la page sont montrés sous l'image. */
(function (R) {
  'use strict';
  var V = {
    corbeau: { ou: '../jeu-musee/vraies/lafontaine.webp', quoi: 'Le Corbeau et le Renard, gravé vers 1838. On dirait que l’oiseau porte des lunettes !', par: 'J. J. Grandville', lic: 'domaine public', page: 'https://commons.wikimedia.org/wiki/File:Granville_1803-47.jpg', t: [500, 559] },
    cyclope: { ou: '../jeu-musee/vraies/odyssee.webp', quoi: 'Ulysse et les sirènes, sur un vrai vase grec : une autre étape du voyage. Nos dessins imitent ces vases', par: 'Le Peintre des sirènes, vers 480 avant J.-C.', lic: 'domaine public', page: 'https://commons.wikimedia.org/wiki/File:Odysseus_Sirens_BM_E440_n2.jpg', t: [960, 672] },
    singe: { ou: '../jeu-musee/vraies/occident.webp', quoi: 'Le Roi Singe, dans un livre chinois du XIXe siècle', par: 'auteur inconnu', lic: 'domaine public', page: 'https://commons.wikimedia.org/wiki/File:Xiyou.PNG', t: [500, 712] },
    alibaba: { ou: '../jeu-musee/vraies/nuits.webp', quoi: 'Shéhérazade raconte, et le sultan écoute : une peinture de 1880', par: 'Ferdinand Keller', lic: 'domaine public', page: 'https://commons.wikimedia.org/wiki/File:Ferdinand_Keller_-_Scheherazade_und_Sultan_Schariar_(1880).jpg', t: [500, 398] },
    cosette: { ou: 'vraies/cosette.webp', quoi: 'Cosette balaie la cour avec un balai plus grand qu’elle. Une gravure célèbre, faite pour un livre du XIXe siècle', par: 'Émile Bayard', lic: 'domaine public', page: 'https://commons.wikimedia.org/wiki/File:Ebcosette.jpg', t: [500, 762] }
  };
  R.VraiesRecits = V; if (typeof module === 'object') module.exports = V;
})(typeof window === 'object' ? window : global);
