/* Les vraies images, prises sur Wikimedia Commons par outils/images-vraies.py, servies d'ici : domaine public ou licence libre seulement. L'auteur, la licence et la page sont montrés sous l'image. t : largeur et hauteur du fichier. */
(function (racine) {
  'use strict';
  var V = {
    septembre: { quoi: "Un vrai calendrier romain, d’avant Jules César, à Rome", par: "Fabrizio Garrisi", lic: "CC0", page: "https://commons.wikimedia.org/wiki/File:Fasti_annales,_calendario_numano,_pannello_maggiore_dei_Fasti_Antiates,_84-55_a.C._Palazzo_Massimo_alle_Terme_-FG1.jpg", t: [960, 640], anglais: 'A real Roman calendar, from before Julius Caesar, in Rome' },
    soixante: { quoi: "Une tablette de Babylone, avec des nombres écrits par soixante. Les chiffres noirs ont été ajoutés sur la photo", par: "A. Urcia, Yale Peabody Museum, annotée par T. L. Franklin", lic: "CC0", page: "https://commons.wikimedia.org/wiki/File:YBC-7289-OBV-labeled.jpg", t: [960, 643] },
    fevrier: { quoi: "L’empereur Auguste. Il n’a pas volé de jour à février !", par: "Till Niermann", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Statue-Augustus.jpg", t: [500, 750] },
    bissextile: { quoi: "Un portrait de Jules César, à Turin", par: "Ángel M. Felicísimo", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Retrato_de_Julio_C%C3%A9sar_(26724093101).jpg", t: [500, 882] },
    sandwich: { quoi: "Le vrai comte de Sandwich", par: "Thomas Gainsborough", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:John_Montagu,_4th_Earl_of_Sandwich.jpg", t: [500, 764], anglais: 'The real Earl of Sandwich' },
    chocolat: { quoi: "Une femme verse le chocolat de haut, dans un livre du Mexique, vers 1553", par: "auteur inconnu, Codex Tudela", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Mujer_vertiendo_chocolate_-_Codex_Tudela.jpg", t: [458, 750] },
    ok: { quoi: "Martin Van Buren, « Old Kinderhook »", par: "Mathew Brady et Levin Handy", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Martin_Van_Buren.jpg", t: [500, 676] },
    chiffres: { quoi: "Nos chiffres, de 9 à 1, dans un livre écrit en Espagne en 976", par: "Codex Vigilanus", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Codex_Vigilanus_Primeros_Numeros_Arabigos.jpg", t: [595, 248] },
    egal: { quoi: "Le premier signe égal imprimé, en 1557 : regarde comme il est long !", par: "Robert Recorde", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:First_Equation_Ever.png", t: [784, 83] },
    notes: { quoi: "Le moine Guido, dans un livre du Moyen Âge", par: "auteur inconnu", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Guido_van_Arezzo.jpg", t: [371, 552] },
    robot: { quoi: "Trois robots, sur la scène, dans la pièce de Karel Čapek", par: "auteur inconnu", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Capek_play.jpg", t: [566, 316] },
    clavier: { quoi: "Une des premières machines à écrire de Sholes", par: "George Iles", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Sholes_typewriter.jpg", t: [500, 565] },
    piano: { quoi: "Les petits marteaux d’un vrai piano de Cristofori, de 1720 : le plus vieux piano conservé au monde. Il est à New York", par: "Metropolitan Museum of Art", lic: "CC0", page: "https://commons.wikimedia.org/wiki/File:Grand_Piano_MET_DP300906.jpg", t: [960, 720] },
    hippopotame: { quoi: "Le rhinocéros de Dürer, en 1515. Il ne l’avait jamais vu !", par: "Albrecht Dürer", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:D%C3%BCrer%27s_Rhinoceros,_1515.jpg", t: [500, 396], anglais: 'Dürer’s rhinoceros, in 1515. He had never seen one!' },
    girafe: { quoi: "La girafe donnée au roi de France en 1827, sur une image imprimée à Lille", par: "Blocquel et Castiaux, photo Azurfrog", lic: "CC BY-SA 4.0", page: "https://commons.wikimedia.org/wiki/File:Girafe_donn%C3%A9e_au_roi_de_France_par_le_Pacha.JPG", t: [500, 750] },
    ecole: { quoi: "L’École d’Athènes. Raphaël a peint les savants grecs en train de discuter, vers 1510", par: "Raphaël", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:%22The_School_of_Athens%22_by_Raffaello_Sanzio_da_Urbino.jpg", t: [960, 745] },
    planete: { quoi: "La vraie Uranus, vue de près par la sonde Voyager 2, en 1986", par: "NASA/JPL-Caltech", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Uranus2.jpg", t: [500, 500] },
    vaccin: { quoi: "En 1802, un dessinateur se moque du vaccin : il fait pousser des vaches sur les gens ! Ce n’était qu’une peur", par: "James Gillray", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:The_cow_pock.jpg", t: [960, 687] },
    algebre: { quoi: "La première page du livre d’al-Khwârizmî, dans une copie faite à la main", par: "Copiste inconnu", lic: "domaine public", page: "https://commons.wikimedia.org/wiki/File:Image-Al-Kit%C4%81b_al-mu%E1%B8%ABta%E1%B9%A3ar_f%C4%AB_%E1%B8%A5is%C4%81b_al-%C4%9Fabr_wa-l-muq%C4%81bala.jpg", t: [240, 380] }
  };
  // the caption in English, for the stories that the two courses share
  Object.keys(V).forEach(function (k) { var v = V[k]; if (v.anglais) v.en = { quoi: v.anglais, par: v.par, lic: v.lic === 'domaine public' ? 'public domain' : v.lic, page: v.page, t: v.t }; });
  if (typeof module !== 'undefined') module.exports = V; else racine.Vraies = V;
})(this);
