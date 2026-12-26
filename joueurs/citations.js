// Des phrases vraies de vraies personnes, pour réfléchir (outils-jeux/tickets/H1.md). Chacune a sa source ; sans source sûre, on ne la met pas. Les phrases étrangères sont traduites ici.
//   Citations.html(racine) : la suivante pour ce joueur, avec son portrait et une question sans bonne réponse. Pas de points.
window.Citations = (function () {
  'use strict';
  // [visage de ../univers/visages/, qui, où et quand, la phrase, la question, source]
  var L = [
    ['', 'Laozi', 'dans un très vieux livre chinois, le Tao Te King (un li fait environ un demi-kilomètre)', 'Un voyage de mille lis a commencé par un pas.', 'Quel premier pas peux-tu faire aujourd’hui ?', 'https://fr.wikisource.org/wiki/Tao_Te_King_(Stanislas_Julien)/Chapitre_64'],
    ['einstein', 'Albert Einstein', 'dans une lettre, en 1952', 'Je n’ai pas de don particulier. Je suis seulement passionnément curieux.', 'Et toi, qu’est-ce qui te rend curieux ?', 'https://conversational-leadership.net/quotation/passionately-curious/'],
    ['newton', 'Isaac Newton', 'dans une lettre à Robert Hooke', 'Si j’ai vu plus loin, c’est en montant sur les épaules de géants.', 'Qui t’a aidé à apprendre quelque chose ?', 'https://en.wikipedia.org/wiki/Standing_on_the_shoulders_of_giants'],
    ['curie', 'Marie Curie', 'dans les souvenirs de sa vie, en 1923', 'Le chemin du progrès n’est ni rapide ni facile.', 'Qu’as-tu réussi après beaucoup d’essais ?', 'https://history.aip.org/exhibits/curie/brief/06_quotes/quotes_03.html'],
    ['', 'Confucius', 'dans les Entretiens, écrits en Chine par ses élèves', 'Savoir que l’on sait quand on sait, et savoir que l’on ne sait pas quand on ne sait pas : voilà le savoir.', 'Est-ce facile de dire « je ne sais pas » ?', 'https://www.gutenberg.org/cache/epub/3330/pg3330.html'],
    ['', 'Juana Inés de la Cruz', 'savante et poétesse du Mexique, dans une lettre de 1691', 'Je n’étudie pas pour écrire, ni pour enseigner, mais seulement pour voir si, en étudiant, j’ignore un peu moins.', 'Pourquoi apprends-tu, toi ?', 'https://lacolmena.uaemex.mx/article/download/5648/4250/'],
    ['', 'Louis Pasteur', 'dans un discours, en 1854', 'Le hasard ne favorise que les esprits préparés.', 'As-tu déjà eu de la chance parce que tu t’étais préparé ?', 'https://en.wikiquote.org/wiki/Louis_Pasteur'],
    ['', 'Térence', 'dans une pièce de théâtre, à Rome, il y a plus de 2 000 ans', 'Je suis un homme : rien de ce qui est humain ne m’est étranger.', 'Peux-tu comprendre quelqu’un de très différent de toi ?', 'https://en.wikipedia.org/wiki/Heauton_Timorumenos'],
    ['ada', 'Ada Lovelace', 'sur une machine à calculer, en 1843', 'La machine tisse des motifs d’algèbre, comme le métier à tisser tisse des fleurs et des feuilles.', 'Les mathématiques peuvent-elles être belles ?', 'https://mathshistory.st-andrews.ac.uk/Biographies/Lovelace/quotations/'],
    ['galilee', 'Galilée', 'sur le grand livre de l’univers, en 1623', 'Il est écrit en langage mathématique.', 'Où vois-tu des nombres ou des formes dans la nature ?', 'https://www.worldhistory.org/trans/Fr/1-19494/galilee/'],
    ['', 'Michel de Montaigne', 'sur le bon professeur, dans les Essais', 'Plutôt la tête bien faite que bien pleine.', 'Vaut-il mieux savoir beaucoup de choses, ou bien réfléchir ?', 'https://hal.univ-reunion.fr/hal-04237278v1/document'],
    ['archimede', 'Archimède', 'd’après Pappus d’Alexandrie, bien plus tard', 'Donne-moi un endroit où me tenir, et je ferai bouger la Terre.', 'Quel outil te rend plus fort ?', 'https://mathshistory.st-andrews.ac.uk/DSB/Archimedes.pdf']
  ];
  function suivante() {
    var j = window.Joueurs && (Joueurs.courant ? Joueurs.courant() : Joueurs.actif()), k = 'citations-' + (j ? j.id : ''), n = 0;
    try { n = Math.max(0, Math.floor(+localStorage.getItem(k))) || 0; localStorage.setItem(k, (n + 1) % L.length); } catch (e) { n = Math.floor(Math.random() * L.length); }
    return L[n % L.length];
  }
  function html(racine) {
    var c = suivante();
    return '<figure class="citation">' + (c[0] ? '<img src="' + (racine || '../') + 'univers/visages/' + c[0] + '.webp" alt="" width="72" height="72">' : '') + '<div><blockquote>« ' + c[3] + ' »</blockquote><figcaption><b>' + c[1] + '</b>, ' + c[2] + ' · <a href="' + c[5] + '" target="_blank" rel="noopener">source</a></figcaption><p>' + c[4] + '</p></div></figure>';
  }
  return { liste: L, suivante: suivante, html: html };
})();
