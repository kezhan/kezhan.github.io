/* Les repères scolaires de quatre pays, pour l'espace des parents seulement (aucune page d'enfant ne charge ce fichier).
 *   <script src="programmes.js"></script>  après calcul.js et francais.js
 *
 * Pour chaque notion et chaque pays (F France, L Luxembourg, C Chine, E Angleterre) : [âge à la fin de l'année ou du cycle où elle est attendue, classe, source, précision].
 * Pas de case = « non vérifié » : rien trouvé dans un texte officiel. On ne remplit jamais de mémoire. Le détail et les limites : outils-jeux/sources.md.
 * lu : 'extrait' = vu en extrait de recherche, ce qui n'est pas « lu dans le texte officiel » : les sites officiels étaient fermés à l'atelier. Aucun texte n'a été lu en entier.
 *
 * Âges : France, CP de 6 à 7 ans, puis un an par classe. Luxembourg, cycle 2 : 6 et 7 ans, cycle 3 : 8 et 9, cycle 4 : 10 et 11 ; puis 7e, 6e, 5e, 4e.
 * Chine, entrée à 6 ans révolus au 1er septembre : fin de 2e année 8 ans, de 4e 10 ans, de 6e 12 ans, de 9e 15 ans, du lycée 18 ans.
 * Angleterre : Year 1 de 5 à 6 ans, puis un an par classe ; fin du key stage 1 à 7 ans, du 2 à 11, du 3 à 14, du 4 à 16. */
(function (monde) {
  'use strict';
  var LU = '2026-12-24', LU2 = '2027-01-02', PAYS = { F: 'France', L: 'Luxembourg', C: 'Chine', E: 'Angleterre' };
  function s(pays, titre, url, note) { return { pays: pays, titre: titre, url: url, lu: 'extrait', date: pays === 'E' ? LU2 : LU, note: note || '' }; }
  var EDU = 'https://www.education.gouv.fr/', SCOL = 'https://eduscol.education.gouv.fr/', MEN = 'https://men.public.lu/dam-assets/catalogue-publications/', GOV = 'https://www.gov.uk/government/publications/national-curriculum-in-england-';
  var SOURCES = {
    f1: s('F', 'Programme de mathématiques du cycle 1, 2024', EDU + 'sites/default/files/document/Annexe%202%20%E2%80%93%20Programme%20d%E2%80%99enseignement%20pour%20l%E2%80%99acquisition%20des%20premiers%20outils%20math%C3%A9matiques%20du%20cycle%201-403815.pdf', 'Paru au BO n° 41 du 31 octobre 2024, en vigueur depuis la rentrée 2025. Le programme de maternelle du BO n° 19 du 7 mai 2026 y renvoie pour les mathématiques.'),
    f2: s('F', 'Programme de mathématiques du cycle 2, BO n° 41 du 31 octobre 2024', EDU + 'sites/default/files/document/Annexe%204%20%E2%80%93%20Programme%20de%20math%C3%A9matiques%20du%20cycle%202-403821.pdf'),
    f3: s('F', 'Programme de mathématiques du cycle 3, BO n° 16 du 17 avril 2025', EDU + 'sites/default/files/programme-de-math-matiques-pour-le-cycle-3-439827.pdf', 'Une partie des extraits vient du projet de décembre 2024.'),
    f6: s('F', 'Livret d’accompagnement de mathématiques, 6e, 2026', SCOL + 'sites/default/files/document/2026livretaccompagnementmaths6e-pdf-126656.pdf'),
    f5: s('F', 'Programme de mathématiques du cycle 4, BO n° 10 du 5 mars 2026', EDU + 'sites/default/files/document/Annexe%202%20%E2%80%93%20Programme%20de%20math%C3%A9matiques%20pour%20le%20cycle%204-480716.pdf', 'En vigueur en 5e depuis la rentrée 2026.'),
    f4e: s('F', 'Attendus de fin d’année de 4e', SCOL + 'sites/default/files/document/16-maths-4e-attendus-eduscol1114746pdf-74682.pdf', 'Encore en vigueur en 4e pour 2026-2027.'),
    f3e: s('F', 'Attendus de fin d’année de 3e', SCOL + 'sites/default/files/document/18-maths-3e-attendus-eduscol1114748pdf-74688.pdf', 'Encore en vigueur en 3e pour 2026-2027.'),
    fl: s('F', 'Programme de spécialité de mathématiques de première générale', EDU + 'sites/default/files/document/Programme%20de%20math%C3%A9matiques%20de%20premi%C3%A8re%20g%C3%A9n%C3%A9rale-248133.pdf', 'Texte d’avant la rentrée 2026. Le nouveau (BO n° 14 du 2 avril 2026) n’a pas pu être lu.'),
    ff: s('F', 'Programme de français du cycle 2, 2024', EDU + 'sites/default/files/document/Annexe%203%20%E2%80%93%20Programme%20de%20fran%C3%A7ais%20du%20cycle%202-403818.pdf'),
    fo: s('F', 'Programme du cycle 1, langage oral et écrit', EDU + 'sites/default/files/document/Annexe%201%20%E2%80%93%20Programme%20d%E2%80%98enseignement%20pour%20le%20d%C3%A9veloppement%20et%20la%20structuration%20du%20langage%20oral%20et%20%C3%A9crit%20du%20cycle%201-403812.pdf'),
    fa1: s('F', 'Attendus de fin d’année de CE1, français', 'https://cache.media.education.gouv.fr/file/20/29/9/ensel283_annexe3_1120299.pdf', 'Texte d’avant le programme de 2024.'),
    fa2: s('F', 'Attendus de fin d’année de CE2, français', SCOL + 'sites/default/files/document/05-francais-ce2-attendus-eduscol1115603pdf-74631.pdf', 'Texte d’avant le programme de 2024.'),
    f3f: s('F', 'Programme de français du cycle 3, BO n° 16 du 17 avril 2025', EDU + 'sites/default/files/programme-de-fran-ais-pour-le-cycle-3-439824.pdf'),
    fa5: s('F', 'Attendus de fin d’année de CM2, français', SCOL + 'sites/default/files/document/09-francais-cm2-attendus-eduscol1114739pdf-74652.pdf', 'Texte d’avant le programme de 2025.'),
    fa5e: s('F', 'Attendus de fin d’année de 5e, français', SCOL + 'sites/default/files/document/13-francais-5e-attendus-eduscol1114743pdf-74673.pdf', 'La recherche ne dit pas si ce texte est toujours en vigueur.'),
    fa4e: s('F', 'Attendus de fin d’année de 4e, français', SCOL + 'sites/default/files/document/15-francais-4e-attendus-eduscolpdf-74679.pdf', 'La recherche ne dit pas si ce texte est toujours en vigueur.'),
    fa3e: s('F', 'Attendus de fin d’année de 3e, français', SCOL + 'sites/default/files/document/17-francais-3e-attendus-eduscolpdf-74685.pdf', 'La recherche ne dit pas si ce texte est toujours en vigueur.'),
    fs: s('F', 'Programme de français de seconde, 2019', EDU + 'sites/default/files/document/Programme%20de%20fran%C3%A7ais%20de%20seconde%20g%C3%A9n%C3%A9rale%20et%20technologique-251862.pdf', 'Il a peut-être été remplacé depuis.'),
    fm: s('F', 'Programmes des cycles 2, 3 et 4 consolidés', EDU + 'media/29273/download', 'La recherche ne dit pas si cette version est toujours en vigueur.'),
    l26: s('L', 'Plan d’études, enseignement fondamental, 2026', 'https://script.lu/sites/default/files/2026-02/Plan%20d%27etudes%20-%20Enseignement%20fondamental%20%282026%29.pdf', 'En vigueur aux cycles 1 et 2 depuis la rentrée 2026, aux cycles 3 et 4 à la rentrée 2027.'),
    l11: s('L', 'Plan d’études, école fondamentale, 2011', MEN + 'courriers-de-leducation-nationale/numeros-speciaux/plan-etudes-ecoles-fondamentale.pdf', 'En vigueur aux cycles 3 et 4 jusqu’à la rentrée 2027.'),
    ln: s('L', 'Niveaux de compétence, cycles 1 à 4', MEN + 'enseignement-fondamental/informations-generales/niveaux-competence-c-1-4-fr.pdf'),
    le: s('L', 'Épreuves communes de la fin du cycle 4', MEN + 'orientation/informations-generales/epreuves-communes-c4.pdf'),
    ls: s('L', 'Socles de mathématiques, division inférieure du secondaire', MEN + 'enseignement-secondaire/apprentissages/mathematiques-division-inferieure-enseignement-secondaire.pdf', 'Socles de fin de 6e et de fin de 4e ; une autre page du ministère écrit 6e et 5e.'),
    c22: s('C', 'Standards de mathématiques de l’enseignement obligatoire, 2022 (义务教育数学课程标准)', 'http://www.moe.gov.cn/srcsite/A26/s8001/202204/t20220420_619921.html', 'Avis officiel. Le texte a été lu dans des citations reprises par des universités et des bureaux d’éducation. Une révision de 2025 est signalée par un site non officiel.'),
    cl: s('C', 'Standards de mathématiques du lycée, 2017 révisés en 2020 (普通高中数学课程标准)', 'https://www.pep.com.cn/xw/zt/rjwy/gzkb2020/202205/P020220517519489596282.pdf'),
    cy: s('C', 'Standards de chinois de l’enseignement obligatoire, 2022, cités par l’éditeur scolaire public', 'https://www.pep.com.cn/bks/xxyw/jzjd/202512/W020251202575246044880.pdf'),
    e1: s('E', 'Programme de mathématiques, key stages 1 à 4', GOV + 'mathematics-programmes-of-study/national-curriculum-in-england-mathematics-programmes-of-study', 'Un nouveau programme est en consultation : celui-ci peut changer.'),
    e2: s('E', 'Programme de sciences, key stages 1 à 4', GOV + 'science-programmes-of-study/national-curriculum-in-england-science-programmes-of-study'),
    e3: s('E', 'Programme d’ensemble des key stages 1 et 2', 'https://assets.publishing.service.gov.uk/media/5a81a9abe5274a2e8ab55319/PRIMARY_national_curriculum.pdf'),
    e4: s('E', 'Programme de géographie, key stages 1 à 3', GOV + 'geography-programmes-of-study/national-curriculum-in-england-geography-programmes-of-study'),
    e5: s('E', 'Programme de langues, key stages 2 et 3', GOV + 'languages-progammes-of-study')
  };
  // une notion : identifiant, nom pour un parent, savoirs de calcul.js ou de francais.js (ou jeux), repères par pays
  function n(id, nom, savoirs, reperes) { return { id: id, nom: nom, savoirs: savoirs ? savoirs.split(' ') : [], jeux: [], F: reperes.F || null, L: reperes.L || null, C: reperes.C || null, E: reperes.E || null }; }
  function g(id, nom, jeux, reperes) { var x = n(id, nom, '', reperes || {}); x.jeux = jeux.split(' '); return x; }
  var CP = 7, CE1 = 8, CE2 = 9, CM1 = 10, CM2 = 11;
  var MATIERES = [
    { id: 'calcul', nom: 'Calcul', mesure: true,
      jeux: 'jeu-programme jeu-notions jeu-3d-sentier jeu-calcul jeu-tables jeu-train jeu-fractions jeu-algebre jeu-monnaie jeu-argent jeu-patisserie jeu-hasard jeu-gazette jeu-foire jeu-chances jeu-mesures jeu-marche-noel jeu-tournee-traineau jeu-flocons jeu-formes jeu-pixel jeu-3d-cubes jeu-logique jeu-enquetes jeu-ludotheque jeu-echecs jeu-robot jeu-atelier-robot jeu-codes jeu-ponts'.split(' '),
      notions: [
        n('compter5', 'Compter jusqu’à 5', 'compte5', { F: [4, 'avant 4 ans', 'f1', 'petits nombres, jusqu’à cinq'] }),
        n('compter10', 'Compter jusqu’à 10', 'compte10 apres10', { F: [6, 'maternelle', 'f1', 'dénombrer jusqu’à dix, à partir de 4 ans'] }),
        n('plus10', 'Additions jusqu’à 10', 'plus5 plus10 ami10', { F: [CP, 'CP', 'f2', 'compléments à 10, décompositions des nombres inférieurs à 10'], L: [8, 'cycle 2', 'ln', 'additions de tête de 0 à 20'], C: [8, '1re et 2e années', 'c22', '20以内数的加减法'], E: [6, 'Year 1', 'e1', 'additions et soustractions jusqu’à 20, zéro compris'] }),
        n('moins20', 'Enlever un nombre plus petit que 10', 'moins5 moins10 moins20 moinspasse', { F: [CP, 'CP', 'f2', 'soustraire un nombre inférieur à 9'], L: [8, 'cycle 2', 'ln', 'soustractions de tête de 0 à 20'], C: [8, '1re et 2e années', 'c22', '20以内数的加减法'], E: [6, 'Year 1', 'e1', 'additions et soustractions jusqu’à 20, zéro compris'] }),
        n('tables+', 'Les tables d’addition et les doubles', 'dix double passe', { F: [CP, 'CP', 'f2', 'tables d’addition connues dans les deux sens, doubles'], L: [8, 'cycle 2', 'ln', 'répertoire additif de 0 + 0 à 9 + 9'], C: [8, '1re et 2e années', 'c22', '20以内数的加减法'], E: [7, 'Year 2', 'e1', 'résultats connus jusqu’à 20, et ceux qu’on en tire jusqu’à 100'] }),
        n('nombres100', 'Les nombres jusqu’à 100', 'apres100', { F: [CP, 'CP', 'f2', 'nombres entiers jusqu’à cent'], L: [8, 'cycle 2', 'l26', 'décomposer les nombres jusqu’à 100'], C: [8, '1re et 2e années', 'c22', '万以内数'] }),
        n('plus1', 'Ajouter un petit nombre', 'plus20 plus1 plus1r', { F: [CP, 'CP', 'f2', 'ajouter à un nombre inférieur à 100 un nombre inférieur à 9'], L: [8, 'cycle 2', 'ln', 'additions de tête de 0 à 100'], C: [8, '1re et 2e années', 'c22', '百以内数的加减法'], E: [7, 'Year 2', 'e1', 'un nombre à deux chiffres et des unités'] }),
        n('dizaines', 'Ajouter ou enlever des dizaines', 'dizaines plusdiz moinsdiz', { F: [CE1, 'CE1', 'f2', 'par exemple 234 + 60 ou 541 − 20'], L: [8, 'cycle 2', 'ln', 'calcul de tête de 0 à 100'], C: [8, '1re et 2e années', 'c22', '百以内数的加减法'], E: [7, 'Year 2', 'e1', 'un nombre à deux chiffres et des dizaines'] }),
        n('deux', 'Additions et soustractions à deux chiffres', 'plus2 plus2r moins1r moins2 moins2r', { F: [CE1, 'CE1', 'f2', 'nombres jusqu’à mille, soustraction posée'], L: [8, 'cycle 2', 'ln', 'calcul de tête de 0 à 100'], C: [8, '1re et 2e années', 'c22', '两位数的加减法'], E: [7, 'Year 2', 'e1', 'deux nombres à deux chiffres'] }),
        n('trois', 'Additions et soustractions à trois chiffres', 'plus3 moins3', { F: [CE1, 'CE1', 'f2', 'nombres jusqu’à mille, soustraction posée'], C: [8, '1re et 2e années', 'c22', '三位数的加减法'], E: [8, 'Year 3', 'e1', 'nombres jusqu’à trois chiffres, en colonnes'] }),
        n('fois5', 'Les tables de 2, 3, 4, 5 et 10', 'fois2 fois510 fois34', { F: [CE1, 'CE1', 'f2', 'tables de 1 à 6 et de 10'], C: [8, '1re et 2e années', 'c22', '表内乘除法'], E: [8, 'Year 3', 'e1', 'tables de 2, 5 et 10 en Year 2, de 3, 4 et 8 en Year 3'] }),
        n('fois9', 'Toutes les tables de multiplication', 'fois69', { F: [CE2, 'CE2', 'f2', 'toutes les tables, dans les deux sens'], L: [10, 'cycle 3', 'l26', 'de 0 × 0 à 10 × 10'], C: [8, '1re et 2e années', 'c22', '表内乘除法'], E: [9, 'Year 4', 'e1', 'toutes les tables, jusqu’à 12 × 12'] }),
        n('divise', 'Diviser avec les tables', 'partage divise', { L: [10, 'cycle 3', 'l26', 'l’opération inverse des tables'], C: [8, '1re et 2e années', 'c22', '表内乘除法'], E: [9, 'Year 4', 'e1', 'les divisions qui vont avec les tables, jusqu’à 12 × 12'] }),
        n('grands', 'Additionner de grands nombres', 'plus4', { F: [CE2, 'CE2', 'f2', 'nombres jusqu’à dix mille'], L: [10, 'cycle 3', 'l26', 'nombres jusqu’à 100 000'], E: [9, 'Year 4', 'e1', 'nombres jusqu’à quatre chiffres, en colonnes'] }),
        n('fois21', 'Multiplier par un nombre à un chiffre', 'fois21', { F: [CE2, 'CE2', 'f2', 'multiplication posée'], L: [10, 'cycle 3', 'l26', 'nombres jusqu’à 100 000'], C: [10, '3e et 4e années', 'c22', '两位数乘除三位数'], E: [9, 'Year 4', 'e1', 'nombres à deux et trois chiffres, multiplication posée'] }),
        n('fois22', 'Multiplier par un nombre à deux chiffres', 'fois22', { F: [CM1, 'CM1', 'f3', 'poser le produit de deux nombres entiers'], L: [10, 'cycle 3', 'l26', 'nombres jusqu’à 100 000'], C: [10, '3e et 4e années', 'c22', '两位数乘除三位数'], E: [10, 'Year 5', 'e1', 'multiplication posée par un nombre à deux chiffres'] }),
        n('divise2', 'Diviser un grand nombre', 'divise2', { F: [CM1, 'CM1', 'f3', 'division posée par un nombre à un chiffre'], L: [10, 'cycle 3', 'l26', 'nombres jusqu’à 100 000'], C: [10, '3e et 4e années', 'c22', '两位数乘除三位数'], E: [10, 'Year 5', 'e1', 'nombres jusqu’à quatre chiffres, divisés par un chiffre'] }),
        n('moities', 'Les moitiés', 'moitie', {}),
        n('manque', 'Trouver le nombre qui manque', 'trou20 ami100', {}),
        n('foisdix', 'Multiplier par 10 et par 100', 'foisdix', {}),
        n('part', 'La fraction d’une quantité', 'part', { F: [CM2, 'CM2', 'f3', 'calculer des fractions de quantités'] }),
        n('fracmeme', 'Additions de fractions de même dénominateur', 'fracmeme', { F: [CM1, 'CM1', 'f3', 'fractions de même dénominateur'], L: [12, 'cycle 4', 'l11', 'addition et soustraction de fractions'], C: [10, '3e et 4e années', 'c22', '同分母分数的加减'] }),
        n('fraceg', 'Fractions égales', 'fraceg', { L: [12, 'cycle 4', 'l11', 'établir des fractions équivalentes'] }),
        n('fracdif', 'Additions de fractions différentes', 'fracdif', { F: [13, '5e', 'f5', 'dénominateurs quelconques'], L: [12, 'cycle 4', 'l11', 'réduire pour additionner et soustraire'], C: [12, '5e et 6e années', 'c22', '分数的四则运算'], E: [11, 'Year 6', 'e1', 'fractions de dénominateurs différents'] }),
        n('fracfois', 'Multiplier des fractions', 'fracfois', { F: [14, '4e', 'f4e', 'les quatre opérations sur les rationnels'], L: [12, 'cycle 4', 'l11', 'multiplication des fractions'], C: [12, '5e et 6e années', 'c22', '分数的四则运算'] }),
        n('fracdiv', 'Diviser des fractions', 'fracdiv', { F: [14, '4e', 'f4e', 'les quatre opérations sur les rationnels'], C: [12, '5e et 6e années', 'c22', '分数的四则运算'] }),
        n('decimaux', 'Additions et soustractions à virgule', 'decimal decimalm', { F: [CM1, 'CM1', 'f3', 'poser des additions et des soustractions de décimaux'], L: [10, 'cycle 3', 'l11', 'additionner et soustraire des décimaux'], C: [10, '3e et 4e années', 'c22', '一位小数的加减'] }),
        n('foisdec', 'Décimaux multipliés ou divisés par 10', 'foisdec', {}),
        n('foisdec2', 'Multiplier un nombre à virgule', 'foisdec2', { F: [CM2, 'CM2', 'f3', 'un décimal par un nombre entier'], C: [12, '5e et 6e années', 'c22', '小数的四则运算'] }),
        n('priorite', 'L’ordre des opérations et les parenthèses', 'priorite parenth', { C: [12, '5e et 6e années', 'c22', '混合运算'] }),
        n('pourcent', 'Les pourcentages', 'pourcent pourcent2', { F: [12, '6e', 'f3', 'appliquer un pourcentage à un nombre'], L: [14, '6e du secondaire', 'ls', 'calculer des pourcentages'], C: [12, '5e et 6e années', 'c22', '理解百分数的意义 (le sens, pas le calcul)'], E: [11, 'Year 6', 'e1', 'calculer des pourcentages, par exemple 15 % de 360'] }),
        n('prop', 'La proportionnalité', 'prop', { F: [12, '6e', 'f6', 'résoudre un problème de proportionnalité'], L: [12, 'cycle 4', 'le', 'problème de proportionnalité'] }),
        n('proba1', 'Les probabilités simples', 'proba1', { F: [12, '6e', 'f6', 'probabilités dans des cas simples'], C: [15, '7e à 9e année', 'c22', '随机事件的概率'], E: [14, 'key stage 3', 'e1', 'expériences simples, probabilités de 0 à 1'] }),
        n('relatifs', 'Ajouter et enlever des nombres négatifs', 'negatif relplus relmoins', { F: [13, '5e', 'f5', 'additionner et soustraire des relatifs'], C: [15, '7e à 9e année', 'c22', '有理数的运算'] }),
        n('relfois', 'Multiplier et diviser des nombres négatifs', 'relfois', { F: [14, '4e', 'f4e', 'produits et quotients de relatifs'], C: [15, '7e à 9e année', 'c22', '有理数的运算'] }),
        n('carre', 'Les carrés et les cubes', 'carre', { F: [13, '5e', 'f5', 'carrés de 0 à 12, notation du carré et du cube'], E: [10, 'Year 5', 'e1', 'carrés, cubes, et leur notation'] }),
        n('puiss', 'Les puissances', 'puiss puissprod puissneg', { F: [14, '4e', 'f4e', 'puissances d’un nombre et de 10'] }),
        n('valeur', 'Remplacer une lettre par un nombre', 'valeur valeur2', { F: [13, '5e', 'f5', 'valeur d’une expression littérale'], C: [15, '7e à 9e année', 'c22', '代数式'], E: [14, 'key stage 3', 'e1', 'remplacer les lettres d’une expression par des nombres'] }),
        n('dev', 'Développer une expression', 'dev', { F: [13, '5e', 'f5', 'k(a + b) = ka + kb'] }),
        n('equations', 'Les équations du premier degré', 'eq1 eq2 eq3', { F: [14, '4e', 'f4e', 'résoudre une équation du premier degré'], L: [16, '4e du secondaire', 'ls', 'équations linéaires'], C: [15, '7e à 9e année', 'c22', '方程'], E: [14, 'key stage 3', 'e1', 'résoudre des équations'] }),
        n('racine', 'Les racines carrées', 'racine', { F: [14, '4e', 'f4e', 'carrés parfaits jusqu’à 144, racine carrée'], L: [14, '6e du secondaire', 'ls', 'opération inverse du carré'] }),
        n('pythagore', 'Le théorème de Pythagore', 'pyth pyth2', { F: [14, '4e', 'f4e', 'la racine carrée avec Pythagore'], E: [14, 'key stage 3', 'e1', 'le théorème dans les triangles rectangles'] }),
        n('evol', 'Augmenter ou baisser d’un pourcentage', 'evol', { F: [15, '3e', 'f3e', 'une hausse de 5 % multiplie par 1,05'], E: [14, 'key stage 3', 'e1', 'hausses, baisses et valeur de départ'] }),
        n('affine', 'Les fonctions affines', 'affine antec', { F: [15, '3e', 'f3e', 'image et antécédent'], L: [16, '4e du secondaire', 'ls', 'fonctions affines'], C: [15, '7e à 9e année', 'c22', '函数'] }),
        n('pente', 'Le coefficient d’une fonction affine', 'pente', { L: [16, '4e du secondaire', 'ls', 'fonctions affines'], E: [14, 'key stage 3', 'e1', 'pente et ordonnée à l’origine d’une droite'] }),
        n('x2a', 'Équations comme x² = 49', 'x2a', { F: [15, '3e', 'f3e', 'équations x² = a'], L: [16, '4e du secondaire', 'ls', 'équations a·xⁿ = b'] }),
        n('pnul', 'Équations « produit égal à zéro »', 'pnul', { F: [15, '3e', 'f3e', 'équations produits'] }),
        n('proba2', 'Probabilités à deux épreuves', 'proba2', { F: [15, '3e', 'f3e', 'une ou deux épreuves'], E: [16, 'key stage 4', 'e1', 'évènements combinés, arbres de probabilités'] }),
        n('ident', 'Le carré d’une somme', 'ident', { E: [14, 'key stage 3', 'e1', 'développer un produit de sommes'] }),
        n('second', 'Les équations du second degré', 'delta second', { F: [17, 'première, spécialité', 'fl', 'discriminant, racines'], E: [16, 'key stage 4', 'e1', 'équations du second degré'] }),
        n('suites', 'Les suites', 'suitear suitegeo somme', { F: [17, 'première, spécialité', 'fl', 'terme général, 1 + 2 + … + n'], C: [18, 'lycée', 'cl', '数列'] }),
        n('derivees', 'Les dérivées', 'nbder deriv3', { F: [17, 'première, spécialité', 'fl', 'dérivées de x² et de x³'], C: [18, 'lycée', 'cl', '一元函数导数及其应用'] })
      ] },
    { id: 'francais', nom: 'Français', mesure: true, choix: true, seul: 'F',      // réponses à choisir ; rien n'a été cherché pour le Luxembourg et la Chine : les trois pays n'apprennent pas la même langue au même moment
      notions: [
        n('fmots', 'Comprendre et ranger les mots', 'mots familles contraires', {}),
        n('fgenre', 'Un ou une, un ou plusieurs', 'genre nombre', {}),
        n('fsons', 'Entendre les syllabes, les rimes et les sons', 'syllo rimes premier', { F: [6, 'maternelle', 'fo', 'rimes, mots coupés en syllabes, premiers sons, en grande section'] }),
        n('flettres', 'Connaître les lettres et leur son', 'lettre voyelles consonnes', { F: [6, 'maternelle', 'fo', 'le nom, la forme et le son des lettres'] }),
        n('fcopie', 'Reconnaître et copier un mot', 'motpareil copie', {}),
        n('flire', 'Lire tous les sons', 'syllabe motsimple ouonoi anin chgnill eauai', { F: [CP, 'CP', 'ff', 'lire tous les sons, même les plus complexes'] }),
        n('fphrase', 'Lire et ordonner une phrase', 'phrase ordre', {}),
        n('fecrire', 'Écrire les mots simples et fréquents', 'ecrire frequents', {}),
        n('fponct', 'La majuscule et la ponctuation', 'ponctuation', {}),
        n('fmuettes', 'Les lettres muettes', 'muettes', { F: [CE1, 'CE1', 'fa1', 'lettres muettes à la fin des mots'] }),
        n('fvaleurs', 's ou ss, c ou ç, g ou gu', 'valeurs', { F: [CE1, 'CE1', 'fa1', 'valeur des lettres s, c et g selon la lettre voisine'] }),
        n('fpluriel', 'Le pluriel des noms', 'pluriel', { F: [CE1, 'CE1', 'fa1', 'pluriels en -s, et -al, -aux'] }),
        n('fgraphies', 'm devant m, b, p, et l’écriture d’un son', 'mbp graphies', {}),
        n('ffeminin', 'Le féminin', 'feminin', {}),
        n('ftemps', 'Passé, présent, futur', 'temps', {}),
        n('fverbe', 'Trouver le verbe et le sujet', 'verbe sujet', {}),
        n('finv', 'Les mots invariables', 'invariables', { F: [CE2, 'cycle 2', 'ff', 'mémoriser des mots invariables'] }),
        n('finf', 'L’infinitif', 'infinitif', { F: [CE2, 'CE2', 'fa2', 'reconnaître le verbe et donner son infinitif'] }),
        n('fnature', 'La nature des mots', 'nature', { F: [CE2, 'cycle 2', 'ff', 'déterminant, nom, adjectif, verbe, pronom personnel sujet'] }),
        n('faccord', 'Les accords', 'accord accordsv', { F: [CE2, 'cycle 2', 'ff', 'accords dans le groupe du nom, pluriel des verbes en -nt'] }),
        n('fpresent', 'Le présent', 'etreavoir present present3', { F: [CE2, 'CE2', 'fa2', 'être, avoir, verbes en -er et verbes irréguliers fréquents'] }),
        n('fpasse', 'Le futur, l’imparfait et le passé composé', 'futur imparfait pcompose', { F: [CE2, 'CE2', 'fa2', 'verbes en -er et verbes irréguliers fréquents'] }),
        n('fhomo', 'a ou à, et ou est, ou ou où', 'homo1 homo2', {}),
        n('fpronom', 'Les pronoms et les préfixes', 'pronom prefixe', {}),
        n('ferinf', 'Écrire -er ou -é', 'erinf', {}),
        n('fhomo3', 'c’est ou s’est, leur ou leurs', 'homo3', { F: [CM2, 'CM2', 'fa5', 'homophones, dont c’est et s’est'] }),
        n('fppetre', 'Le participe passé avec être', 'ppetre', { F: [CM2, 'CM2', 'fa5', 'accord du participe passé avec être'] }),
        n('fnature2', 'Adverbe, préposition, conjonction', 'nature2', {}),
        n('fpsimple', 'Le passé simple et le plus-que-parfait', 'psimple pqp', { F: [CM2, 'CM2', 'f3f', 'passé simple et plus-que-parfait, au CM1 et au CM2'] }),
        n('fcompl', 'Les compléments et l’attribut', 'complement attribut', { F: [CM2, 'CM2', 'f3f', 'COD, COI, attribut du sujet'] }),
        n('fimper', 'L’impératif', 'imperatif', { F: [12, '6e', 'f3f', 'impératif présent'] }),
        n('fcondit', 'Le conditionnel, le subjonctif et le passif', 'condit subj passif', { F: [13, '5e', 'fa5e', 'conditionnel et subjonctif présents, reconnaître le passif'] }),
        n('fppavoir', 'Le participe passé avec avoir', 'ppavoir', { F: [13, '5e', 'fa5e', 'cas simples'] }),
        n('fadverbes', 'Les adverbes en -ment', 'adverbes', {}),
        n('fphrasecx', 'Propositions juxtaposées, coordonnées, subordonnées', 'phrasecx', { F: [14, '4e', 'fa4e', 'les trois façons de relier des propositions'] }),
        n('fpprel', 'Le participe passé après « que »', 'pprelatif', { F: [15, '3e', 'fa3e', 'participe passé avec avoir, COD pronom relatif'] }),
        n('fsub', 'Les propositions subordonnées', 'subordonnees', {}),
        n('ffigures', 'Les figures de style et les rimes', 'figures figures2 schemarimes', {}),
        n('frelatifs', 'Les pronoms relatifs et la concordance des temps', 'relatifs discours', { F: [16, 'seconde', 'fs', 'relatives avec dont ou auquel, concordance des temps'] }),
        n('fconditp', 'Si j’avais su, je serais venu', 'conditp', {}),
        n('fcirconst', 'Cause, but, conséquence, concession', 'circonst', {}),
        n('ffin', 'quel que ou quelque, verbes pronominaux', 'quelque pppronom', {})
      ] },
    { id: 'langue', nom: 'Lecture et langues', mesure: false, notions: [
      g('sons', 'Lire les lettres et les sons', 'jeu-lettres jeu-lecture', { F: [CP, 'CP', 'ff', 'lire tous les sons, même les plus complexes'], L: [8, 'cycle 2', 'l26', 'langue d’alphabétisation au choix : allemand ou français'], E: [6, 'Year 1', 'e3', 'dire vite le son de plus de quarante phonèmes'] }),
      g('fluence', 'Lire un texte', 'ile-aux-mots academia jeu-histoires', { F: [CE1, 'CE1', 'ff', '90 mots par minute (30 en fin de CP)'], L: [8, 'cycle 2', 'l26', 'niveau A1.2 dans la langue d’alphabétisation'] }),
      g('raconter', 'Les façons de raconter, et la littérature', 'jeu-riviere jeu-recits jeu-histoires jeu-raconter jeu-mythes jeu-origines'),
      g('braille', 'Lire et écrire avec les doigts', 'jeu-braille'),
      g('ecrire', 'Écrire à la main', 'jeu-ecriture', { F: [CE1, 'CE1', 'ff', 'copier trois ou quatre phrases lisibles'] }),
      g('hanzi', 'Lire et tracer les caractères chinois', 'jeu-chinois jeu-lire-chinois', { C: [8, '1re et 2e années', 'cy', 'reconnaître 1 600 caractères, en écrire 800'] }),
      g('orthographe', 'Orthographe, grammaire et mots', 'jeu-orthographe jeu-grammaire jeu-moulin'),
      g('allemand', 'Allemand', 'jeu-allemand jeu-langues', { L: [8, 'cycle 2', 'l26', 'A1.1 en deuxième langue, si l’alphabétisation est en français'] }),
      g('langues', 'Luxembourgeois, anglais, chinois, espagnol et bonjour du monde', 'jeu-langues jeu-anglais jeu-espagnol jeu-poste', { E: [11, 'key stage 2', 'e5', 'une langue étrangère, aux key stages 2 et 3'] }) ] },
    { id: 'sciences', nom: 'Sciences et nature', mesure: false, notions: [
      g('matiere', 'La matière et les états de l’eau', 'jeu-matiere jeu-experiences jeu-meteo jeu-cristaux jeu-chimie jeu-saveurs', { F: [CE2, 'cycle 2', 'fm', 'reconnaître les trois états et les changements d’état de l’eau'], E: [9, 'Year 4', 'e2', '« States of matter », un chapitre de Year 4'] }),
      g('vivant', 'Les animaux et les plantes', 'jeu-ferme jeu-potager jeu-plante jeu-foret jeu-3d-abeilles jeu-3d-ocean jeu-microscope jeu-vivant jeu-gardiens', { F: [CE2, 'cycle 2', 'fm', 'le monde vivant, ses interactions, sa diversité, le respecter'], E: [6, 'Year 1', 'e2', 'reconnaître et nommer des plantes courantes, sauvages et de jardin'] }),
      g('circuits', 'Les circuits électriques', 'jeu-circuits', { F: [CE2, 'cycle 2', 'fm', 'réaliser des circuits simples, sans danger'], E: [9, 'Year 4', 'e2', 'construire un circuit simple et nommer ses parties'] }),
      g('objets', 'Les objets et les machines', 'jeu-engrenages jeu-ponts jeu-briques jeu-aeroport jeu-3d-chantier', { F: [12, 'cycle 3', 'fm', 'décrire un objet technique, ses fonctions, ses matériaux'] }),
      g('corps', 'Le corps et la santé', 'jeu-corps jeu-3d-corps jeu-sante jeu-frigo jeu-sommeil jeu-baignade'),
      g('terre', 'La Terre, l’espace et le passé lointain', 'jeu-zoom jeu-planetes jeu-3d-fusee jeu-terre jeu-3d-volcan jeu-3d-dinos', { E: [10, 'Year 5', 'e2', 'le mouvement des planètes et de la Lune, le jour et la nuit'] }),
      g('lumiere', 'La lumière, les couleurs et les idées de sciences', 'jeu-defi jeu-decouvertes jeu-lumiere jeu-couleurs jeu-pomme jeu-quantique cartes', { E: [8, 'Year 3', 'e2', 'voir, réfléchir la lumière, les ombres'] }),
      g('internet', 'Internet', 'jeu-internet') ] },
    { id: 'monde', nom: 'Le monde', mesure: false, notions: [
      g('temps', 'Le jour, l’heure et le calendrier', 'jeu-horloge jeu-calendrier calendriers-avent', { F: [CE2, 'cycle 2', 'fm', 'le jour et la nuit, lire l’heure et les dates'], E: [7, 'Year 2', 'e1', 'lire et écrire l’heure à cinq minutes près'] }),
      g('cartes', 'Se repérer sur un plan, une carte, un globe', 'jeu-tresor jeu-metro jeu-3d-globe jeu-ville jeu-france jeu-habiter', { F: [CE2, 'cycle 2', 'fm', 'situer un lieu sur une carte ou un globe'], E: [7, 'key stage 1', 'e4', 'se servir de cartes du monde, d’atlas et de globes'] }),
      g('histoire', 'Le passé des hommes', 'jeu-histoire jeu-frise jeu-3d-egypte jeu-3d-chateau jeu-3d-tour jeu-3d-parthenon jeu-3d-notredame jeu-3d-luxembourg jeu-mythes'),
      g('pays', 'Les pays et leurs habitudes', 'jeu-tour-du-monde jeu-pays jeu-habiter jeu-cuisine jeu-3d-safari jeu-olympiades jeu-karate jeu-sports jeu-sorties jeu-coulisses'),
      g('ensemble', 'Vivre ensemble', 'jeu-village jeu-emotions jeu-philo jeu-persuasion jeu-route jeu-maison jeu-metiers jeu-pompiers jeu-baignade jeu-sorties'),
      g('arts', 'Dessiner et regarder des œuvres', 'jeu-dessin jeu-artistes jeu-regards jeu-films jeu-scene jeu-grandes-oeuvres jeu-musee jeu-studio') ] },
    { id: 'musique', nom: 'Musique', mesure: false, notions: [
      g('ecouter', 'Écouter la musique et en parler', 'jeu-orchestre jeu-melodies jeu-spectacle', { F: [12, 'cycle 3', 'fm', 'dire et défendre son avis sur une musique'] }),
      g('rythme', 'Le rythme et les notes', 'jeu-rythmes jeu-ensemble jeu-solfege jeu-carnet-musique jeu-instruments jeu-son jeu-notes jeu-grandes-musiques partitions jeu-danse') ] }
  ];

  /* ---------- où en est l'enfant ----------
   * Seuls comptent les savoirs auxquels il a vraiment répondu, trois fois, ou deux fois de la même façon ; ce que calcul.js ou francais.js suppose d'après l'âge ne compte pas.
   * En français, on choisit parmi trois ou quatre réponses : on peut tomber juste par hasard. Un savoir est donc fragile dès 35 % d'erreurs,
   * et « à revoir » se compte sur ce qui a été demandé : au moins deux savoirs, et trois sur dix.
   * Pour un pays, à l'âge a : une notion attendue à a ans ou avant devrait être faite ; à a + 1, elle est en cours ; au-delà, c'est de l'avance.
   * Le jeu pose surtout des questions à la limite de ce que l'enfant sait : quelques savoirs récents qui ne tiennent pas (m < 0,5), c'est normal.
   * « à revoir » : au moins deux savoirs attendus deux ans plus tôt ne tiennent pas, ou au moins 12 % de tout ce qui est attendu à son âge (et jamais moins de deux).
   * « en avance » : au moins deux savoirs prévus deux ans plus tard ou davantage sont sus, et rien d'important n'est à revoir. */
  var REPONSES = 30, SAVOIRS_MIN = 4;
  // un savoir compte s'il a trois réponses, ou deux qui disent la même chose. Fragile : pas su, ou raté au moins deux fois sur cinq. Les réponses se tapent : deux justes de suite ne sont pas du hasard.
  function compte(x) { return !!x && x.vu && (x.justes + x.erreurs >= 3 || x.justes + x.erreurs === 2 && !(x.justes && x.erreurs)); }
  function fragile(x, k) { var t = x.justes + x.erreurs; return x.m < 0.5 || t >= 5 && x.erreurs / t >= (k ? 0.35 : 0.4); }
  // matiere : 'calcul' (par défaut) ou 'francais'
  function situer(bilan, age, matiere) {
    var M = MATIERES.filter(function (x) { return x.id === (matiere || 'calcul'); })[0], k1 = M.choix ? 1 : 0;
    var par = {}, total = 0, mesures = 0, r = { reponses: 0, manque: 0, pays: [] }; age = +age;
    bilan.forEach(function (x) { par[x.id] = x; if (x.vu) { total += x.justes + x.erreurs; if (compte(x)) mesures++; } });
    r.reponses = total; r.manque = Math.max(0, REPONSES - total); var assez = total >= REPONSES && mesures >= SAVOIRS_MIN;
    Object.keys(PAYS).forEach(function (p) {
      if (M.seul && M.seul !== p) return;
      var vus = 0, prevus = 0, anciens = 0, faibles = [], avance = [], v = { pays: p, nom: PAYS[p], verdict: 'inconnu', revoir: [], bientot: [], avance: [], compares: 0 };
      M.notions.forEach(function (no) {
        if (!no[p]) return; var a = no[p][0];
        no.savoirs.forEach(function (k) {
          if (a <= age) prevus++; var x = par[k]; if (!compte(x)) return; vus++;
          if (a <= age) { if (fragile(x, k1)) { faibles.push(k); if (a <= age - 2) anciens++; if (v.revoir.indexOf(no.nom) < 0) v.revoir.push(no.nom); } }
          else if (a === age + 1) { if (fragile(x, k1) && v.bientot.indexOf(no.nom) < 0) v.bientot.push(no.nom); }
          else if (x.m >= 0.8 && !fragile(x, k1)) { avance.push(k); if (v.avance.indexOf(no.nom) < 0) v.avance.push(no.nom); }
        });
      });
      v.compares = vus; if (M.choix && !prevus && assez) { v.verdict = avance.length >= 2 ? 'avance' : 'tot'; r.pays.push(v); return; }      // avant 6 ans, les programmes de français n'attendent rien : on ne compare pas
      if (assez && vus >= SAVOIRS_MIN) v.verdict = anciens >= 2 || faibles.length >= Math.max(2, M.choix ? vus * 0.3 : prevus * 0.12) ? 'revoir' : avance.length >= 2 ? 'avance' : 'repere';
      r.pays.push(v);
    });
    return r;
  }
  var MOTS = { revoir: 'à revoir', repere: 'dans les repères de son âge', avance: 'en avance', tot: 'trop tôt pour comparer', inconnu: 'pas encore assez de réponses pour le dire' };
  monde.Programmes = { PAYS: PAYS, SOURCES: SOURCES, MATIERES: MATIERES, MOTS: MOTS, REPONSES: REPONSES, situer: situer };
})(window);
