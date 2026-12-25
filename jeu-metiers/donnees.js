// La ville des métiers : les métiers, les habitants, les outils, les lieux et les missions des deux âges.
// Lu par le jeu et par verifier.js (node verifier.js). Donnees.tour(t) transforme un tour écrit court en un tour complet (consigne, réponses, aides).
(function (racine) {
  'use strict';

  /* Les métiers. f, m : le nom au féminin et au masculin ; les : « les … » pour les aides ; fait : ce que fait la personne (après « il » ou « elle »). */
  var METIERS = {
    boulanger: { f: 'boulangère', m: 'boulanger', les: 'les boulangères et les boulangers', fait: 'pétrit la pâte et cuit le pain', lieu: 'boulangerie' },
    pompier: { f: 'pompière', m: 'pompier', les: 'les pompières et les pompiers', fait: 'éteint les incendies et porte secours', lieu: 'caserne' },
    medecin: { f: 'médecin', m: 'médecin', les: 'les médecins', fait: 'soigne les personnes malades', lieu: 'cabinet' },
    macon: { f: 'maçonne', m: 'maçon', les: 'les maçonnes et les maçons', fait: 'construit les murs des maisons', lieu: 'chantier' },
    facteur: { f: 'factrice', m: 'facteur', les: 'les factrices et les facteurs', fait: 'distribue le courrier', lieu: 'poste' },
    agriculteur: { f: 'agricultrice', m: 'agriculteur', les: 'les agricultrices et les agriculteurs', fait: 'cultive les champs et élève des animaux', lieu: 'ferme' },
    mecanicien: { f: 'mécanicienne', m: 'mécanicien', les: 'les mécaniciennes et les mécaniciens', fait: 'répare les voitures', lieu: 'garage' },
    veterinaire: { f: 'vétérinaire', m: 'vétérinaire', les: 'les vétérinaires', fait: 'soigne les animaux', lieu: 'clinique' },
    electricien: { f: 'électricienne', m: 'électricien', les: 'les électriciennes et les électriciens', fait: 'installe et répare l’électricité' },
    cuisinier: { f: 'cuisinière', m: 'cuisinier', les: 'les cuisinières et les cuisiniers', fait: 'prépare les repas', lieu: 'restaurant' },
    pilote: { f: 'pilote', m: 'pilote', les: 'les pilotes', fait: 'pilote les avions', lieu: 'aeroport' },
    bibliothecaire: { f: 'bibliothécaire', m: 'bibliothécaire', les: 'les bibliothécaires', fait: 'prête des livres et aide à les choisir', lieu: 'bibliotheque' }
  };
  /* Les habitants : une femme et un homme par métier. */
  var N = '#1d1a22', B = '#4a2c17', R = '#c9772e', J = '#e8c25a', G = '#9aa0aa';
  var GENS = {
    boulanger: { f: { nom: 'Awa', peau: 'fonce', cheveux: N, coiffure: 'tresses' }, m: { nom: 'Louis', peau: 'clair', cheveux: B, coiffure: 'court' } },
    pompier: { f: { nom: 'Jade', peau: 'clair', cheveux: B, coiffure: 'queue' }, m: { nom: 'Karim', peau: 'mat', cheveux: N, coiffure: 'barbe' } },
    medecin: { f: { nom: 'Mei', peau: 'clair', cheveux: N, coiffure: 'chignon' }, m: { nom: 'Paul', peau: 'fonce', cheveux: N, coiffure: 'court' } },
    macon: { f: { nom: 'Inès', peau: 'mat', cheveux: B, coiffure: 'queue' }, m: { nom: 'Noé', peau: 'clair', cheveux: R, coiffure: 'barbe' } },
    facteur: { f: { nom: 'Lola', peau: 'clair', cheveux: J, coiffure: 'long' }, m: { nom: 'Hugo', peau: 'fonce', cheveux: N, coiffure: 'court' } },
    agriculteur: { f: { nom: 'Rose', peau: 'clair', cheveux: R, coiffure: 'tresses' }, m: { nom: 'Sami', peau: 'mat', cheveux: N, coiffure: 'barbe' } },
    mecanicien: { f: { nom: 'Zoé', peau: 'fonce', cheveux: N, coiffure: 'boucles' }, m: { nom: 'Tom', peau: 'clair', cheveux: J, coiffure: 'court' } },
    veterinaire: { f: { nom: 'Nina', peau: 'mat', cheveux: N, coiffure: 'long' }, m: { nom: 'Abel', peau: 'fonce', cheveux: N, coiffure: 'court' } },
    electricien: { f: { nom: 'Lina', peau: 'clair', cheveux: R, coiffure: 'queue' }, m: { nom: 'Omar', peau: 'mat', cheveux: B, coiffure: 'court' } },
    cuisinier: { f: { nom: 'Fatou', peau: 'fonce', cheveux: N, coiffure: 'chignon' }, m: { nom: 'Léo', peau: 'clair', cheveux: B, coiffure: 'court' } },
    pilote: { f: { nom: 'Alma', peau: 'mat', cheveux: B, coiffure: 'queue' }, m: { nom: 'Malo', peau: 'clair', cheveux: J, coiffure: 'court' } },
    bibliothecaire: { f: { nom: 'Anna', peau: 'clair', cheveux: G, coiffure: 'boucles' }, m: { nom: 'Yanis', peau: 'mat', cheveux: N, coiffure: 'court' } }
  };

  /* Les outils. un : avec l'article ; g : genre du mot ; sert : après « sert » ; pour : les métiers qui s'en servent. */
  var OUTILS = {
    pelle: { un: 'une pelle à four', g: 'f', sert: 'à glisser les pains dans le four très chaud, puis à les ressortir', pour: ['boulanger'] },
    banneton: { un: 'un banneton', g: 'm', sert: 'à laisser reposer la pâte à pain, dans un panier où elle lève avant la cuisson', pour: ['boulanger'] },
    lance: { un: 'une lance à incendie', g: 'f', sert: 'à diriger le jet d’eau vers le feu, au bout du tuyau', pour: ['pompier'] },
    stetho: { un: 'un stéthoscope', g: 'm', sert: 'à écouter le cœur et les poumons', pour: ['medecin', 'veterinaire'] },
    thermo: { un: 'un thermomètre', g: 'm', sert: 'à mesurer la température du corps', pour: ['medecin', 'veterinaire'] },
    otoscope: { un: 'un otoscope', g: 'm', sert: 'à regarder au fond des oreilles, grâce à une petite lampe et une loupe', pour: ['medecin', 'veterinaire'] },
    truelle: { un: 'une truelle', g: 'f', sert: 'à étaler le mortier entre les briques', pour: ['macon'] },
    niveau: { un: 'un niveau à bulle', g: 'm', sert: 'à vérifier que c’est bien horizontal : la bulle doit rester au milieu', pour: ['macon'] },
    filplomb: { un: 'un fil à plomb', g: 'm', sert: 'à vérifier qu’un mur est bien vertical, grâce à un poids pendu au bout d’un fil', pour: ['macon'] },
    sacoche: { un: 'une sacoche', g: 'f', sert: 'à porter les lettres pendant la tournée', pour: ['facteur'] },
    fourche: { un: 'une fourche', g: 'f', sert: 'à soulever le foin et la paille', pour: ['agriculteur'] },
    tracteur: { un: 'un tracteur', g: 'm', sert: 'à tirer les machines dans les champs', pour: ['agriculteur'] },
    cle: { un: 'une clé plate', g: 'f', sert: 'à serrer et desserrer les écrous', pour: ['mecanicien'] },
    cric: { un: 'un cric', g: 'm', sert: 'à soulever la voiture pour changer une roue', pour: ['mecanicien'] },
    tournevis: { un: 'un tournevis', g: 'm', sert: 'à visser et dévisser', pour: ['electricien', 'mecanicien'], pourTexte: 'les électriciennes, les mécaniciens et bien d’autres métiers' },
    collerette: { un: 'une collerette', g: 'f', sert: 'à empêcher un animal de lécher ou de gratter sa blessure', pour: ['veterinaire'] },
    pince: { un: 'une pince à dénuder', g: 'f', sert: 'à enlever la gaine en plastique qui entoure un fil électrique', pour: ['electricien'] },
    multimetre: { un: 'un multimètre', g: 'm', sert: 'à mesurer l’électricité, par exemple la tension d’une pile', pour: ['electricien'] },
    ampoule: { un: 'une ampoule', g: 'f', sert: 'à éclairer', pour: ['electricien'] },
    fouet: { un: 'un fouet', g: 'm', sert: 'à battre les œufs et à mélanger les sauces', pour: ['cuisinier'] },
    louche: { un: 'une louche', g: 'f', sert: 'à servir la soupe', pour: ['cuisinier'] },
    ecumoire: { un: 'une écumoire', g: 'f', sert: 'à sortir les aliments de l’eau ou de l’huile : le liquide passe par les trous', pour: ['cuisinier'] },
    casserole: { un: 'une casserole', g: 'f', sert: 'à faire cuire les aliments', pour: ['cuisinier'] },
    avion: { un: 'un avion', g: 'm', sert: 'à transporter des voyageurs très loin, par les airs', pour: ['pilote'] },
    casquemicro: { un: 'un casque-micro', g: 'm', sert: 'à parler avec la tour de contrôle', pour: ['pilote'] },
    livre: { un: 'un livre', g: 'm', sert: 'à lire des histoires et à apprendre', pour: ['bibliothecaire'] },
    chariot: { un: 'un chariot à livres', g: 'm', sert: 'à rapporter les livres jusqu’à leur étagère', pour: ['bibliothecaire'] }
  };
  /* Les lieux. le : avec l'article ; a : « travaille … ». */
  var LIEUX = {
    boulangerie: { le: 'la boulangerie', a: 'à la boulangerie', metier: 'boulanger' }, caserne: { le: 'la caserne des pompiers', a: 'à la caserne', metier: 'pompier' },
    cabinet: { le: 'le cabinet médical', a: 'au cabinet médical', metier: 'medecin' }, chantier: { le: 'le chantier', a: 'sur le chantier', metier: 'macon' },
    poste: { le: 'la poste', a: 'à la poste', metier: 'facteur' }, ferme: { le: 'la ferme', a: 'à la ferme', metier: 'agriculteur' },
    garage: { le: 'le garage', a: 'au garage', metier: 'mecanicien' }, clinique: { le: 'la clinique vétérinaire', a: 'à la clinique vétérinaire', metier: 'veterinaire' },
    restaurant: { le: 'le restaurant', a: 'au restaurant', metier: 'cuisinier' }, aeroport: { le: 'l’aéroport', a: 'à l’aéroport', metier: 'pilote' },
    bibliotheque: { le: 'la bibliothèque', a: 'à la bibliothèque', metier: 'bibliothecaire' }
  };
  /* Les habits. le : avec l'article ; role : ce que fait l'habit (après le nom) ; non : pourquoi il ne sert pas ici. */
  var HABITS = {
    casquefeu: { le: 'le casque', role: 'protège sa tête de la chaleur et de ce qui tombe' },
    vestefeu: { le: 'la veste de feu', role: 'est très épaisse : elle protège de la chaleur. Ses bandes renvoient la lumière : on voit Jade même dans le noir' },
    bottes: { le: 'les bottes', role: 'protègent ses pieds de l’eau et de ce qui brûle par terre' },
    gantsfeu: { le: 'les gants', role: 'protègent ses mains de la chaleur' },
    casquechantier: { le: 'le casque de chantier', role: 'protège sa tête si quelque chose tombe' },
    gilet: { le: 'le gilet orange', role: 'se voit de très loin : les conducteurs d’engins repèrent tout de suite celui qui le porte' },
    gantschantier: { le: 'les gants', role: 'protègent ses mains quand il porte les briques' },
    chaussures: { le: 'les chaussures de sécurité', role: 'ont un bout très dur : il protège ses orteils' },
    toque: { le: 'la toque', non: 'La toque, c’est pour la cuisine : elle retient les cheveux au-dessus des plats.' },
    paille: { le: 'le chapeau de paille', non: 'Le chapeau de paille protège du soleil dans les champs. Il ne protège pas des chocs.' },
    casquettepilote: { le: 'la casquette de pilote', non: 'Cette casquette, c’est celle des pilotes d’avion. Elle ne protège pas des chocs.' },
    sandales: { le: 'les sandales', non: 'Les sandales laissent les pieds à l’air : elles ne protègent pas du tout.' },
    echarpe: { le: 'l’écharpe', non: 'L’écharpe tient chaud en hiver, mais elle peut s’accrocher : on l’enlève pour travailler.' }
  };

  /* ───────────── petits outils de français ───────────── */
  function voyelle(mot) { return /^[aeiouyéèêàâîôûh]/i.test(mot); }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  // qui('macon:f') → tout ce qu'il faut pour parler d'Inès la maçonne
  function qui(spec) {
    var m = spec.split(':'), k = m[0], g = m[1], M = METIERS[k], P = GENS[k][g], n = M[g], v = voyelle(n);
    return { cle: k, genre: g, prenom: P.nom, nom: n, le: v ? 'l’' + n : (g === 'f' ? 'la ' : 'le ') + n, il: g === 'f' ? 'elle' : 'il', lui: g === 'f' ? 'Elle' : 'Lui', metier: M, art: 'p:' + k + ':' + g };
  }
  function ilOutil(o) { return o.g === 'f' ? 'Elle' : 'Il'; }
  function pourQui(o) { return o.pourTexte || o.pour.map(function (k) { return METIERS[k].les; }).join(', ').replace(/, ([^,]*)$/, ' et $1'); }
  function sansArticle(s) { return s.replace(/^(une?|les?|la|l’) ?/, ''); }
  function le(un) { var n = sansArticle(un); return voyelle(n) ? 'l’' + n : (/^une /.test(un) ? 'la ' : 'le ') + n; }

  /* ───────────── les tours : de l'écriture courte au tour complet ───────────── */
  // Tous les tours « choix » sortent sous la même forme : { type:'choix', consigne, scene, etiquette, options:[{ art, mot, bon, aide }], bravo }
  function tour(t) {
    var p, o, options;
    if (t.t === 'outil') {   // de quoi a-t-il besoin ?
      p = qui(t.qui); o = OUTILS[t.bon];
      options = [t.bon].concat(t.autres).map(function (k) {
        var x = OUTILS[k];
        return { cle: k, art: 'o:' + k, nom: sansArticle(x.un), dit: x.un, bon: k === t.bon, aide: 'Ça, c’est ' + x.un + '. ' + ilOutil(x) + ' sert ' + x.sert + '. C’est pour ' + pourQui(x) + '.' };
      });
      return { type: 'choix', consigne: p.prenom + ' est ' + p.nom + '. Que lui faut-il pour travailler ?', scene: p.art, etiquette: p.prenom + ', ' + p.nom, options: options,
        bravo: 'Oui ! ' + maj(o.un) + ' : ' + (o.g === 'f' ? 'elle' : 'il') + ' sert ' + o.sert + '.' };
    }
    if (t.t === 'lieu') {    // où travaille-t-il ?
      p = qui(t.qui); var bon = p.metier.lieu;
      options = [bon].concat(t.autres).map(function (k) {
        var x = LIEUX[k];
        return { cle: k, art: 'l:' + k, nom: x.le, bon: k === bon, aide: 'Ça, c’est ' + x.le + '. Ici travaillent ' + METIERS[x.metier].les + '.' };
      });
      return { type: 'choix', consigne: 'Où travaille ' + p.prenom + ', ' + p.le + ' ?', scene: p.art, etiquette: p.prenom + ', ' + p.nom, options: options,
        bravo: 'Oui ! ' + p.prenom + ' travaille ' + LIEUX[bon].a + '.' };
    }
    if (t.t === 'qui') {     // qui fait cela ? qui appeler ?
      options = [t.bon].concat(t.autres).map(function (s) {
        var x = qui(s);
        return { cle: s, art: x.art, nom: x.prenom + ', ' + x.nom, dit: x.le, bon: s === t.bon, aide: x.lui + ', c’est ' + x.prenom + ', ' + x.le + ' : ' + x.il + ' ' + x.metier.fait + '.' };
      });
      p = qui(t.bon);
      return { type: 'choix', consigne: t.indice, scene: t.scene, etiquette: t.etiquette || '', options: options,
        bravo: 'Oui ! ' + (t.bravo || 'C’est ' + p.prenom + ', ' + p.le + ' : ' + p.il + ' ' + p.metier.fait + '.') };
    }
    if (t.t === 'mot') {     // le dessin d'un outil, quatre noms à lire
      o = OUTILS[t.bon];
      options = [t.bon].concat(t.autres).map(function (k) {
        var x = OUTILS[k];
        return { cle: k, mot: x.un, bon: k === t.bon, aide: maj(x.un) + ', c’est autre chose : ' + (x.g === 'f' ? 'elle' : 'il') + ' sert ' + x.sert + '.' };
      });
      return { type: 'choix', mots: true, consigne: 'Comment s’appelle cet outil ?', scene: 'o:' + t.bon, etiquette: 'Un outil pour ' + pourQui(o), options: options,
        bravo: 'Oui, c’est ' + o.un + ' ! ' + ilOutil(o) + ' sert ' + o.sert + '.' };
    }
    if (t.t === 'vocab') {   // une définition, quatre outils nommés
      o = OUTILS[t.bon];
      options = [t.bon].concat(t.autres).map(function (k) {
        var x = OUTILS[k];
        return { cle: k, art: 'o:' + k, nom: x.un, legende: true, bon: k === t.bon, aide: maj(x.un) + ' sert ' + x.sert + '. Ce n’est pas ce que l’on cherche.' };
      });
      return { type: 'choix', consigne: 'Quel outil sert ' + o.sert.replace(/ ?:.*$/, '').replace(/,.*$/, '') + ' ?', scene: t.qui ? qui(t.qui).art : '', etiquette: t.qui ? qui(t.qui).prenom + ', ' + qui(t.qui).nom : '', options: options,
        bravo: 'Oui ! ' + maj(le(o.un)) + ' sert ' + o.sert + '.' };
    }
    if (t.t === 'qcm') return { type: 'choix', mots: !t.options[0].art, consigne: t.q, scene: t.scene || '', etiquette: t.etiquette || '', options: t.options.map(function (x, i) {
      return { cle: 'r' + i, mot: x.mot, art: x.art, nom: x.mot, legende: !!x.art, bon: !!x.bon, aide: x.aide || '' };
    }), bravo: 'Oui ! ' + t.bravo };
    if (t.t === 'habiller') {
      p = qui(t.qui);
      return { type: 'habiller', qui: p, consigne: t.consigne, pour: t.pour, items: t.bons.concat(t.autres).map(function (k) {
        var h = HABITS[k], bon = t.bons.indexOf(k) >= 0;
        return { cle: k, art: 'h:' + k, nom: h.le, bon: bon, partie: t.parties[k] || '', aide: bon ? maj(h.le) + ' ' + h.role + '.' : h.non };
      }), bravo: t.bravo };
    }
    if (t.t === 'ordre') return { type: 'ordre', consigne: t.consigne, etapes: t.etapes, bravo: t.bravo };
    if (t.t === 'calcul') { p = t.qui ? qui(t.qui) : null; return { type: 'calcul', qui: p, scene: t.scene || p.art, etiquette: t.etiquette || p.prenom + ', ' + p.nom, consigne: t.texte, calc: t.calc, rep: t.rep, aides: t.aides, bravo: t.bravo }; }
    if (t.t === 'tri') {     // chaque carte dans son bac : deux de chaque, puis deux au hasard
      var garde = [], reste = [];
      t.bacs.forEach(function (b) { var l = melange(t.cartes.filter(function (c) { return c.bac === b.id; })); garde = garde.concat(l.slice(0, 2)); reste = reste.concat(l.slice(2)); });
      return { type: 'tri', consigne: t.consigne, scene: t.cartes[0].art, bacs: t.bacs, cartes: melange(garde.concat(melange(reste).slice(0, 2))), bravo: t.bravo };
    }
    return null;
  }

  /* ───────────── d'une partie à l'autre, ce n'est pas tout à fait la même mission ─────────────
     Les savoirs restent les mêmes, l'habillage change : la femme ou l'homme du métier, les nombres des petits problèmes,
     l'ordre des tours (sauf les suites à ranger et les questions qui les suivent, qui gardent leur place). */
  function au(n) { return Math.floor(Math.random() * n); }
  function entre(a, b) { return a + au(b - a + 1); }
  function melange(l) { var a = l.slice(); for (var i = a.length - 1; i > 0; i--) { var j = au(i + 1), x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function unAutre(spec) { return spec.split(':')[0] + ':' + (au(2) ? 'f' : 'm'); }
  function variante(t) {
    var c = {}, k, g;
    for (k in t) c[k] = t[k];
    if (t.t === 'outil' || t.t === 'lieu' || t.t === 'vocab') c.qui = unAutre(t.qui);
    if (t.t === 'qui' && !t.bravo) { c.bon = unAutre(t.bon); c.autres = t.autres.map(unAutre); }
    if (t.gen) { g = t.gen(); for (k in g) c[k] = g[k]; }
    return c;
  }
  function partie(m) {
    var libres = [], places = [], tours = m.tours.slice();
    m.tours.forEach(function (t, i) { if (t.t !== 'ordre' && t.t !== 'qcm' && t.t !== 'tri') { libres.push(t); places.push(i); } });
    libres = melange(libres); places.forEach(function (i, k) { tours[i] = libres[k]; });
    return tours.map(variante);
  }
  var FOIS = ['', '', 'deux', 'trois', 'quatre', 'cinq', 'six'];
  function repete(x, n, sep) { var l = []; for (var i = 0; i < n; i++) l.push(x); return l.join(sep); }
  var GEN = {
    plaques: function () {
      var a = entre(2, 4), b = entre(4, 6), r = a * b;
      return { texte: 'Louis range ses croissants sur ' + a + ' plaques. Il y a ' + b + ' croissants par plaque. Combien de croissants en tout ?', calc: a + '*' + b, rep: r,
        aides: ['Il y a ' + a + ' plaques de ' + b + ' croissants : c’est ' + repete(b, a, ' + ') + '.', a === 2 ? 'Pars de ' + b + ' et avance encore de ' + b + '.' : b + ' + ' + b + ' = ' + 2 * b + '. Ajoute encore ' + b + (a === 4 ? ', deux fois.' : '.'),
          repete(b, a, ' + ') + ' = ' + r + ', ou ' + a + ' × ' + b + ' = ' + r + '. Tape ' + r + '.'], bravo: a + ' × ' + b + ' = ' + r + ' croissants.' };
    },
    lettres: function () {
      var n = entre(21, 28), u = n % 10, d = entre(u + 1, 9), r = n - d;
      return { texte: 'Lola a ' + n + ' lettres dans sa sacoche. Elle en a déjà distribué ' + d + '. Combien de lettres lui reste-t-il ?', calc: n + '-' + d, rep: r,
        aides: ['Les lettres distribuées ne sont plus dans la sacoche : on les enlève. C’est ' + n + ' − ' + d + '.', 'Enlève d’abord ' + u + ' : ' + n + ' − ' + u + ' = 20. Il reste encore ' + (d - u) + ' à enlever.',
          n + ' − ' + u + ' = 20, puis 20 − ' + (d - u) + ' = ' + r + '. Tape ' + r + '.'], bravo: n + ' − ' + d + ' = ' + r + ' lettres.' };
    },
    oeufs: function () {
      var m = entre(12, 18), c = 20 - m, s = entre(Math.max(c + 1, 5), 9), r = m + s;
      return { texte: 'Sami ramasse ' + m + ' œufs le matin et ' + s + ' œufs le soir. Combien d’œufs a-t-il ramassés dans la journée ?', calc: m + '+' + s, rep: r,
        aides: ['On réunit les œufs du matin et ceux du soir : c’est ' + m + ' + ' + s + '.', 'Ajoute d’abord ' + c + ' pour arriver à 20. Il reste encore ' + (s - c) + ' à ajouter.',
          m + ' + ' + c + ' = 20, puis 20 + ' + (s - c) + ' = ' + r + '. Tape ' + r + '.'], bravo: m + ' + ' + s + ' = ' + r + ' œufs.' };
    },
    etageres: function () {
      var a = entre(3, 6), r = a * 10, l = []; for (var i = 1; i <= a; i++) l.push(i * 10);
      return { texte: 'Anna range ' + a + ' étagères. Sur chaque étagère, elle pose 10 livres. Combien de livres range-t-elle ?', calc: a + '*10', rep: r,
        aides: [a + ' étagères de 10 livres : c’est ' + a + ' fois 10.', 'Compte de 10 en 10, ' + FOIS[a] + ' fois : 10, 20…', l.join(', ') + ' : ' + a + ' × 10 = ' + r + '. Tape ' + r + '.'], bravo: a + ' × 10 = ' + r + ' livres.' };
    }
  };

  /* ───────────── les étapes à remettre dans l'ordre ───────────── */
  var PAIN3 = { t: 'ordre', consigne: 'Du blé au pain : range les trois images dans l’ordre.', bravo: 'Le blé devient de la farine, et la farine devient du pain !', etapes: [
    { art: 'v:ble', mot: 'Le blé', car: 'Tout commence dans le champ : c’est là que pousse le blé.' },
    { art: 'v:farine', mot: 'La farine', car: 'On écrase les grains de blé : cela donne de la farine.' },
    { art: 'v:pain4', mot: 'Le pain', car: 'Avec la farine, on fait la pâte. Une fois cuite, c’est du pain.' }] };
  var PAIN = { t: 'ordre', consigne: 'Du blé au pain : remets les cinq étapes dans l’ordre.', bravo: 'Il faut une agricultrice, un moulin et un boulanger pour faire une baguette !', etapes: [
    { art: 'v:moisson', mot: 'La moisson : on récolte le blé', car: 'On commence au champ : la moissonneuse coupe le blé mûr et garde les grains.' },
    { art: 'v:moulin', mot: 'Au moulin, le grain devient farine', car: 'Les grains récoltés partent au moulin, qui les écrase pour en faire de la farine.' },
    { art: 'v:petrin', mot: 'On pétrit la pâte', car: 'Avec la farine, de l’eau, du sel et de la levure, on pétrit la pâte.' },
    { art: 'v:leve', mot: 'La pâte repose et gonfle', car: 'Une fois pétrie, la pâte doit reposer : la levure la fait gonfler.' },
    { art: 'v:four', mot: 'Le pain cuit au four', car: 'Quand la pâte a bien gonflé, on l’enfourne : la cuisson vient en dernier.' }] };
  var LETTRE = { t: 'ordre', consigne: 'Le voyage d’une lettre : remets les cinq étapes dans l’ordre.', bravo: 'Une lettre passe entre beaucoup de mains avant d’arriver !', etapes: [
    { art: 'v:poster', mot: 'On poste la lettre timbrée', car: 'Tout commence quand on glisse la lettre, avec son timbre, dans la boîte jaune de la rue.' },
    { art: 'v:collecte', mot: 'Le camion relève la boîte', car: 'La lettre attend dans la boîte jaune : un camion de la poste vient la chercher.' },
    { art: 'v:tri', mot: 'Au centre de tri', car: 'Le camion apporte les lettres au centre de tri : on les range selon leur adresse.' },
    { art: 'v:tournee', mot: 'La tournée du facteur', car: 'Une fois triées, les lettres partent en tournée avec la factrice ou le facteur.' },
    { art: 'v:boite', mot: 'Dans la boîte aux lettres', car: 'La tournée se termine devant la maison : la lettre tombe dans la boîte aux lettres.' }] };
  var MAISON = { t: 'ordre', consigne: 'Construire une maison : remets les six étapes dans l’ordre.', bravo: 'Une maison se construit de bas en haut, puis de l’extérieur vers l’intérieur.', etapes: [
    { art: 'v:plan', mot: 'L’architecte dessine les plans', car: 'Avant de creuser, il faut savoir quoi construire : on commence par les plans.' },
    { art: 'v:fondations', mot: 'On coule les fondations', car: 'Les fondations sont le socle en béton, dans le sol. Tout le reste repose dessus.' },
    { art: 'v:murs', mot: 'On monte les murs', car: 'Les murs se montent sur les fondations, brique après brique.' },
    { art: 'v:toit', mot: 'On pose la charpente et le toit', car: 'Le toit se pose sur les murs : il met la maison à l’abri de la pluie.' },
    { art: 'v:cables', mot: 'L’électricité et l’eau', car: 'Une fois la maison à l’abri, on passe les fils électriques et les tuyaux dans les murs.' },
    { art: 'v:peinture', mot: 'La peinture', car: 'La peinture vient tout à la fin, quand les fils et les tuyaux sont cachés.' }] };
  var CANTINE = { t: 'ordre', consigne: 'Qui travaille pour qui ? Range dans l’ordre, du champ jusqu’à l’assiette.', bravo: 'Chacun a besoin du travail de celui d’avant : c’est une chaîne.', etapes: [
    { art: 'p:agriculteur:m', mot: 'Sami récolte le blé', car: 'Sans blé, pas de farine : la chaîne commence chez l’agriculteur.' },
    { art: 'v:moulin', mot: 'Le moulin fait la farine', car: 'Le moulin attend le blé de Sami pour le transformer en farine.' },
    { art: 'p:boulanger:f', mot: 'Awa fait le pain', car: 'La boulangère a besoin de la farine du moulin pour faire son pain.' },
    { art: 'p:cuisinier:m', mot: 'Léo prépare les tartines', car: 'Le cuisinier arrive en dernier : il lui faut le pain de la boulangère.' }] };
  var INCENDIE = { t: 'ordre', consigne: 'Un incendie ! Qui intervient, et dans quel ordre ?', bravo: 'On appelle le 18 ou le 112, et chacun fait sa part.', etapes: [
    { art: 'v:tel', mot: 'Un voisin appelle le 18', car: 'Personne ne peut venir sans être prévenu : d’abord, on appelle le 18.' },
    { art: 'v:camion', mot: 'Les pompiers éteignent le feu', car: 'Dès l’appel, les pompiers partent : ils mettent les gens à l’abri et éteignent le feu.' },
    { art: 'p:medecin:f', mot: 'Mei soigne les blessés', car: 'Une fois les personnes sorties du danger, la médecin peut les soigner.' },
    { art: 'p:macon:m', mot: 'Noé répare la maison', car: 'Les réparations viennent en dernier, quand le feu est éteint et la maison refroidie.' }] };

  /* ───────────── les missions ───────────── */
  var QUATRE = [
    { id: 'outils1', titre: 'Les outils', lieu: 'boulangerie', tours: [
      { t: 'outil', qui: 'boulanger:f', bon: 'pelle', autres: ['lance', 'livre'] },
      { t: 'outil', qui: 'pompier:m', bon: 'lance', autres: ['fouet', 'truelle'] },
      { t: 'outil', qui: 'medecin:f', bon: 'stetho', autres: ['cle', 'fourche'] },
      { t: 'outil', qui: 'macon:m', bon: 'truelle', autres: ['stetho', 'avion'] }] },
    { id: 'lieux1', titre: 'Au travail !', lieu: 'poste', tours: [
      { t: 'lieu', qui: 'facteur:f', autres: ['ferme', 'garage'] },
      { t: 'lieu', qui: 'agriculteur:m', autres: ['bibliotheque', 'caserne'] },
      { t: 'lieu', qui: 'mecanicien:f', autres: ['boulangerie', 'poste'] },
      { t: 'lieu', qui: 'bibliothecaire:m', autres: ['chantier', 'ferme'] }] },
    { id: 'qui1', titre: 'Qui suis-je ?', lieu: 'bibliotheque', tours: [
      { t: 'qui', indice: 'Je fais cuire le pain dans mon four. Qui suis-je ?', scene: 'o:pain', bon: 'boulanger:m', autres: ['pilote:f', 'medecin:m'] },
      { t: 'qui', indice: 'J’éteins le feu avec ma lance. Qui suis-je ?', scene: 'v:feu', bon: 'pompier:f', autres: ['cuisinier:m', 'facteur:f'] },
      { t: 'qui', indice: 'Je soigne les animaux malades. Qui suis-je ?', scene: 'v:chat', bon: 'veterinaire:m', autres: ['macon:f', 'bibliothecaire:f'] },
      { t: 'qui', indice: 'Je pilote les avions dans le ciel. Qui suis-je ?', scene: 'o:avion', bon: 'pilote:f', autres: ['agriculteur:f', 'mecanicien:m'] }] },
    { id: 'pompiere', titre: 'Habille la pompière', lieu: 'caserne', tours: [
      { t: 'habiller', qui: 'pompier:f', consigne: 'Jade part éteindre un feu. Donne-lui ses habits de pompière !', pour: 'aller au feu',
        bons: ['casquefeu', 'vestefeu', 'bottes', 'gantsfeu'], autres: ['toque', 'sandales', 'paille'], parties: { casquefeu: 'chapeau', vestefeu: 'haut', bottes: 'pieds', gantsfeu: 'gants' },
        bravo: 'Jade est prête ! Casque, veste, gants et bottes : tout son corps est protégé.' }] },
    { id: 'outils2', titre: 'Encore des outils', lieu: 'garage', tours: [
      { t: 'outil', qui: 'cuisinier:m', bon: 'fouet', autres: ['cle', 'lance', 'sacoche'] },
      { t: 'outil', qui: 'agriculteur:f', bon: 'tracteur', autres: ['avion', 'casserole', 'stetho'] },
      { t: 'outil', qui: 'mecanicien:m', bon: 'cle', autres: ['louche', 'livre', 'fourche'] },
      { t: 'outil', qui: 'facteur:m', bon: 'sacoche', autres: ['truelle', 'fouet', 'ampoule'] },
      { t: 'outil', qui: 'electricien:f', bon: 'tournevis', autres: ['fourche', 'louche', 'livre'] }] },
    { id: 'secours', titre: 'Qui appeler ?', lieu: 'clinique', tours: [
      { t: 'qui', indice: 'Au feu ! La maison brûle. Qui appeler ?', scene: 'v:feu', bon: 'pompier:m', autres: ['boulanger:f', 'bibliothecaire:m'], bravo: 'On appelle les pompiers : on fait le 18. Karim arrive vite pour éteindre le feu.' },
      { t: 'qui', indice: 'Le chat est malade. Qui peut le soigner ?', scene: 'v:chat', bon: 'veterinaire:f', autres: ['mecanicien:f', 'pilote:m'], bravo: 'Nina est vétérinaire : elle soigne les animaux.' },
      { t: 'qui', indice: 'La voiture est en panne. Qui peut la réparer ?', scene: 'v:panne', bon: 'mecanicien:f', autres: ['medecin:m', 'cuisinier:f'], bravo: 'Zoé est mécanicienne : elle répare les voitures.' },
      { t: 'qui', indice: 'Plus de lumière dans la maison ! Qui peut réparer ?', scene: 'v:noir', bon: 'electricien:m', autres: ['agriculteur:f', 'facteur:m'], bravo: 'Omar est électricien : il répare l’électricité.' },
      { t: 'qui', indice: 'Léa a de la fièvre. Qui peut la soigner ?', scene: 'v:malade', bon: 'medecin:f', autres: ['macon:f', 'electricien:f'], bravo: 'Mei est médecin : elle soigne les personnes malades.' }] },
    { id: 'macon', titre: 'Habille le maçon', lieu: 'chantier', tours: [
      { t: 'habiller', qui: 'macon:m', consigne: 'Noé va sur le chantier. Donne-lui ce qui le protège !', pour: 'travailler sur un chantier',
        bons: ['casquechantier', 'gilet', 'gantschantier', 'chaussures'], autres: ['casquettepilote', 'sandales', 'echarpe'], parties: { casquechantier: 'chapeau', gilet: 'haut', chaussures: 'pieds', gantschantier: 'gants' },
        bravo: 'Noé est prêt ! Sur un chantier, on se protège de la tête aux pieds.' }] },
    { id: 'tour4', titre: 'Le grand tour', lieu: 'restaurant', tours: [
      PAIN3,
      { t: 'lieu', qui: 'cuisinier:f', autres: ['garage', 'poste', 'clinique'] },
      { t: 'outil', qui: 'bibliothecaire:f', bon: 'livre', autres: ['cle', 'lance', 'fourche'] },
      { t: 'lieu', qui: 'pilote:m', autres: ['ferme', 'boulangerie', 'bibliotheque'] },
      { t: 'qui', indice: 'J’apporte les lettres dans les boîtes aux lettres. Qui suis-je ?', scene: 'v:boite', bon: 'facteur:m', autres: ['boulanger:m', 'veterinaire:m', 'electricien:m'] },
      { t: 'lieu', qui: 'veterinaire:f', autres: ['restaurant', 'chantier', 'aeroport'] }] }
  ];

  var SEPT = [
    { id: 'mots1', titre: 'Le bon mot', lieu: 'bibliotheque', tours: [
      { t: 'mot', bon: 'truelle', autres: ['fourche', 'louche', 'pelle'] },
      { t: 'mot', bon: 'stetho', autres: ['thermo', 'casquemicro', 'multimetre'] },
      { t: 'mot', bon: 'fouet', autres: ['fourche', 'louche', 'ecumoire'] },
      { t: 'mot', bon: 'lance', autres: ['pince', 'cle', 'pelle'] },
      { t: 'mot', bon: 'cle', autres: ['tournevis', 'cric', 'pince'] }] },
    { id: 'pain', titre: 'Du blé au pain', lieu: 'boulangerie', tours: [
      PAIN,
      { t: 'qcm', q: 'Qu’est-ce qui fait gonfler la pâte à pain ?', scene: 'v:leve', bravo: 'La levure est vivante : elle fabrique de petites bulles de gaz qui font gonfler la pâte.', options: [
        { mot: 'la levure', bon: true }, { mot: 'le sel', aide: 'Le sel donne du goût au pain, mais il ne le fait pas gonfler.' },
        { mot: 'la farine', aide: 'La farine est le grain de blé écrasé. Toute seule avec de l’eau, elle donne une pâte plate.' }, { mot: 'le four', aide: 'Le four cuit le pain. La pâte doit avoir gonflé avant d’y entrer.' }] },
      { t: 'qcm', q: 'Où le grain de blé est-il écrasé pour devenir de la farine ?', scene: 'v:farine', bravo: 'Au moulin ! La personne qui y travaille s’appelle la meunière ou le meunier.', options: [
        { mot: 'au moulin', bon: true }, { mot: 'à la boulangerie', aide: 'À la boulangerie, la farine arrive déjà prête, dans des sacs.' },
        { mot: 'dans le champ', aide: 'Dans le champ, on récolte les grains. On ne les écrase pas encore.' }, { mot: 'dans le four', aide: 'Le four sert à cuire le pain, tout à la fin.' }] }] },
    { id: 'calcul1', titre: 'Les comptes du jour', lieu: 'ferme', tours: [
      { t: 'calcul', gen: GEN.plaques, qui: 'boulanger:m', texte: 'Louis range ses croissants sur 3 plaques. Il y a 6 croissants par plaque. Combien de croissants en tout ?', calc: '3*6', rep: 18,
        aides: ['Il y a 3 plaques de 6 croissants : c’est 6 + 6 + 6.', '6 + 6 = 12. Ajoute encore 6.', '6 + 6 + 6 = 18, ou 3 × 6 = 18. Tape 18.'], bravo: '3 × 6 = 18 croissants.' },
      { t: 'calcul', gen: GEN.lettres, qui: 'facteur:f', texte: 'Lola a 24 lettres dans sa sacoche. Elle en a déjà distribué 9. Combien de lettres lui reste-t-il ?', calc: '24-9', rep: 15,
        aides: ['Les lettres distribuées ne sont plus dans la sacoche : on les enlève. C’est 24 − 9.', 'Enlève d’abord 4 : 24 − 4 = 20. Il reste encore 5 à enlever.', '24 − 4 = 20, puis 20 − 5 = 15. Tape 15.'], bravo: '24 − 9 = 15 lettres.' },
      { t: 'calcul', gen: GEN.oeufs, qui: 'agriculteur:m', texte: 'Sami ramasse 12 œufs le matin et 9 œufs le soir. Combien d’œufs a-t-il ramassés dans la journée ?', calc: '12+9', rep: 21,
        aides: ['On réunit les œufs du matin et ceux du soir : c’est 12 + 9.', 'Ajoute d’abord 8 pour arriver à 20. Il reste encore 1 à ajouter.', '12 + 8 = 20, puis 20 + 1 = 21. Tape 21.'], bravo: '12 + 9 = 21 œufs.' },
      { t: 'calcul', gen: GEN.etageres, qui: 'bibliothecaire:f', texte: 'Anna range 5 étagères. Sur chaque étagère, elle pose 10 livres. Combien de livres range-t-elle ?', calc: '5*10', rep: 50,
        aides: ['5 étagères de 10 livres : c’est 5 fois 10.', 'Compte de 10 en 10, cinq fois : 10, 20, 30…', '10, 20, 30, 40, 50 : 5 × 10 = 50. Tape 50.'], bravo: '5 × 10 = 50 livres.' }] },
    { id: 'lettre', titre: 'Le voyage d’une lettre', lieu: 'poste', tours: [
      LETTRE,
      { t: 'qcm', q: 'À quoi sert le timbre collé sur l’enveloppe ?', scene: 'o:lettre', bravo: 'Acheter un timbre, c’est payer le voyage de la lettre.', options: [
        { mot: 'à payer le transport de la lettre', bon: true }, { mot: 'à fermer l’enveloppe', aide: 'L’enveloppe se ferme avec son rabat collant. Le timbre est collé de l’autre côté, à côté de l’adresse.' },
        { mot: 'à dire où va la lettre', aide: 'C’est l’adresse écrite sur l’enveloppe qui dit où va la lettre.' }, { mot: 'à décorer', aide: 'Les timbres sont souvent jolis, mais ce n’est pas leur rôle : sans timbre, la lettre ne voyage pas.' }] },
      { t: 'qcm', q: 'Au centre de tri, comment range-t-on les lettres ?', scene: 'v:tri', bravo: 'On les trie selon leur adresse, pour que chacune parte vers la bonne ville.', options: [
        { mot: 'selon leur adresse', bon: true }, { mot: 'selon leur couleur', aide: 'La couleur de l’enveloppe ne dit pas où elle doit aller.' },
        { mot: 'de la plus petite à la plus grande', aide: 'La taille ne dit pas où la lettre doit aller. Que lit-on sur l’enveloppe ?' }, { mot: 'selon le nom de celui qui l’a écrite', aide: 'Ce qui compte, c’est où la lettre va, pas d’où elle vient.' }] }] },
    { id: 'depend1', titre: 'Qui a besoin de qui ?', lieu: 'garage', tours: [
      { t: 'qui', indice: 'Le four électrique de la boulangère ne s’allume plus. De qui a-t-elle besoin ?', scene: 'p:boulanger:f', etiquette: 'Awa, boulangère', bon: 'electricien:f', autres: ['mecanicien:m', 'macon:f', 'veterinaire:m'], bravo: 'Lina est électricienne : sans elle, pas de four, donc pas de pain.' },
      { t: 'qui', indice: 'La camionnette du facteur ne démarre plus. De qui a-t-il besoin ?', scene: 'p:facteur:m', etiquette: 'Hugo, facteur', bon: 'mecanicien:m', autres: ['electricien:m', 'pilote:f', 'medecin:m'], bravo: 'Tom est mécanicien : il répare la camionnette, et le courrier repart.' },
      { t: 'qui', indice: 'La vache de l’agricultrice est malade. De qui a-t-elle besoin ?', scene: 'p:agriculteur:f', etiquette: 'Rose, agricultrice', bon: 'veterinaire:m', autres: ['medecin:f', 'boulanger:m', 'pompier:f'], bravo: 'Abel est vétérinaire. Le médecin soigne les personnes, le vétérinaire soigne les animaux.' },
      { t: 'qui', indice: 'Le pompier s’est brûlé la main. De qui a-t-il besoin ?', scene: 'p:pompier:m', etiquette: 'Karim, pompier', bon: 'medecin:m', autres: ['veterinaire:f', 'cuisinier:f', 'bibliothecaire:m'], bravo: 'Paul est médecin : il soigne Karim, qui pourra repartir aider les autres.' },
      { t: 'qui', indice: 'La cuisinière n’a plus de légumes pour sa soupe. De qui a-t-elle besoin ?', scene: 'p:cuisinier:f', etiquette: 'Fatou, cuisinière', bon: 'agriculteur:f', autres: ['facteur:f', 'macon:m', 'pilote:m'], bravo: 'Rose est agricultrice : elle fait pousser les légumes que Fatou cuisine.' }] },
    { id: 'mots2', titre: 'Le mot exact', lieu: 'cabinet', tours: [
      { t: 'vocab', qui: 'macon:f', bon: 'filplomb', autres: ['pince', 'truelle', 'tournevis'] },
      { t: 'vocab', qui: 'macon:m', bon: 'niveau', autres: ['filplomb', 'multimetre', 'thermo'] },
      { t: 'vocab', qui: 'electricien:m', bon: 'pince', autres: ['cle', 'tournevis', 'multimetre'] },
      { t: 'vocab', qui: 'boulanger:f', bon: 'banneton', autres: ['casserole', 'pelle', 'collerette'] },
      { t: 'vocab', qui: 'medecin:m', bon: 'otoscope', autres: ['stetho', 'thermo', 'multimetre'] },
      { t: 'vocab', qui: 'mecanicien:m', bon: 'cric', autres: ['cle', 'niveau', 'chariot'] }] },
    { id: 'maison', titre: 'Construire une maison', lieu: 'chantier', tours: [
      MAISON,
      { t: 'qcm', q: 'Qui pose les tuiles sur le toit ?', scene: 'v:toit', bravo: 'La couvreuse, ou le couvreur, couvre la maison : c’est de là que vient son nom.', options: [
        { mot: 'la couvreuse', bon: true }, { mot: 'la maçonne', aide: 'La maçonne monte les murs. Le toit, c’est un autre métier.' },
        { mot: 'l’électricienne', aide: 'L’électricienne installe les fils, les prises et les lampes.' }, { mot: 'l’architecte', aide: 'L’architecte dessine les plans, mais ne monte pas sur le toit pour poser les tuiles.' }] },
      { t: 'qcm', q: 'Pourquoi pose-t-on le toit avant de peindre l’intérieur ?', scene: 'v:peinture', bravo: 'Sans toit, la pluie abîmerait la peinture, les fils et tout l’intérieur.', options: [
        { mot: 'pour que la pluie n’abîme pas l’intérieur', bon: true }, { mot: 'parce que le toit est plus lourd', aide: 'Le poids ne change rien à l’ordre. Pense à ce qui arrive quand il pleut dans une maison sans toit.' },
        { mot: 'parce que la peinture sèche plus vite dehors', aide: 'On peint justement à l’abri. Que se passerait-il s’il pleuvait sur des murs fraîchement peints ?' }, { mot: 'pour que la maison soit plus haute', aide: 'La hauteur est décidée sur les plans, dès le début.' }] }] },
    { id: 'calcul2', titre: 'Les grands calculs', lieu: 'aeroport', tours: [
      { t: 'calcul', qui: 'macon:f', texte: 'Inès doit monter un mur de 5 rangées de 8 briques. Elle a déjà posé 10 briques. Combien lui en reste-t-il à poser ?', calc: '5*8-10', rep: 30,
        aides: ['Deux étapes : d’abord le nombre de briques du mur entier, ensuite on enlève celles déjà posées.', 'Le mur entier : 5 × 8 = 40 briques. Enlève les 10 déjà posées.', '5 × 8 = 40, puis 40 − 10 = 30. Tape 30.'], bravo: '5 × 8 = 40, et 40 − 10 = 30 briques.' },
      { t: 'calcul', qui: 'mecanicien:m', texte: 'Tom change toutes les roues de 3 voitures et de 2 motos. Une voiture a 4 roues, une moto en a 2. Combien de roues change-t-il ?', calc: '3*4+2*2', rep: 16,
        aides: ['Compte d’abord les roues des voitures, puis celles des motos, et additionne.', 'Voitures : 3 × 4 = 12 roues. Motos : 2 × 2 = 4 roues.', '12 + 4 = 16. Tape 16.'], bravo: '12 roues de voiture + 4 roues de moto = 16 roues.' },
      { t: 'calcul', qui: 'cuisinier:f', texte: 'La recette de Fatou demande 3 œufs pour 4 personnes. Ce soir, elle cuisine pour 8 personnes. Combien d’œufs lui faut-il ?', calc: '3*(8/4)', rep: 6,
        aides: ['8 personnes, c’est deux fois 4 personnes. Il faut donc faire la recette deux fois.', 'Deux fois la recette, c’est deux fois plus d’œufs : 3 + 3.', '3 + 3 = 6, ou 2 × 3 = 6. Tape 6.'], bravo: 'Deux fois plus de personnes, deux fois plus d’œufs : 6.' },
      { t: 'calcul', qui: 'veterinaire:f', texte: 'Le matin, Nina soigne 7 animaux. L’après-midi, elle en soigne le double. Combien d’animaux soigne-t-elle dans la journée ?', calc: '7+2*7', rep: 21,
        aides: ['Le double de 7, c’est 7 + 7. Trouve d’abord combien d’animaux elle soigne l’après-midi.', 'L’après-midi : 7 + 7 = 14 animaux. Ajoute ceux du matin.', '14 + 7 = 21. Tape 21.'], bravo: '7 le matin + 14 l’après-midi = 21 animaux.' },
      { t: 'calcul', qui: 'pilote:m', texte: 'L’avion de Malo décolle à 8 heures. Le vol dure 2 heures, puis il attend 1 heure et repart pour 2 heures de vol. À quelle heure arrive-t-il ?', calc: '8+2+1+2', rep: 13,
        aides: ['Ajoute les durées l’une après l’autre à l’heure de départ.', '8 + 2 = 10 heures à la première arrivée. Après 1 heure d’attente, il est 11 heures.', '11 + 2 = 13. Il arrive à 13 heures, c’est-à-dire 1 heure de l’après-midi. Tape 13.'], bravo: '8 + 2 + 1 + 2 = 13 : il arrive à 13 heures.' }] },
    { id: 'depend2', titre: 'La grande chaîne', lieu: 'restaurant', tours: [
      CANTINE,
      { t: 'qui', indice: 'Le tracteur de l’agriculteur est en panne en pleine moisson. De qui a-t-il besoin ?', scene: 'o:tracteur', etiquette: 'Le tracteur de Sami', bon: 'mecanicien:f', autres: ['electricien:f', 'facteur:m', 'boulanger:m'], bravo: 'Zoé répare le tracteur. Sans elle, pas de moisson, pas de farine, pas de pain !' },
      INCENDIE,
      { t: 'qui', indice: 'La bibliothécaire a commandé des livres dans une autre ville. Qui lui apporte le colis ?', scene: 'v:colis', etiquette: 'Le colis de livres', bon: 'facteur:f', autres: ['pilote:f', 'cuisinier:m', 'pompier:f'], bravo: 'Lola, la factrice, apporte aussi les colis. Les enfants de la ville auront de nouveaux livres.' }] },
    { id: 'defi7', titre: 'Le grand défi', lieu: 'caserne', tours: [
      { t: 'mot', bon: 'ecumoire', autres: ['louche', 'fouet', 'truelle'] },
      { t: 'vocab', qui: 'electricien:f', bon: 'multimetre', autres: ['thermo', 'niveau', 'pince'] },
      { t: 'calcul', qui: 'electricien:m', texte: 'Omar installe 3 ampoules dans chacune des 4 pièces d’une maison, et 2 ampoules dans le jardin. Combien d’ampoules installe-t-il ?', calc: '4*3+2', rep: 14,
        aides: ['Compte d’abord les ampoules des 4 pièces, puis ajoute celles du jardin.', 'Dans les pièces : 4 × 3 = 12 ampoules. Ajoute les 2 du jardin.', '12 + 2 = 14. Tape 14.'], bravo: '4 × 3 = 12, et 12 + 2 = 14 ampoules.' },
      { t: 'mot', bon: 'collerette', autres: ['banneton', 'casquemicro', 'otoscope'] },
      { t: 'qcm', q: 'Quel numéro appelle-t-on pour prévenir les pompiers ?', scene: 'v:camion', bravo: 'Le 18 appelle les pompiers. Le 112 marche aussi, partout en Europe.', options: [
        { mot: 'le 18', bon: true }, { mot: 'le 8', aide: 'Il manque un chiffre : le numéro des pompiers en a deux.' }, { mot: 'le 81', aide: 'Les bons chiffres, mais pas dans le bon ordre.' }, { mot: 'le 180', aide: 'Il y a un chiffre en trop : le numéro des pompiers n’en a que deux.' }] },
      { t: 'calcul', qui: 'facteur:m', texte: 'Hugo distribue le courrier dans 3 rues. Chaque rue a 12 boîtes aux lettres. Il en a déjà rempli 20. Combien de boîtes lui reste-t-il à remplir ?', calc: '3*12-20', rep: 16,
        aides: ['Deux étapes : d’abord le nombre de boîtes en tout, ensuite on enlève celles déjà remplies.', 'En tout : 12 + 12 + 12 = 36 boîtes. Enlève les 20 déjà remplies.', '36 − 20 = 16. Tape 16.'], bravo: '3 × 12 = 36, et 36 − 20 = 16 boîtes.' }] }
  ];

  // les habitants qu'on croise dans la ville et à l'accueil
  var PASSANTS = [['boulanger', 'f', 130, 656], ['pompier', 'm', 440, 656], ['macon', 'f', 700, 656], ['veterinaire', 'm', 1000, 656], ['facteur', 'f', 600, 262, 0.34], ['bibliothecaire', 'm', 404, 262, 0.34], ['pilote', 'f', 968, 262, 0.34]];
  var HEROS = [['pompier', 'f'], ['boulanger', 'm'], ['macon', 'f'], ['facteur', 'm']];

  var api = { METIERS: METIERS, GENS: GENS, OUTILS: OUTILS, LIEUX: LIEUX, HABITS: HABITS, 4: QUATRE, 7: SEPT, tour: tour, qui: qui, variante: variante, partie: partie, PASSANTS: PASSANTS, HEROS: HEROS };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Donnees = api;
})(this);
