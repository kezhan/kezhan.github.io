/* Le carnet de questions : ce que chaque enfant se demande, et ce qu'il a trouvé. Tout reste sur l'appareil ; rien n'est envoyé.
 * Partie du joueur « questions-v1-journal » (« journal » : noter une question ne rapporte pas de points, la curiosité ne se note pas) : { l: [{ i, t texte, d dessin, j jeu, le date, r réponse, ou où trouvée, tr date }] }
 * Idées des parents « joueurs-idees » : [{ t, le }]. */
(function (g) {
  'use strict';
  var CLE = 'questions-v1-journal', IDEES = 'joueurs-idees', DICTEE = 'joueurs-dictee', MAX = 150, POINTS = 5000, J = g.Joueurs;
  var OU = { grand: 'avec un grand', livre: 'dans un livre', jeu: 'dans un jeu', yeux: 'en regardant bien', essai: 'en essayant' };
  /* un jeu qui en parle : débuts de mots, adresse, ce qu'on y trouve. Seulement ce qui s'y trouve vraiment. */
  var PISTES = [
    ['avion aile pilote aeroport decoll atterri', 'jeu-aeroport/pourquoi.html', 'Pourquoi un avion vole'], ['volcan lave magma', 'jeu-3d-volcan/', 'Le volcan'], ['dinosaure dino tyrannosaure fossile diplodocus tricerat', 'jeu-3d-dinos/chantier.html', 'Le grand chantier des fossiles'],
    ['arbitre triche tricher perdant gagnant medaille courage', 'jeu-olympiades/esprit.html', 'Histoires vraies de sport'], ['sport champion ballon foot patin judo equilibre balancoire levier elan pirouette', 'jeu-olympiades/physique.html', 'Le secret des champions'], ['onde frequence hertz vibration fourier', 'jeu-notions/#hertz', 'La carte des idées : le son'], ['reggae rock valse blues rythme tambour danse inde chine afrique gamelan', 'jeu-melodies/monde.html', 'Le tour du monde des musiques'], ['voix chanter chant chorale opera tenor soprano oreille bruit', 'jeu-melodies/voix.html', 'La voix et l’oreille'], ['piano musique note gamme son aigu grave violon flute guitare octave', 'jeu-melodies/notes.html', 'D’où viennent les notes'], ['planete lune soleil etoile saturne jupiter mars eclipse univers galaxie', 'jeu-planetes/', 'Les planètes'], ['fusee astronaute cosmonaute satellite', 'jeu-3d-fusee/', 'La fusée'], ['coeur sang os muscle cerveau ventre poumon digere squelette respire', 'jeu-corps/', 'Le corps'],
    ['moteur voiture camion essence diesel gazole vapeur locomotive piston', 'cartes/objets.html#vapeur', 'Comment un moteur fait tourner la roue'], ['pont poutre arche viaduc hauban', 'jeu-ponts/monde.html', 'Les ponts du monde'], ['nuage pluie pleut neige orage eclair tonnerre vent meteo', 'jeu-meteo/', 'La météo'], ['arc-en-ciel ombre lumiere miroir reflet', 'jeu-lumiere/', 'La lumière'], ['electri ampoule pile interrupteur', 'jeu-circuits/', 'Les circuits électriques'],
    ['lion girafe elephant zebre savane hippopotame empreinte trace jaguar', 'jeu-3d-safari/piste.html', 'La piste du ranger'], ['requin baleine poisson pieuvre dauphin meduse corail', 'jeu-3d-ocean/', 'Sous la mer'], ['abeille miel ruche', 'jeu-3d-abeilles/', 'Les abeilles'], ['graine plante legume potager', 'jeu-potager/', 'Le potager'],
    ['foret arbre ecureuil champignon', 'jeu-foret/', 'La forêt'], ['pyramide pharaon momie egypt', 'jeu-3d-egypte/', 'L’Égypte'], ['chateau chevalier donjon', 'jeu-3d-chateau/', 'Le château fort'], ['vache cochon poule tracteur ferme', 'jeu-ferme/', 'La ferme'],
    ['microbe cellule microscope', 'jeu-microscope/', 'Le microscope'], ['pompier incendie', 'jeu-pompiers/', 'Les pompiers'], ['heure horloge minute', 'jeu-horloge/', 'L’heure'], ['engrenage', 'jeu-engrenages/', 'Les engrenages'], ['force aimant gravite newton', 'jeu-notions/#force', 'La carte des idées : la force'],
    ['glacon fond gele bout vapeur glace', 'jeu-matiere/', 'La matière'], ['colere triste peur jaloux', 'jeu-emotions/', 'Les émotions'], ['panneau route feu-rouge', 'jeu-route/', 'La route'], ['internet', 'jeu-internet/', 'Internet'], ['argent monnaie euro', 'jeu-monnaie/', 'La monnaie'],
    ['karate judo capoeira lutte escrime surf marathon kabaddi', 'jeu-karate/', 'Le karaté et les sports du monde'], ['casse-noisette ballet opera', 'jeu-spectacle/', 'Le spectacle'], ['flocon', 'jeu-flocons/', 'Les flocons'], ['dechet recycl pollution', 'jeu-gardiens/', 'Les gardiens de la planète'], ['einstein relativite vitesse', 'jeu-notions/#force', 'La carte des idées : la force']
  ];
  function lire(k, d) { try { var v = JSON.parse(g.localStorage.getItem(k)); return v && typeof v === 'object' ? v : d; } catch (e) { return d; } }
  function ecrire(k, v) { try { g.localStorage.setItem(k, JSON.stringify(v)); return true; } catch (e) { return false; } }
  function court(t, n) { return String(t || '').replace(/\s+/g, ' ').trim().slice(0, n || 240); }
  function dessin(d) { if (!Array.isArray(d)) return []; var n = 0; return d.filter(function (t) { return Array.isArray(t) && t.length > 2 && t.every(function (x) { return typeof x === 'number' && isFinite(x); }) && (n += t.length) <= POINTS; }); }
  function propre(o) { var l = o && Array.isArray(o.l) ? o.l : []; return l.filter(function (q) { return q && typeof q === 'object' && q.i && (court(q.t) || dessin(q.d).length); }).map(function (q) { return { i: String(q.i), t: court(q.t), d: dessin(q.d), j: /^jeu-[\w-]+$/.test(q.j) ? q.j : '', le: +q.le || 0, r: court(q.r, 400), ou: OU[q.ou] ? q.ou : '', tr: +q.tr || 0 }; }); }
  function liste(id) { return propre(id && J ? J.partieDe(id, CLE) : lire(CLE, null)); }
  function garder(l) { return ecrire(CLE, { l: l.slice(0, MAX) }); }
  function poser(q) { var n = { i: Date.now().toString(36) + Math.floor(Math.random() * 1296).toString(36), t: court(q.t), d: dessin(q.d), j: q.j || '', le: Date.now() }; if (!n.t && !n.d.length) return null; return garder([n].concat(liste())) ? propre({ l: [n] })[0] : null; }
  function changer(i, f) { var l = liste(), k = l.findIndex(function (q) { return q.i === i; }); if (k < 0) return false; if (f(l[k]) === false) l.splice(k, 1); return garder(l); }
  function trouver(i, r, ou) { r = court(r, 400); if (!r && !OU[ou]) return false; return changer(i, function (q) { q.r = r; q.ou = ou; q.tr = Date.now(); }); }
  function remettre(q) { var l = liste(); if (l.some(function (x) { return x.i === q.i; })) return false; l.push(q); l.sort(function (a, b) { return b.le - a.le; }); return garder(l); }
  function simple(t) { return String(t).toLowerCase().replace(/œ/g, 'oe').normalize('NFD').replace(/[\u0300-\u036f]/g, ''); }
  /* les jeux du site qui parlent de la question : trois au plus */
  function pistes(t) { var m = simple(t).split(/[^a-z-]+/).concat(simple(t).split(/[^a-z]+/)).filter(function (x) { return x.length > 1; }), vu = {}; return PISTES.filter(function (p) { var ok = p[0].split(' ').some(function (d) { return m.some(function (x) { return d.length < 5 ? x === d || x === d + 's' || x === d + 'x' : x.indexOf(d) === 0; }); }); if (!ok || vu[p[1]]) return false; return (vu[p[1]] = 1); }).slice(0, 3).map(function (p) { return { a: p[1], n: p[2] }; }); }
  var COULEURS = ['#1d2340', '#d64532', '#2f8fd0', '#2f8f4a', '#f2a52b', '#8a5a35'];
  function svg(d) { return '<svg viewBox="0 0 400 300" role="img" aria-label="Le dessin de la question">' + dessin(d).map(function (t) { var s = ''; for (var i = 1; i + 1 < t.length; i += 2) s += (i === 1 ? 'M' : 'L') + (+t[i]) + ' ' + (+t[i + 1]); if (t.length < 5) s += 'l.1 0'; return '<path d="' + s + '" fill="none" stroke="' + (COULEURS[t[0]] || COULEURS[0]) + '" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"/>'; }).join('') + '</svg>'; }
  function idees() { var l = lire(IDEES, []); return (Array.isArray(l) ? l : []).filter(function (x) { return x && court(x.t, 600); }).map(function (x) { return { t: court(x.t, 600), le: +x.le || 0 }; }); }
  function idee(t) { t = court(t, 600); return !!t && ecrire(IDEES, [{ t: t, le: Date.now() }].concat(idees()).slice(0, 100)); }
  function oterIdee(k) { var l = idees(); l.splice(k, 1); return ecrire(IDEES, l); }
  /* tout en texte, à coller où l'on veut : ni prénom, ni âge, ni date */
  function texte(nomJeu) {
    var q = [], n = 0; (J ? J.liste() : []).forEach(function (j) { liste(j.id).forEach(function (x) { if (!x.t) { n++; return; } q.push('- ' + x.t + (x.j ? ' (' + nomJeu(x.j) + ')' : '') + (x.r ? '\n  Trouvé : ' + x.r : '')); }); });
    var i = idees().map(function (x) { return '- ' + x.t; }); return (q.length ? 'Questions d’enfants :\n' + q.join('\n') : '') + (n ? (q.length ? '\n' : '') + '(et ' + n + (n > 1 ? ' questions dessinées' : ' question dessinée') + ', à montrer sur l’appareil)' : '') + (i.length ? (q.length || n ? '\n\n' : '') + 'Idées pour les jeux :\n' + i.join('\n') : '');
  }
  g.Carnet = { CLE: CLE, OU: OU, COULEURS: COULEURS, PISTES: PISTES, POINTS: POINTS, liste: liste, poser: poser, trouver: trouver, oter: function (i) { return changer(i, function () { return false; }); }, remettre: remettre, pistes: pistes, svg: svg, idees: idees, idee: idee, oterIdee: oterIdee, texte: texte,
    dictee: function (v) { if (v === undefined) return lire(DICTEE, {}).oui === 1; return ecrire(DICTEE, { oui: v ? 1 : 0 }); } };
})(window);
