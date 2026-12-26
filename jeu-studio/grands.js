// Le studio de dessin animé, la série difficile (9) : cadences et durées, feuille d'exposition, élan et freinage,
// trajectoires, caméra, raccords, montage, ligne de temps. Mêmes règles et mêmes sortes de défis que donnees.js,
// plus une : « place » (d.sens, d.max, d.bon, d.libres, d.depart) : poser le mobile au bon carreau sur chaque image.
// Se charge après donnees.js, dans la page comme dans node.
(function (racine) {
  'use strict';
  var F = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Studio;
  var G = F.GEN, O = F.OUTILS, suite = O.suite, choix = O.choix, marque = O.marque, qcm = O.qcm, imgs = O.imgs, pris = O.pris, derange = O.derange, melange = F.melange, cles = F.cles;

  F.ACT[9] = [
    { id: 'calcul', nom: 'Le compte des images', dessin: 'compte:24:3' },
    { id: 'expo', nom: 'La feuille d\'exposition', dessin: 'feuille' },
    { id: 'elan', nom: 'Accélérer et freiner', dessin: 'pos:h:16:0-1-4-9-16' },
    { id: 'trajet', nom: 'Les trajectoires', dessin: 'pos:v:16:0-7-12-15-16-15-12-7-0' },
    { id: 'camera', nom: 'La caméra bouge', dessin: 'angle:face' },
    { id: 'raccord', nom: 'Les raccords', dessin: 'face:grigri:g:d' },
    { id: 'montage', nom: 'La table de montage', dessin: 'koul:gateau' },
    { id: 'duree', nom: 'La durée des plans', dessin: 'ligne:9:2.3.4:0-1-2' }
  ];

  /* ───────── cadences et durées ───────── */
  function nombres(bon, autres) { var t = [bon]; autres.forEach(function (x) { if (t.length < 4 && x > 0 && t.indexOf(x) < 0) t.push(x); }); return t.slice(1).map(String); }
  G.calcul = function (h) {
    var d = [], ips = pris([24, 24, 25], h), s = pris([3, 4, 5, 10], h), n, m, im, x;
    n = ips * s;
    d.push(qcm((ips === 24 ? 'Au cinéma' : 'À la télévision, en Europe') + ', il passe *' + ips + ' images par seconde*. Une scène dure *' + s + ' secondes*. Combien d\'images ?', String(n), nombres(n, [ips + s, n - ips, 12 * s]), h, { img: 'compte:' + ips + ':' + s },
      'Oui ! ' + ips + ' fois ' + s + ' font ' + n + ' images.', 'Chaque seconde demande ' + ips + ' images. Il y a ' + s + ' secondes.'));
    s = pris([2, 3, 4, 6], h); n = 12 * s;
    d.push(qcm('Le film passe à 24 images par seconde, mais *chaque dessin reste 2 images* à l\'écran. Combien de dessins pour *' + s + ' secondes* ?', String(n), nombres(n, [24 * s, 48 * s, n + 12]), h, { img: 'compte:24:' + s },
      'Oui ! ' + (24 * s) + ' images, mais seulement ' + n + ' dessins. On dit : animer en deux.', 'Compte d\'abord les images, puis partage-les par deux.'));
    x = pris([[48, '2 secondes', ['4 secondes', '1 seconde']], [60, '2 secondes et demie', ['3 secondes', '2 secondes']], [84, '3 secondes et demie', ['4 secondes', '3 secondes']], [120, '5 secondes', ['10 secondes', '4 secondes']], [12, 'Une demi-seconde', ['1 seconde', '12 secondes']]], h);
    d.push(qcm('Tu as *' + x[0] + ' images*. Tu les passes à *24 images par seconde*. Combien de temps dure ton film ?', x[1], x[2], h, { img: 'compte:24:q' }, 'Oui ! On cherche combien de fois 24 entre dans ' + x[0] + '.', 'Une seconde prend 24 images. Une demi-seconde en prend 12.'));
    s = pris([1, 2, 3], h); im = pris([6, 10, 12, 18], h); n = 24 * s + im;
    d.push(qcm('Sur la ligne de temps, un bruit est placé à *' + s + (s > 1 ? ' secondes' : ' seconde') + ' et ' + im + ' images*. À 24 images par seconde, combien d\'images depuis le début ?', String(n), nombres(n, [24 * s, s + im, n + 24]), h, { img: 'compte:24:q' },
      'Oui ! ' + 24 * s + ' plus ' + im + ' font ' + n + '.', 'Change d\'abord ' + (s > 1 ? 'les secondes' : 'la seconde') + ' en images, puis ajoute ' + im + '.'));
    if (h() < 0.5) {
      m = pris([2, 4, 5], h); s = pris([2, 3], h); n = m * s;
      d.push(qcm('Une goutte tombe en *' + s + ' secondes*. On la filme à *' + 24 * m + ' images par seconde* et on passe le film à *24*. Combien de temps dure la chute à l\'écran ?', n + ' secondes', [s + ' secondes', (n + s) + ' secondes'], h, { img: 'compte:' + 24 * m + ':' + s },
        'Oui ! ' + m + ' fois plus d\'images, donc ' + m + ' fois plus long : c\'est un ralenti.', 'On a pris ' + m + ' fois plus d\'images que d\'habitude. Le film dure donc plus longtemps.'));
    } else {
      m = pris([5, 10, 15], h); s = pris([1, 2], h); n = 24 * s * m;          // en minutes : toujours des heures entières
      d.push(qcm('Une fleur s\'ouvre. On prend *une photo toutes les ' + m + ' minutes* pendant *' + heures(n) + '*. À 24 images par seconde, combien de temps dure le film ?', s + (s > 1 ? ' secondes' : ' seconde'), [(s + 2) + ' secondes', (24 * s) + ' secondes'], h, { img: 'compte:24:q' },
        'Oui ! Cela fait ' + 24 * s + ' photos. En accéléré, la fleur s\'ouvre très vite.', 'Compte d\'abord les photos : ' + n + ' minutes, une photo toutes les ' + m + ' minutes.'));
    }
    return d;
  };
  function heures(mn) { return mn / 60 + (mn > 60 ? ' heures' : ' heure') + ' (' + mn + ' minutes)'; }

  /* ───────── la feuille d'exposition : combien d'images reste chaque dessin ───────── */
  var FAIT = { debout: 'reste debout', accroupi: 'se baisse', enlair: 'est en l\'air', clin: 'ferme les yeux', coucou: 'lève le bras', rire: 'rit', assis: 'est assis', sourire: 'sourit' };
  function im(n) { return n + (n > 1 ? ' images' : ' image'); }
  function tenue(ks, ns) { var r = []; ks.forEach(function (k, i) { for (var j = 0; j < ns[i]; j++) r.push(k); }); return r; }
  function feuille(t, a, ips, mot, aide, h) { return suite({ t: t, attendu: a, fixes: [], palette: derange(a, h), film: { cles: a, ips: ips }, mot: mot, aide: aide }); }
  G.expo = function (h) {
    var d = [], P = melange([['accroupi', 'enlair', 'debout'], ['debout', 'clin', 'sourire'], ['debout', 'coucou', 'rire'], ['debout', 'accroupi', 'assis']], h), N = melange([[3, 1, 2], [1, 3, 2], [2, 1, 3], [1, 2, 3]], h), fs = melange(['fleur', 'soleil', 'gonfle', 'escargot', 'lune'], h), a, x;
    function pose(k) {
      return feuille('La feuille dit combien d\'images reste chaque dessin. Grigri ' + P[k].map(function (p, i) { return FAIT[p] + ' : *' + im(N[k][i]) + '*'; }).join(', puis ') + '.', tenue(P[k].map(function (p) { return 'pose:' + p; }), N[k]), 6,
        'Oui ! Plus un dessin reste longtemps, plus on a le temps de le voir.', 'Pose le même dessin plusieurs fois de suite, comme le dit la feuille.', h);
    }
    d.push(pose(0));
    a = cles(fs[0], 3);
    d.push(feuille('On anime *en deux* : chaque dessin reste *2 images*. Remplis la feuille : ' + F.FILMS[fs[0]].nom + '.', tenue(a, [2, 2, 2]), 6, 'Oui ! 3 dessins pour 6 images : c\'est deux fois moins de travail.', 'Le premier dessin deux fois, puis le deuxième deux fois, puis le dernier deux fois.', h));
    d.push(pose(1));
    a = cles(fs[1], 3); x = h() < 0.5;
    d.push(feuille(F.FILMS[fs[1]].nom.replace(/^./, function (c) { return c.toUpperCase(); }) + '. Fais *' + (x ? 'ralentir' : 'accélérer') + '* le mouvement : ' + (x ? '1 image, puis 2, puis 3.' : '3 images, puis 2, puis 1.'), tenue(a, x ? [1, 2, 3] : [3, 2, 1]), 6,
      x ? 'Oui ! Les dessins restent de plus en plus longtemps : le mouvement ralentit.' : 'Oui ! Les dessins passent de plus en plus vite : le mouvement accélère.', 'Garde les dessins dans l\'ordre de l\'histoire et compte les images de chacun.', h));
    x = pris([[6, 'Un quart de seconde', ['Une demi-seconde', '6 secondes']], [12, 'Une demi-seconde', ['Un quart de seconde', '12 secondes']], [8, 'Un tiers de seconde', ['Une demi-seconde', '8 secondes']], [36, 'Une seconde et demie', ['3 secondes', 'Une demi-seconde']]], h);
    d.push(qcm('À 24 images par seconde, Grigri ferme les yeux pendant *' + x[0] + ' images*. Combien de temps ?', x[1], x[2], h, { img: 'pose:clin' }, 'Oui ! ' + x[0] + ' images sur 24 : voilà la durée.', 'Une seconde entière prend 24 images. Compare avec ' + x[0] + '.'));
    return d;
  };

  /* ───────── poser le mobile, image par image ───────── */
  function cumul(g, v0, s) { var r = [v0]; g.forEach(function (x) { r.push(r[r.length - 1] + s * x); }); return r; }
  // sens : h (la voiture avance vers la droite) ou v (la balle, en hauteur) ; reste : la balle ne se déplace pas de côté
  function place(o) {
    o.type = 'place'; o.max = o.max || 16;
    o.depart = o.bon.map(function (v, i) { return v; });
    o.libres.forEach(function (i, n) { var j = i; while (o.libres.indexOf(j) >= 0) j--; var v = o.bon[j < 0 ? i + 1 : j]; if (v === o.bon[i]) v += v < o.max ? 1 : -1; o.depart[i] = v; });
    o.film = { cles: F.mobiles(o, o.bon), ips: 6 };
    return o;
  }
  G.elan = function (h) {
    var d = [], g, b, x;
    x = pris([2, 3], h); b = cumul([x, x, x, x, x], 0, 1);
    d.push(place({ sens: 'h', bon: b, libres: [3, 4, 5], t: 'La voiture roule à *vitesse régulière*. Place-la sur les images 4, 5 et 6.', mot: 'Oui ! Toujours le même écart : la vitesse ne change pas.', aide: 'Compte les carreaux entre deux images : l\'écart est toujours de ' + x + '.' }));
    x = pris([[1, 2, 3, 4, 5], [1, 3, 5, 7], [2, 4, 6]], h); b = cumul(x, 0, 1);
    d.push(place({ sens: 'h', bon: b, libres: x.length === 5 ? [3, 4, 5] : x.length === 4 ? [3, 4] : [3], t: 'La voiture *accélère* : l\'écart grandit toujours d\'autant. Continue.', mot: 'Oui ! Des écarts de plus en plus grands : elle va de plus en plus vite.', aide: 'Les écarts sont ' + x[0] + ', puis ' + x[1] + ' : on ajoute ' + (x[1] - x[0]) + ' à chaque fois.' }));
    d.push(place({ sens: 'v', reste: 1, bon: [16, 15, 12, 7, 0], libres: h() < 0.5 ? [3, 4] : [2, 3], t: 'Une vraie balle *tombe* : 1 carreau, puis 3, puis 5, puis 7. Place-la.', mot: 'Oui ! Dans une vraie chute, les écarts grandissent comme les nombres impairs.', aide: 'Descends de 1 carreau, puis de 3, puis de 5, puis de 7.' }));
    x = pris([[5, 4, 3, 2, 1], [7, 5, 3, 1], [6, 4, 2]], h); b = cumul(x, 0, 1);
    d.push(place({ sens: 'h', bon: b, libres: x.length === 5 ? [3, 4, 5] : x.length === 4 ? [3, 4] : [3], t: 'La voiture *freine* : l\'écart diminue toujours d\'autant. Continue jusqu\'à l\'arrêt.', mot: 'Oui ! Des dessins de plus en plus serrés : elle ralentit.', aide: 'Les écarts sont ' + x[0] + ', puis ' + x[1] + ' : on enlève ' + (x[0] - x[1]) + ' à chaque fois.' }));
    g = pris([[1, 3, 5, 3, 1], [1, 2, 4, 2, 1], [1, 3, 4, 3, 1], [2, 3, 5, 3, 2]], h);
    d.push(place({ sens: 'h', bon: cumul(g, 0, 1), libres: [4, 5], t: 'La voiture démarre doucement, puis elle *freine de la même façon*, en miroir. Termine.', mot: 'Oui ! Partir doucement et arriver doucement : le mouvement paraît naturel.', aide: 'Les écarts du départ sont ' + g[0] + ', puis ' + g[1] + '. À la fin, reprends-les à l\'envers.' }));
    return d;
  };
  var ARCS = [[0, 7, 12, 15, 16, 15, 12, 7, 0], [0, 6, 10, 12, 12, 10, 6, 0], [0, 5, 8, 9, 8, 5, 0]];
  G.trajet = function (h) {
    var d = [], a = melange(ARCS, h), n, x, k, f, o;
    n = a[0].length;
    d.push(place({ sens: 'v', bon: a[0], libres: [n - 3, n - 2, n - 1], t: 'Grigri a lancé la balle. Elle redescend *comme elle est montée*. Termine l\'arc.', mot: 'Oui ! La trajectoire d\'une balle est une belle courbe, avec deux côtés pareils.', aide: 'Regarde l\'autre côté de la courbe : mêmes hauteurs, dans l\'ordre inverse.' }));
    d.push(place({ sens: 'v', bon: [16, 0, 8, 0, 4, 0, 2], libres: [4, 6], t: 'La balle rebondit *deux fois moins haut* à chaque fois. Place-la en haut des derniers rebonds.', mot: 'Oui ! 16, 8, 4, 2 : elle perd de la hauteur à chaque rebond.', aide: 'La moitié de 16, c\'est 8. Quelle est la moitié de 8 ? Et la suivante ?' }));
    // une position casse la courbe : la retrouver
    a = melange(ARCS.slice(0, 2), h)[0]; n = a.length; k = 2 + Math.floor(h() * (n - 4)); x = a.slice(); x[k] = a[k] > 11 ? a[k] - 7 : a[k] + (a[k] > 8 ? -7 : 6);
    o = melange([0, 1, 2, 3, 4, 5, 6, 7, 8].filter(function (i) { return i < n && i !== k && i > 0 && i < n - 1; }), h).slice(0, 3).concat(k).sort(function (p, q) { return p - q; });
    f = { sens: 'v', max: 16, bon: a };
    d.push(choix({ t: 'Un dessin est *mal placé* : la balle va sauter à l\'écran ! Lequel ?', sujet: { img: 'pos:v:16:' + x.join('-') }, options: o.map(function (i) { return { txt: String(i + 1), nom: 'Le dessin ' + (i + 1) }; }), bon: o.indexOf(k), film: { cles: F.mobiles(f, a), ips: 6 },
      mot: 'Bien vu ! On a remis le dessin ' + (k + 1) + ' sur la courbe.', aide: 'Suis la courbe du doigt, de gauche à droite : un dessin n\'est pas dessus.' }));
    x = pris([[4, 8, 12, 8, 4, 8, 12, 8], [3, 6, 9, 6, 3, 6, 9, 6], [2, 7, 12, 7, 2, 7, 12, 7]], h);
    d.push(place({ sens: 'v', bon: x, libres: [5, 6, 7], t: 'L\'oiseau monte et descend *toujours de la même façon*. Continue sa trajectoire.', obj: 'oiseau', mot: 'Oui ! Un mouvement qui se répète : on peut le passer en boucle.', aide: 'Il monte deux fois, il descend deux fois, puis il recommence avec les mêmes hauteurs.' }));
    x = pris([[0, 1, 3, 6, 10, 15], [0, 1, 4, 9, 16], [0, 2, 6, 12]], h); n = x.length;
    d.push(place({ sens: 'v', reste: 1, obj: 'fusee', bon: x, libres: n === 4 ? [3] : [n - 2, n - 1], t: 'La fusée décolle : elle monte *de plus en plus vite*, et l\'écart grandit toujours d\'autant. Continue.', mot: 'Oui ! Au départ, les dessins sont serrés ; ensuite, ils s\'écartent.',
      aide: 'Les écarts sont ' + x[1] + ', puis ' + (x[2] - x[1]) + ' : on ajoute ' + (x[2] - 2 * x[1]) + ' à chaque fois.' }));
    return d;
  };

  /* ───────── la caméra ───────── */
  var MVT = {
    avant: { txt: 'Elle s\'approche : zoom avant', mot: 'Le zoom avant attire le regard sur un détail.' }, arriere: { txt: 'Elle s\'éloigne : zoom arrière', mot: 'Le zoom arrière fait découvrir tout le décor.' },
    pano: { txt: 'Elle tourne sur place : panoramique', mot: 'Le panoramique balaie le paysage, comme quand on tourne la tête.' }, suivi: { txt: 'Elle avance avec Grigri : travelling', mot: 'Dans un travelling, la caméra se déplace avec le personnage.' }
  };
  var BUTS = [['Grigri est *perdu*, tout seul dans un immense paysage. On le montre de près, puis…', 'arriere'], ['Grigri a trouvé *un tout petit indice* dans l\'herbe. On montre le pré, puis…', 'avant'], ['Grigri marche *tout le long* du chemin. On veut le garder au milieu de l\'image.', 'suivi'], ['On veut montrer *toute la vallée*, d\'un côté à l\'autre, sans bouger de place.', 'pano']];
  G.camera = function (h) {
    var M = melange(Object.keys(MVT), h), d = [], b = pris(BUTS, h), v = h() < 0.5;
    function autres(m) { return melange(Object.keys(MVT).filter(function (x) { return x !== m; }), h).slice(0, 2).map(function (x) { return MVT[x].txt; }); }
    M.slice(0, 3).forEach(function (m, i) {
      d.push(qcm(i ? 'Et ici, que fait *la caméra* ?' : 'Regarde bien le film. Que fait *la caméra* ?', MVT[m].txt, autres(m), h, { lecteur: m === 'suivi' ? { f: 'defile:012', duree: 4, ips: 12 } : { f: 'cam:' + m, duree: 3, ips: 12 } }, 'Oui ! ' + MVT[m].mot, 'Regarde Grigri et le décor : grandissent-ils, rétrécissent-ils, glissent-ils ?'));
    });
    d.push(qcm(b[0] + ' Que fait *la caméra* ?', MVT[b[1]].txt, autres(b[1]), h, { img: 'angle:face' }, 'Oui ! ' + MVT[b[1]].mot, 'Imagine ce qu\'on doit voir à la fin : tout près, tout loin, ou d\'un côté à l\'autre ?'));
    d.push(imgs('Où place-t-on la caméra pour que Grigri ait l\'air *' + (v ? 'immense et puissant' : 'tout petit et fragile') + '* ?', v ? 'angle:bas' : 'angle:haut', ['angle:face', v ? 'angle:haut' : 'angle:bas'], h, null,
      v ? 'Oui ! La caméra est en bas et regarde vers le haut : c\'est la contre-plongée.' : 'Oui ! La caméra est en haut et regarde vers le bas : c\'est la plongée.', 'Pense à toi : qui a l\'air plus grand, quelqu\'un que tu regardes d\'en haut ou d\'en bas ?'));
    return d;
  };

  /* ───────── les raccords ───────── */
  var TEINTES = { r: 'rouge', b: 'bleu', j: 'jaune' };
  function film(x) { var a = x.sujet.bande.filter(Boolean).concat(x.options[x.bon].img); x.film = { cles: a, ips: 1 }; return x; }      // réussi : on voit les plans l'un après l'autre
  G.raccord = function (h) {
    var d = [], v = h() < 0.5, q = pris(['oiseau', 'lapin'], h), w = h() < 0.5, B = melange(['r', 'b', 'j'], h), c, k, x, t;
    // v : il sort par la droite ; il doit alors entrer par la gauche, et aller toujours vers la droite
    x = imgs('Grigri sort de l\'image *par la ' + (v ? 'droite' : 'gauche') + '*. Quel plan montre qu\'il *continue son chemin* ?', v ? 'rac:22:d:plage' : 'rac:138:g:plage', v ? ['rac:138:g:plage', 'rac:138:d:plage'] : ['rac:22:d:plage', 'rac:22:g:plage'], h, { bande: [v ? 'rac:80:d:pre' : 'rac:80:g:pre', v ? 'rac:148:d:pre' : 'rac:12:g:pre', null] },
      'Oui ! Sorti d\'un côté, il entre par l\'autre, et il marche toujours dans le même sens.', 'S\'il change de sens, on croit qu\'il fait demi-tour. S\'il est déjà au bout, il a sauté le chemin.');
    d.push(film(x));
    x = imgs('Grigri parle à ' + (q === 'oiseau' ? 'l\'oiseau' : 'son ami le lapin') + '. Il regarde *vers la ' + (w ? 'droite' : 'gauche') + '*. Quel plan montre l\'autre *en face de lui* ?', w ? 'face:' + q + ':d:g' : 'face:' + q + ':g:d', w ? ['face:' + q + ':g:d', 'face:' + q + ':d:d'] : ['face:' + q + ':d:g', 'face:' + q + ':g:g'], h, { bande: [w ? 'face:grigri:g:d' : 'face:grigri:d:g', null] },
      'Oui ! Leurs regards se croisent : c\'est un champ et son contrechamp.', 'Ils se parlent : leurs regards doivent aller l\'un vers l\'autre.');
    d.push(film(x));
    c = Math.floor(h() * 2);
    x = imgs('Même scène, filmée de plus près. Quel plan se *raccorde* bien ? Regarde son chapeau et son ballon.', 'acc:70:' + B[0] + ':' + c + ':moyen', ['acc:70:' + B[1] + ':' + c + ':moyen', 'acc:70:' + B[0] + ':' + (1 - c) + ':moyen'], h, { bande: ['acc:70:' + B[0] + ':' + c + ':large', null] },
      'Oui ! Rien n\'a changé entre les deux plans. C\'est le métier de la scripte de tout noter.', 'D\'un plan à l\'autre, les objets doivent rester les mêmes : le chapeau, la couleur du ballon.');
    d.push(film(x));
    function erreur(quoi) {
      var k = 1 + Math.floor(h() * 4), cs = [0, 1, 2, 3, 4, 5].map(function (i) { return 20 + i * 22; }), t;
      if (quoi === 'sens') { cs = cs.map(function (X, i) { return 'rac:' + X + ':' + (i === k ? 'g' : 'd') + ':pre'; }); t = 'Grigri traverse le pré. Sur une image, il *marche à l\'envers* ! Touche-la.'; }
      else { cs = cs.map(function (X, i) { return 'acc:' + X + ':' + (quoi === 'ballon' && i === k ? B[1] : B[0]) + ':' + (quoi === 'chapeau' && i === k ? 1 - c : c) + ':large'; }); t = 'Chasse au *faux raccord* ! Sur une image, un objet a changé. Touche-la.'; }
      return marque({ t: t, cases: cs, pistes: [{ id: 'cle', nom: 'Faux raccord', bon: [k] }], film: { cles: cs, ips: 3 }, mot: 'Bien vu ! C\'est l\'image ' + (k + 1) + '. À l\'écran, ce faux raccord saute aux yeux.', aide: quoi === 'sens' ? 'Regarde les pieds et les yeux de Grigri sur chaque image.' : 'Compare chaque image avec la première : le chapeau, puis la couleur du ballon.' });
    }
    t = melange(['ballon', 'chapeau', 'sens'], h);
    d.push(erreur(t[0])); d.push(erreur(t[1]));
    return d;
  };

  /* ───────── le montage ───────── */
  var VUS = { etoile: { nom: 'une grande étoile', eff: 'il est *ravi*', pub: 'Il est émerveillé' }, gateau: { nom: 'un gâteau', eff: 'il est *ravi*', pub: 'Il a faim' }, orage: { nom: 'un orage', eff: 'il a *peur*', pub: 'Il est inquiet' } };
  G.montage = function (h) {
    var d = [], v = h() < 0.5, l = pris(['pre', 'plage', 'nuit'], h), a = ['large', 'moyen', 'gros'].map(function (c) { return 'cadre:' + l + ':' + c; }), V = melange(Object.keys(VUS), h), o, p, H = pris(['pique', 'volant'], h), C;
    if (!v) a.reverse();
    d.push(suite({ t: v ? 'Le spectateur découvre le lieu, puis *s\'approche peu à peu* de Grigri. Monte les trois plans.' : 'On part du visage de Grigri, puis on *découvre peu à peu* où il est. Monte les trois plans.', attendu: a, fixes: [], palette: derange(a, h), film: { cles: a, ips: 1 }, mot: v ? 'Oui ! Plan large, plan moyen, gros plan : on entre dans l\'histoire.' : 'Oui ! Gros plan, plan moyen, plan large : la surprise vient à la fin.', aide: 'Range les plans selon la distance de la caméra : ' + (v ? 'du plus loin au plus près.' : 'du plus près au plus loin.') }));
    a = [0, 1, 2].map(function (k) { return 'vois:' + V[0] + ':' + k; });
    d.push(suite({ t: 'Grigri regarde. Il voit *' + VUS[V[0]].nom + '* : ' + VUS[V[0]].eff + '. Monte les plans, et laisse les deux intrus.', attendu: a, fixes: [0], palette: derange(a.slice(1).concat(['vois:' + V[0] + ':3', 'vois:' + V[1] + ':1']), h), film: { cles: a, ips: 1 }, mot: 'Oui ! Il regarde, on voit ce qu\'il voit, puis il réagit.', aide: 'Après le regard, montre ce qu\'il voit. Ensuite, montre sa réaction.' }));
    o = V[2];
    d.push(qcm('On montre ' + VUS[o].nom + ', puis Grigri, *le visage tout calme*. Que croit le spectateur ?', VUS[o].pub, Object.keys(VUS).filter(function (x) { return x !== o; }).map(function (x) { return VUS[x].pub; }), h, { img: 'koul:' + o }, 'Oui ! Son visage n\'a pas changé : c\'est le plan d\'avant qui nous fait imaginer. On appelle cela l\'effet Koulechov.', 'Le visage ne dit rien. Regarde le plan juste avant : à quoi fait-il penser ?'));
    p = h() < 0.5 ? { f: 'rebond', bon: 2, t: 'On veut couper *la première fois* que le ballon touche le sol, pour passer au plan suivant. Touche la bonne image.', aide: 'Cherche la première image où le ballon est écrasé par terre, avec les traits du choc.' } : { f: 'marteau', bon: 6, t: 'On veut couper *pile sur le coup de marteau*, pour passer au plan suivant. Touche la bonne image.', aide: 'Cherche l\'image où le marteau touche le clou, avec les traits du choc.' };
    p.c = p.f === 'rebond' ? cles('rebond', 9).slice(0, 8) : [0, 120, 250, 400, 550, 650, 750, 900].map(function (t) { return 'marteau@' + t; });
    d.push(marque({ t: p.t, cases: p.c, pistes: [{ id: 'cle', nom: 'Coupe', bon: [p.bon] }], film: { cles: p.c.slice(0, p.bon + 1).concat(['cadre:pre:gros', 'cadre:pre:gros', 'cadre:pre:gros', 'cadre:pre:gros']), ips: 6 }, mot: 'Oui ! Coupé sur l\'action, le changement de plan ne se remarque presque pas.', aide: p.aide }));
    C = F.HISTOIRES[H]; a = [0, 1, 2, 3].map(function (k) { return 'plan:' + H + ':' + k; });
    d.push(suite({ t: 'Monte le film : *' + C.nom + '*. Attention, deux plans viennent d\'un autre film.', attendu: a, fixes: [], palette: derange(a.concat(melange([0, 1, 2, 3], h).slice(0, 2).map(function (k) { return 'plan:' + (H === 'pique' ? 'volant' : 'pique') + ':' + k; })), h), film: { cles: a, ips: 1 }, mot: 'Oui ! Au montage, on jette aussi de belles images qui ne servent pas l\'histoire.', aide: C.aide }));
    return d;
  };

  /* ───────── la durée des plans ───────── */
  function plans(t, b, vals, total, h, mot, aide) {
    var bon = b.map(function (x) { return vals.indexOf(x); }), dep;
    do { dep = bon.map(function () { return Math.floor(h() * vals.length); }); } while (dep.some(function (x, i) { return x === bon[i]; }));
    return { type: 'regle', t: t, reglages: [1, 2, 3].map(function (k) { return { nom: 'Plan ' + k, options: vals.map(function (x) { return { img: 'nb:' + x, nom: x + (x > 1 ? ' secondes' : ' seconde') }; }) }; }), bon: bon, depart: dep, total: total, vals: vals,
      apercu: { prefixe: 'ligne:' + total + ':' + vals.join('.'), sep: '-', n: 1 }, mot: mot, aide: aide };
  }
  function valeurs(b, h) { var t = b.filter(function (x, i) { return b.indexOf(x) === i; }), x; melange([1, 2, 3, 4, 5, 6, 7, 8], h).forEach(function (y) { if (t.length < 4 && t.indexOf(y) < 0) t.push(y); }); return t.sort(function (p, q) { return p - q; }); }
  G.duree = function (h) {
    var d = [], x, b, T, s1, s2, i, f, u;
    x = pris([[2, 4, 3], [2, 4, 5], [3, 6, 1], [3, 6, 2], [1, 2, 5], [1, 2, 7]], h); T = x[0] + x[1] + x[2];
    d.push(plans('Le film dure *' + T + ' secondes*. Plan 1 : ' + x[0] + ' s. Plan 2 : *le double*. Plan 3 : *ce qui reste*.', x, valeurs(x, h), T, h, 'Oui ! Tout tombe juste sur la ligne de temps.', 'Le double de ' + x[0] + ', c\'est ' + x[1] + '. Ensuite, regarde ce qui manque pour faire ' + T + '.'));
    i = pris([2, 3, 4], h); b = [i, i + 1, i]; T = 3 * i + 1;
    d.push(plans('Le film dure *' + T + ' secondes*. Les plans 1 et 3 durent *pareil*. Le plan 2 dure *1 seconde de plus*.', b, valeurs(b, h), T, h, 'Oui ! ' + b.join(' + ') + ' = ' + T + '.', 'Enlève d\'abord 1 seconde à ' + T + ', puis partage le reste en trois parts égales.'));
    s1 = pris([2, 3], h); s2 = pris([1, 2, 4], h); T = 24 * (s1 + s2);
    d.push(qcm('Le plan 1 dure *' + s1 + ' secondes*, le plan 2 dure *' + s2 + (s2 > 1 ? ' secondes' : ' seconde') + '*. À 24 images par seconde, combien d\'images passent *avant le plan 3* ?', String(T), nombres(T, [24 * s1, T + 24, s1 + s2]), h, { img: 'ligne:' + (s1 + s2 + 2) + ':' + [s1, s2, 2].join('.') + ':0-1-2' }, 'Oui ! ' + (s1 + s2) + ' secondes de film, ' + (s1 + s2) + ' fois 24 images.', 'Ajoute les secondes des deux premiers plans, puis compte 24 images pour chacune.'));
    b = pris([[4, 2, 1], [8, 4, 2]], h); T = b[0] + b[1] + b[2];
    d.push(plans('Une poursuite ! Pour donner du rythme, chaque plan dure *deux fois moins* que le plan d\'avant. En tout : *' + T + ' secondes*.', b, valeurs(b, h), T, h, 'Oui ! Des plans de plus en plus courts : le film accélère et le cœur aussi.', 'Essaie avec 1 seconde pour le dernier plan. Le total est trop petit ? Double tout.'));
    f = pris(['fusee', 'gonfle', 'soleil'], h); u = pris([[2, 6], [4, 6], [2, 4], [4, 2], [6, 2]], h);
    d.push(marque({ t: 'Ici, il passe *4 images par seconde*, et l\'image 1 est à 0 seconde. Place le *boum* à ' + seconde(u[0]) + ' et le *tchi* à ' + seconde(u[1]) + '.', cases: cles(f, 8), pistes: [{ id: 'boum', nom: 'Boum', bon: [u[0]] }, { id: 'tchi', nom: 'Tchi', bon: [u[1]] }], ips: 4, synchro: true, film: { cles: cles(f, 8), ips: 4 },
      mot: 'Oui ! Chaque son est calé au bon moment, à l\'image près.', aide: 'Une seconde, c\'est 4 images. En partant de l\'image 1, on arrive donc à l\'image 5.' }));
    return d;
  };
  function seconde(k) { return k === 2 ? 'une demi-seconde' : k === 4 ? '1 seconde' : '1 seconde et demie'; }

  if (typeof module !== 'undefined' && module.exports) module.exports = F;
})(typeof window !== 'undefined' ? window : this);
