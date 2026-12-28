/* « Ma petite maison » : le personnage du joueur est sur la table, et il lui faut une maison. On devine si des murs aux joints alignés tiennent au vent, on monte la maison avec les briques que l'on a, on y habite, on cherche un toit pour la pluie ; puis on refait tout en vrai, avec un carton plié et une cuillère d'eau, et l'on va voir les toits de sa rue.
 * Les lois : lois-maison.js ; l'habitant, le toit et la pluie : vue.js. X.etat sert aux robots. */
(function (monde) {
  'use strict';
  var E = monde.Essais, A = monde.Aide, P = A.P, L = monde.LoisMaison, NOMS = ['Carton à plat', 'Sur une brique', 'Sur deux briques'];
  E.maison = function (X) {
    var v = X.vue, K = X.K, niv = X.niv, k = 0, parti = X.etat, vu = {};
    v.bord(null); parti.habitant = false; v.habitant().then(function (oui) { parti.habitant = oui; });
    var M = L.avec(K, X.sac), rangs = M.rangs, plein = M.l;      // la maison faite avec les briques de l'enfant
    var corps = plein.filter(function (p) { return p.e < rangs; }), haut = plein.filter(function (p) { return p.e >= rangs; }), large = [P('b11', -1, -1, 0, 0, 'gris'), P('b11', 8, 8, 13, 0, 'gris')];
    X.etat.rangs = rangs; X.etat.pieces = plein.length;
    var debout = monde.innerHeight > monde.innerWidth; function serrer(z) { v.serrer(debout ? Math.max(z, 1.1) * (z < 1 ? 0.75 : 1.07) : z); }
    function pignon(q) { return q === 1 ? haut : q ? L.pignons(rangs, q) : []; }
    function voir(l, q) { v.toit(null); v.poser(l, large); v.cote(0.42, 0.34); if (q !== undefined) v.toit(q, rangs); }
    function maison(q) { k = q; X.etat.k = q; serrer(q === 2 ? 1.1 : 1.25); voir(corps.concat(pignon(q)), q); }

    /* ---------- la vraie table ---------- */
    var d = { cle: 'maison', nom: 'Ma petite maison', scene: function () { v.placer('dedans'); maison(1); }, lots: true, quoi: 'Avec un grand : construire une petite maison, poser un carton à plat puis plié, et regarder où va une cuillère d’eau.', sans: 'Des boîtes, ou des morceaux de bois. Un livre ne va pas : il craint l’eau !', garde: 'Avec un grand : juste une petite cuillère d’eau, sur un plateau.',
      prends: 'Appelle un grand. Prends ces briques, un carton fin un peu plus grand que la maison, un plateau et une petite cuillère d’eau.',
      pas: [{ t: 'Pose les murs sur le plateau. À chaque rang, mets les briques à cheval sur deux autres.', f: function () { v.placer('dehors'); voir(corps); } }, { t: 'Choisis qui va habiter là : une figurine, ou un petit bonhomme en papier.', f: function () { voir(corps); v.placer('dedans', true); } }, { t: 'Pose le carton à plat. Où ira l’eau ? Dis-le, puis verse une goutte ou deux.', f: function () { maison(0); } }, { t: 'Essuie. Mets une brique au milieu de chaque mur de côté, et pose le carton plié en deux dessus.', f: function () { maison(1); } }, { t: 'Verse encore quelques gouttes, tout en haut. Regarde bien où elles vont !', f: function () { maison(1); v.averse(1, rangs); } }]
        .concat(niv === 2 ? [{ t: 'Sur une feuille, trace un trait de 4 cm, puis un de 3 cm bien d’équerre. Mesure d’un bout à l’autre : c’est ton pan de toit.' }] : []),
      question: 'Sur le carton plié, où sont allées les gouttes ?', choix: [['Elles ont glissé', 1, 'Comme à l’écran ! La pente les emmène loin des murs.'], ['Elles sont restées', 3, 'Le carton boit un peu l’eau, et une toute petite goutte s’accroche. Essaie avec une goutte plus grosse, ou mets du papier cuisson sur le carton.'], ['Elles sont entrées', 2, 'Le carton était-il assez grand ? Un toit dépasse des murs, pour que l’eau tombe dehors.']],
      suites: [['Et les toits de ma rue ?', rue], ['J’habite ici !', habiter]] };
    d.lots = (function () { var n = {}, o = []; plein.forEach(function (p) { var i = p.t; if (!n[i]) { n[i] = [p.t, p.t === 'b22' ? 'jaune' : 'rouge', 0]; o.push(n[i]); } n[i][2]++; }); return o; })();
    if (X.memo) { d.scene(); return A.reprendre(X, d); }

    /* ---------- deviner : pile l'une sur l'autre, est-ce solide ? ---------- */
    var droit = L.murs(3, false); serrer(1.1); voir(droit); v.placer('dehors'); X.etat.phase = 'devine'; X.etat.bon = 1;
    A.choix(X, ['Te voilà sur la table, minuscule ! Il te faut une maison. Ici, chaque brique est pile sur une autre. Le vent souffle : la maison tient-elle ?', 'Te voilà sur la table, minuscule, et il te faut une maison. Dans ces murs, chaque brique est pile sur une autre. Si le vent souffle fort, tiennent-ils ?', 'Te voilà sur la table, minuscule. Dans ces murs, tous les joints sont alignés. Un grand coup de vent : en combien de morceaux ?'][niv], niv === 2 ? [{ t: '1', v: 0 }, { t: '2', v: 0 }, { t: '4', v: 1 }] : [{ t: 'Elle tient', v: 0 }, { t: 'Elle s’ouvre', v: 1 }], function (r) {
      var g = K.morceaux(droit); X.etat.morceaux = g.length; X.etat.phase = 'vent'; X.etat.occupe = true; X.outils('', {}); X.resultat(!!r); X.S.bruit('roule'); v.humeur('surprise', 2); serrer(0.9);
      v.chute(g, function (ids) { var b = K.bornes(ids.map(function (i) { return droit[i]; })); return [(b[0] + b[3]) / 2 - 4, (b[2] + b[5]) / 2 - 1.6]; }, function () { X.etat.occupe = false; X.etat.phase = 'vu'; X.S.bruit(r ? 'juste' : 'non'); X.outils(X.gros('suite', 'On construit mieux !'), { suite: monter }); X.dit((r ? 'Bien vu ! ' : 'Oh non ! ') + ['Des tours se touchent, mais rien ne les attache.', 'Ce ne sont pas des murs, mais quatre tours côte à côte. Rien ne les attache.', 'Quatre tours côte à côte : aucune brique n’en relie deux.'][niv], r ? 'joie' : 'oups'); });
    });

    /* ---------- monter la maison ---------- */
    function monter() {
      var S = []; for (var i = 0; i < rangs; i++) S.push(i); v.toit(null); v.poser(corps, large); v.cote(0.42, 0.34); serrer(1.25); v.humeur('calme');
      A.marche(X, S.map(function (i) { return { t: !i ? (M.manque ? 'Il te manque quelques briques : une boîte ou un bout de bois feront l’affaire. ' : M.change ? 'Je me sers de tes briques à toi. ' : '') + 'Le premier rang : trois murs, et devant, c’est ouvert.' : i === 1 ? 'Le deuxième rang. Regarde : chaque brique est à cheval sur deux autres.' : 'Encore un rang, posé comme le premier.', f: function () { v.etape(i, true, function () { X.S.bruit('pose'); }); v.cadrer(large); } }; }), souffler, 'Et le vent ?');
    }
    function souffler() {
      v.etape(rangs, false); v.cadrer(large); v.souligner([]); X.etat.phase = 'vent2'; X.etat.occupe = true; X.etat.morceaux = K.morceaux(corps).length; X.outils('', {}); X.S.bruit('roule'); v.secouer(corps.map(function (_, i) { return i; }), function () {
        X.etat.occupe = false; X.etat.phase = 'vu2'; X.S.bruit('juste'); X.outils(X.gros('entre', 'J’entre !'), { entre: function () { X.etat.occupe = true; X.outils('', {}); v.placer('dedans', true, function () { X.etat.occupe = false; v.geste('saute'); pluie(); }); } }); X.dit(['Elle tient ! Chaque brique attache ses voisines.', 'Elle tient : les briques à cheval attachent tout en un seul morceau.', 'Un seul morceau ! Une brique à cheval relie toujours deux voisines. Cherche un mur de briques dehors : fait-il pareil ?'][niv], 'joie'); });
    }

    /* ---------- la pluie : deviner, puis choisir son toit ---------- */
    function pluie() {
      maison(0); X.etat.phase = 'devine2'; X.etat.bon = 0; A.choix(X, 'Te voilà chez toi, sous un carton posé à plat. Il va pleuvoir ! Où ira l’eau ?', [{ t: 'Elle restera dessus', v: 1 }, { t: 'Elle s’en ira', v: 0 }], function (r) { X.resultat(!!r); pleuvoir(function () { v.humeur('triste', 6); X.outils(X.gros('suite', 'Je change le toit'), { suite: choisirToit }); X.dit((r ? 'Bien vu ! ' : 'Non ! ') + 'L’eau reste là. Le carton boit, et bientôt ça goutte chez toi…', r ? 'content' : 'oups'); }); });
    }
    function pleuvoir(suite) { X.etat.phase = 'pleut'; X.etat.occupe = true; X.outils('', {}); X.S.bruit('roule'); v.averse(k, rangs, function () { X.etat.occupe = false; X.etat.phase = 'mouille'; suite(); }); }
    function choisirToit() {
      X.etat.phase = 'toit'; v.humeur('calme'); if (!k && !vu[1]) maison(1); boutons(); X.dit(['Un carton plié, posé sur des briques. Lequel veux-tu ? Puis fais pleuvoir !', 'Plie le carton, et pose-le sur une ou deux briques jaunes. Que va faire l’eau, cette fois ?', 'Plie le carton sur une ou deux briques jaunes. Où tombera l’eau : contre le mur, ou plus loin ?'][niv], 'cherche');
      function boutons() { var act = { pleut: function () { pleuvoir(sec); } }; NOMS.forEach(function (_, i) { act['t' + i] = function () { maison(i); boutons(); }; }); X.outils('<div class="reponses toits">' + NOMS.map(function (n, i) { return '<button type="button" class="gros clair" data-a="t' + i + '" aria-pressed="' + (i === k) + '">' + n + '</button>'; }).join('') + '</div>' + X.gros('pleut', 'Il pleut !'), act); }
    }
    function sec() {
      vu[k] = 1; X.S.bruit(k ? 'juste' : 'non'); if (!k) { v.humeur('triste', 5); X.outils(X.gros('suite', 'Je change le toit'), { suite: choisirToit }); X.dit('À plat, l’eau reste. Il lui faut une pente !', 'oups'); return; }
      v.humeur('joie', 3); v.geste('danse'); X.resultat(true); X.outils(X.gros('suite', niv === 2 ? 'Combien de carton ?' : 'Et en vrai ?') + X.gros('autre', 'Un autre toit', 1), { suite: niv === 2 ? pan : fini, autre: choisirToit }); X.dit(niv ? 'Au sec ! L’eau suit la pente, et tombe plus loin que le mur, parce que le toit dépasse.' : 'Au sec ! L’eau glisse sur la pente, et tombe dehors.', 'joie');
    }
    // les plus grands : un toit pointu demande plus de carton ; combien ?
    function pan() { A.demander(X, 'Du mur au milieu, il y a 4 cm. Le toit monte de 3 cm. Quelle longueur de carton pour un seul côté ?', [['4 cm', 'Ce serait un toit plat. Pour monter, il faut un peu plus de carton.'], ['5 cm', ''], ['7 cm', 'Ce serait en marche d’escalier : 4, puis 3. Tout droit, en biais, c’est plus court.']], function () { fini('5 cm, car 4 × 4 et 3 × 3 font 25, comme 5 × 5. Plus un toit est pointu, plus il demande de carton. '); }); }
    function fini(debut) { maison(k || 1); v.humeur('joie', 3); A.versTable(X, (typeof debut === 'string' ? debut : '') + (niv ? 'Des briques à cheval pour tenir, une pente pour l’eau : ta maison est prête.' : 'Ta maison tient, et tu es au sec !') + ' On la fait en vrai ?', d, ['J’habite ici !', habiter]); }

    /* ---------- habiter là : aucun but, rien à réussir ---------- */
    function habiter() {
      X.etat.phase = 'habite'; if (k !== 1 && k !== 2) k = 1; maison(k); v.placer('dedans'); var g = 0, noir = false, G = ['salue', 'saute', 'danse'];
      X.outils('<div class="reponses">' + X.gros('coucou', 'Coucou !') + X.gros('sors', 'Je sors', 1) + X.gros('pleut', 'Il pleut !', 1) + X.gros('toit', 'Un autre toit', 1) + X.gros('nuit', 'Bonne nuit !', 1) + '</div>' + X.gros('table', 'Je la fais en vrai'), { coucou: function () { v.humeur('joie', 2); v.geste(G[g++ % 3]); }, sors: function (b) { var dehors = !X.etat.dehors; X.etat.dehors = dehors; b.textContent = dehors ? 'Je rentre' : 'Je sors'; v.placer(dehors ? 'dehors' : 'dedans', true); }, pleut: function () { if (v.bougeEncore()) return; v.humeur(X.etat.dehors ? 'surprise' : 'joie', 3); v.averse(k, rangs); X.dit(X.etat.dehors ? 'Vite, rentre ! Il pleut dehors.' : 'Écoute la pluie… Chez toi, il fait sec.', X.etat.dehors ? 'oups' : 'joie'); }, toit: function () { maison(k === 1 ? 2 : 1); X.dit(k === 2 ? 'Un toit très pointu. L’eau file encore !' : 'Un toit plus bas. Il faut moins de carton.', 'content'); }, nuit: function (b) { noir = !noir; v.nuit(noir); b.textContent = noir ? 'Bonjour !' : 'Bonne nuit !'; v.humeur(noir ? 'doux' : 'joie', noir ? 60 : 3); X.dit(noir ? 'Chut… Il fait nuit. Ta petite lampe reste allumée.' : 'Bonjour ! Il fait jour.', 'content'); }, table: function () { v.nuit(false); A.table(X, d); } }); X.dit('Bienvenue chez toi ! Fais ce que tu veux.', 'joie');
    }
    // le monde réel : ce que l'enfant voit par la fenêtre
    function rue() {
      X.etat.phase = 'rue'; A.choix(X, 'Regarde par la fenêtre, ou pendant ta prochaine promenade. Comment sont les toits, autour de chez toi ?', [{ t: 'En pente', v: 0 }, { t: 'Plats', v: 1 }, { t: 'Les deux', v: 2 }], function (r) { X.etat.phase = 'rue-vu'; X.outils(X.gros('habite', 'J’habite ici !') + X.gros('accueil', 'Un autre essai', 1), { habite: habiter, accueil: X.accueil }); X.dit(['Comme ta maison : l’eau glisse. Et tout en bas du toit, vois-tu la gouttière qui la ramasse ?', 'Alors, par où part l’eau ? Cherche un tuyau, un petit trou dans le mur, ou une pente toute légère.', 'Choisis-en un de chaque, et cherche par où l’eau s’en va : une gouttière, un tuyau, un petit trou ?'][r], 'content'); });
    }
  };
  E.maison.court = 'construis une petite maison ouverte devant, pose un carton à plat puis plié, et regarde où va une cuillère d’eau.';
})(typeof window === 'undefined' ? global : window);
