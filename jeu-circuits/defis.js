// L'atelier des guirlandes : les défis. Chaque plan est écrit dans son état RÉSOLU, case par case :
//   .        case vide
//   I0 I1    fil droit (0 : nord-sud, 1 : est-ouest)         L0..L3  fil coudé (0 : nord+est, puis on tourne d'un quart)
//   T0..T3   fil à trois branches (0 : nord+est+sud)          X0      croisement relié
//   P0..P3   pile (0 : borne + à l'est, puis on tourne)       A0 A1   ampoule (0 : couchée, 1 : debout)
//   S0 S1    interrupteur, ouvert au départ et à fermer ; S0o = doit rester ouvert ; S0f = déjà fermé ; S0x = fermé, à ouvrir
//   O0:cle   objet tenu par deux pinces
//   L2*0     pièce que l'enfant peut tourner : elle est juste en L2, elle démarre en L0
//   L2~      pièce que l'enfant peut tourner mais qui est déjà bien placée : à lui de voir qu'il ne faut pas y toucher (7 ans)
//   [L2]     trou : la pièce attend dans le tiroir
// « plus » ajoute au tiroir des pièces qui ne servent pas (les isolants). verifier.js rejoue tout avec la simulation.
// D'une partie à l'autre, varie() change un peu chaque défi sans toucher à sa solution : le plan est parfois vu dans une glace,
// les fils tournants partent dans un autre sens et le tiroir est rangé dans un autre ordre.
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(require('./sim.js'));
  else racine.Defis = fabrique(racine.Sim);
})(this, function (Sim) {
  'use strict';

  var PETITS = [
    { titre: 'Le fil qui tourne', montre: true,
      dire: 'Touche le fil posé sur un rond pour le tourner. Fais un chemin de la pile jusqu’à l’ampoule !',
      bravo: 'Bravo ! Le chemin est fermé : l’ampoule brille !',
      plan: ['L1 A0 L2*1',
             'L0 P0 L3'] },
    { titre: 'Deux fils à tourner',
      dire: 'Tourne les deux fils posés sur un rond pour fermer le chemin.',
      bravo: 'Oui ! Le courant fait tout le tour.',
      plan: ['L1*0 A0 I1*0 L2',
             'L0   I1 P0   L3'] },
    { titre: 'Le fil qui manque', montre: true,
      dire: 'Il manque un morceau de fil. Pose-le dans le trou !',
      bravo: 'Super ! Plus de trou : la lumière revient.',
      plan: ['L1 A0 [I1] L2',
             'L0 P0 I1   L3'] },
    { titre: 'Deux morceaux',
      dire: 'Pose chaque fil dans le trou qui a la même forme.',
      bravo: 'Bien joué ! Chaque fil est à sa place.',
      plan: ['L1 A0 I1 L2',
             'I0 .  .  [I0]',
             'L0 I1 P0 [L3]'] },
    { titre: 'Le chemin tordu',
      dire: 'Tourne les fils posés sur un rond pour que la lumière revienne.',
      bravo: 'Bravo ! Quel beau chemin tordu !',
      plan: ['L1   A0 L2   .',
             'I0*1 .  L0*2 L2',
             'L0   P0 I1   L3*0'] },
    { titre: 'Le bouton', montre: true,
      dire: 'Appuie sur l’interrupteur, celui qui a une boule rouge, pour laisser passer le courant.',
      bravo: 'Clic ! L’interrupteur ferme le chemin.',
      plan: ['L1 A0 I1 L2',
             'L0 P0 S0 L3'] },
    { titre: 'Tourne et appuie',
      dire: 'Répare le chemin, puis appuie sur l’interrupteur.',
      bravo: 'Bravo ! Tout est relié.',
      plan: ['L1   I1 A0 L2',
             'I0   .  .  S1',
             'L0*3 P0 I1 L3*1'] },
    { titre: 'Deux ampoules',
      dire: 'Tourne les fils posés sur un rond pour allumer les deux ampoules.',
      bravo: 'Deux lumières d’un coup !',
      plan: ['L1   A0 L2',
             'T0*1 A0 T2*3',
             'L0   P0 L3'] },
    { titre: 'La guirlande',
      dire: 'Pose et tourne les fils : les deux ampoules doivent briller.',
      bravo: 'Magnifique ! La guirlande est allumée.',
      plan: ['L1   I1 A0   L2',
             '[T0] I1 A0   [T2]',
             'L0   P0 I1*0 L3'] },
    { titre: 'Le grand décor',
      dire: 'Allume les trois ampoules pour illuminer tout le jardin !',
      bravo: 'Trois ampoules ! Tout le jardin brille grâce à toi.',
      plan: ['L1   A0 I1 L2',
             'T0*2 A0 I1 T2',
             'T0   I1 A0 [T2]',
             'L0   P0 S0 L3*0'] }
  ];

  var GRANDS = [
    { titre: 'Une boucle sans trou', montre: true,
      dire: 'Tourne et pose les fils pour relier la pile à l’ampoule, aller et retour.',
      bravo: 'Circuit fermé ! Le courant sort de la pile, traverse l’ampoule et revient à la pile.',
      plan: ['L1*2 I1 A0   [L2]',
             'I0   .  .    I0',
             'L0   P0 I1*0 L3*0'] },
    { titre: 'L’interrupteur',
      dire: 'Répare le circuit, puis ferme l’interrupteur.',
      bravo: 'Interrupteur ouvert : le chemin est coupé. Interrupteur fermé : le courant passe.',
      plan: ['L1   A0  I1 L2~',
             'I0*1 .   .  S1',
             'L0   I1~ P0 L3*2'] },
    { titre: 'Conducteur ou isolant ?',
      dire: 'Il manque un morceau. Quel objet laisse passer le courant ? Essaie !',
      bravo: 'Les métaux, comme la clé, sont conducteurs. La gomme et la ficelle sont isolantes : elles arrêtent le courant.',
      plan: ['L1 A0       I1 L2',
             'L0 [O0:cle] P0 L3'],
      plus: ['O0:gomme', 'O0:ficelle'] },
    { titre: 'Deux trous à boucher',
      dire: 'Choisis deux objets conducteurs pour fermer le circuit.',
      bravo: 'La pièce de monnaie et la cuillère sont en métal : le courant les traverse. Le liège et la gomme l’arrêtent.',
      plan: ['L1         I1 A0 L2',
             '[O1:piece] .  .  [O1:cuillere]',
             'L0         P0 I1 L3'],
      plus: ['O0:gomme', 'O0:bouchon'] },
    { titre: 'En série',
      dire: 'Pose les fils pour allumer les deux ampoules, l’une derrière l’autre.',
      bravo: 'En série, les ampoules se suivent sur un seul chemin. Elles se partagent l’énergie de la pile : elles brillent moins fort.',
      plan: ['[L1] A0   A0 L2',
             'I0   .    .  I0',
             'L0   I1*0 P0 [L3]'],
      question: { texte: 'On dévisse l’ampoule jaune. Que fait la rouge ?', devisse: 0, reste: false,
        explique: 'En série, il n’y a qu’un seul chemin. Une ampoule en moins, et le circuit est ouvert : tout s’éteint.' } },
    { titre: 'En dérivation',
      dire: 'Pose les fils à trois branches : chaque ampoule doit avoir son propre chemin.',
      bravo: 'En dérivation, chaque ampoule a son propre chemin vers la pile : elles brillent fort toutes les deux.',
      but: { fort: true },
      plan: ['L1   A0 L2',
             '[T0] A0 [T2]',
             'L0   P0 L3*1'],
      question: { texte: 'On dévisse l’ampoule jaune. Que fait la rouge ?', devisse: 0, reste: true,
        explique: 'En dérivation, la rouge garde son propre chemin : elle reste allumée.' } },
    { titre: 'Chacune son interrupteur',
      dire: 'Allume seulement l’ampoule rouge. La jaune doit être éteinte.',
      bravo: 'En dérivation, chaque interrupteur commande sa propre ampoule. C’est comme les lampes de la maison !',
      but: { seules: [1] },
      plan: ['L1  S0x A0 L2',
             'T0~ S0  A0 T2*1',
             'L0  I1  P0 L3'] },
    { titre: 'Le court-circuit',
      dire: 'L’ampoule est éteinte et la pile chauffe ! Trouve le fil qui fait un raccourci.',
      bravo: 'Dans un court-circuit, le courant évite l’ampoule en passant par un simple fil. La pile chauffe : ne le fais jamais en vrai !',
      plan: ['L1~  A0  L2~',
             'T2*0 I1~ T2',
             'L0   P0  L3'] },
    { titre: 'Trois ampoules bien brillantes',
      dire: 'Allume les trois ampoules, et qu’elles brillent fort !',
      bravo: 'Trois branches en dérivation : trois ampoules bien brillantes.',
      but: { fort: true },
      plan: ['L1   I1 A0 L2',
             '[T0] I1 A0 [T2]',
             'T0*1 A0 I1 T2',
             'L0   P0 S0 L3~'] },
    { titre: 'La grande guirlande',
      dire: 'Tout est à réparer : les fils, l’objet conducteur et l’interrupteur. À toi !',
      bravo: 'Boucle fermée, conducteur, interrupteur, dérivation : tu sais tout faire. Le jardin est illuminé !',
      plan: ['L1   A0 I1       I1 L2',
             'T0*3 I1 A0       I1 [T2]',
             'T0   A0 I1       S0 T2*0',
             'L0   P0 [O0:cle] I1 L3'],
      plus: ['O0:gomme', 'O0:bouchon'] }
  ];

  var TYPES = { P: 'pile', A: 'amp', S: 'inter', O: 'objet', V: 'vv', M: 'amp', B: 'amp' };

  function piece(s) {                       // « L2 », « P0 », « S1 », « O0:cle »
    var c = s.charAt(0), r = +s.charAt(1) || 0;
    if (TYPES[c]) {
      var p = { t: TYPES[c], r: r };
      if (c === 'S' || c === 'V') p.ferme = false;
      if (c === 'M') p.g = 'helice'; if (c === 'B') p.g = 'cloche';
      if (c === 'O') p.quoi = s.split(':')[1];
      return p;
    }
    return { t: 'fil', f: c, r: r };
  }
  function copie(p) { var q = {}, k; for (k in p) q[k] = p[k]; return q; }

  // la même case vue dans une glace (gauche et droite échangées) : seuls les coudes, les trois branches et les piles changent de sens
  function reflet(mot) {
    return mot.replace(/([A-Z])(\d)/, function (_, c, r) { return c + (c === 'L' ? 3 - r : c === 'T' || c === 'P' || c === 'V' || c === 'M' ? (6 - r) % 4 : r); })
      .replace(/\*(\d)/, function (_, r) { var c = mot.replace('[', '').charAt(0); return '*' + (c === 'L' ? 3 - r : c === 'T' || c === 'P' ? (6 - r) % 4 : r); });
  }

  // rend { w, h, solution, depart, fentes, tourne, tiroir } : deux grilles de pièces et ce que l'enfant peut bouger
  function lire(defi, miroir) {
    var lignes = defi.plan.map(function (l) { l = l.trim().split(/\s+/); return miroir ? l.reverse().map(reflet) : l; });
    var w = lignes[0].length, h = lignes.length, d = { w: w, h: h, solution: [], depart: [], fentes: [], tourne: [], tiroir: [] }, nb = 0;
    lignes.forEach(function (l, y) {
      if (l.length !== w) throw new Error('ligne ' + y + ' de « ' + defi.titre + ' » : ' + l.length + ' cases au lieu de ' + w);
      l.forEach(function (mot) {
        var sol = null, dep = null, fente = false, tourne = false, m;
        if (mot === '.') { /* vide */ }
        else if ((m = /^\[(.*)\]$/.exec(mot))) { fente = true; if (m[1]) { sol = piece(m[1]); d.tiroir.push(copie(sol)); } }
        else {
          m = /^([A-Z]\d(?::\w+)?)([ofxd]?)(?:\*(\d)|(~))?$/.exec(mot);
          if (!m) throw new Error('case illisible « ' + mot + ' » dans « ' + defi.titre + ' »');
          sol = piece(m[1]); dep = copie(sol);
          if (sol.t === 'inter') { sol.ferme = m[2] === '' || m[2] === 'f'; dep.ferme = m[2] === 'f' || m[2] === 'x'; }
          if (m[2] === 'd') dep.retire = true;
          if (m[3] !== undefined) { tourne = true; dep.r = +m[3]; }
          if (m[4]) tourne = true;
        }
        if (sol && sol.t === 'amp') { sol.c = nb; if (dep) dep.c = nb; nb++; }
        d.solution.push(sol); d.depart.push(dep); d.fentes.push(fente); d.tourne.push(tourne);
      });
    });
    d.tiroir.forEach(function (p) { if (p.t === 'amp') p.c = nb++; });
    (defi.plus || []).forEach(function (s) { d.tiroir.push(piece(s)); });
    return d;
  }

  // les sens de départ possibles d'un fil tournant : tous ceux qui ne sont pas déjà le bon
  function sensFaux(sol) {
    return [0, 1, 2, 3].filter(function (r) { var q = copie(sol); q.r = r; return !Sim.memesPorts(q, sol); });
  }
  // une variante du défi. alea() rend un nombre entre 0 et 1 (Math.random dans le jeu, une suite fixe dans verifier.js).
  // Le départ tiré au sort n'est jamais déjà gagné, et il ne crée (ou n'enlève) jamais de court-circuit par rapport au plan écrit.
  function varie(defi, alea) {
    var d = lire(defi, alea() < 0.5), ref = Sim.simuler(d.w, d.h, d.depart), essai, c, res, k, j, t;
    for (essai = 0; essai < 20; essai++) {
      c = d.depart.map(function (p) { return p ? copie(p) : null; });
      d.tourne.forEach(function (oui, i) {
        if (!oui || Sim.memesPorts(d.depart[i], d.solution[i])) return;      // un fil « ~ » reste bien placé
        var sens = sensFaux(d.solution[i]);
        if (sens.length) c[i].r = sens[Math.floor(alea() * sens.length) % sens.length];
      });
      res = Sim.simuler(d.w, d.h, c);
      if (!Sim.gagne(defi.but, res, c) && res.court === ref.court) { d.depart = c; break; }
    }
    for (k = d.tiroir.length - 1; k > 0; k--) { j = Math.floor(alea() * (k + 1)) % (k + 1); t = d.tiroir[k]; d.tiroir[k] = d.tiroir[j]; d.tiroir[j] = t; }
    return d;
  }

  // le changement dont parle une question : une ampoule dévissée ou une pile retournée ; rend la case touchée (rappeler pour remettre)
  function change(cases, c) {
    var pile = c.retourne !== undefined, l = [];
    cases.forEach(function (p, i) { if (p && p.t === (pile ? 'pile' : 'amp')) l.push(i); });
    var i = l[pile ? c.retourne : c.devisse], p = cases[i];
    if (pile) p.r = (p.r + 2) % 4; else p.retire = !p.retire;
    return i;
  }

  return { change: change, '4': PETITS, '7': GRANDS, lire: lire, varie: varie, reflet: reflet, piece: piece, copie: copie };
});
