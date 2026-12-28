// Un objet gagné (essayé dans objets.html, ou touché dans Académia) sert au combat : un seul à la fois, une fois par combat.
// Son pouvoir vient de ce qu'il fait dans la vraie vie ; plus la lignée avance vers son but, plus il est fort. Pour le sortir, une question sur l'objet.
//   FAIT[lignée] : [pouvoir, valeur par étape, pourquoi]. Pouvoirs : ceux des trésors (../tresors.js) ; un indice sert deux fois à partir de la troisième étape.
window.ObjetsPouvoirs = (function () {
  'use strict';
  const A = window.Album, suite = (a, b) => [0, 1, 2, 3, 4].map(i => a + b * i), FAIT = {
    calculer: ['elan', suite(150, 100), 'Il compte avec toi : ta frappe grandit.'],
    peser: ['bouclier', suite(200, 100), 'Il remet l’équilibre : le coup pèse moins lourd.'],
    temps: ['energie', [1, 1, 2, 2, 3], 'Il te donne du temps pour reprendre des forces.'],
    lumiere: ['indice', suite(0, 0), 'Il éclaire : on y voit plus clair.'],
    algebre: ['bouclier', suite(200, 100), 'Un geste peut en défaire un autre.'],
    petit: ['indice', suite(0, 0), 'Il montre le détail qui aide.'],
    orienter: ['bouclier', suite(200, 100), 'Il montre un autre chemin : le coup te manque presque.'],
    naviguer: ['soin', suite(200, 100), 'Il te porte pendant que tu te reposes.'],
    ecrire: ['elan', suite(150, 100), 'Un mot bien écrit a de la force.'],
    loin: ['indice', suite(0, 0), 'Il voit venir la réponse de loin.'],
    moteur: ['energie', [1, 1, 2, 2, 3], 'Il fait tourner la roue : voilà de l’énergie.'],
    musique: ['soin', suite(200, 100), 'La musique repose.'],
    voler: ['bouclier', suite(200, 100), 'Tu montes : le coup passe en dessous.'],
    terre: ['elan', suite(150, 100), 'Il prend de la vitesse.']
  };
  const TOUS = OBJETS.flatMap(l => l.etapes.map((e, i) => ({ id: e.id, nom: e.nom, i, l, e }))), un = id => TOUS.find(x => x.id === id);
  const a = id => { const v = A.lire(), oui = o => !!o && typeof o === 'object' && +o[id] > 0; return oui(v.objets) || oui(v.trouves); };
  const siens = () => TOUS.filter(x => a(x.id));
  // l'objet comme un trésor du sac
  function tresor(id) {
    const x = un(id), f = x && FAIT[x.l.id]; if (!f) return null; const fois = f[0] === 'indice' && x.i > 1 ? 2 : 1;
    return { id, nom: x.nom, pouvoir: f[0], combien: f[1][x.i], fois, dit: f[2], svg: '<img class="tresor" src="images/objet-' + id + '.webp" alt="">', effet: Tresors.effet(f[0], f[1][x.i]) + (fois > 1 ? ', ' + fois + ' fois' : '') };
  }
  // une question sur lui, ou sur un objet déjà gagné de sa lignée ; pas deux fois la même dans un combat
  function question(id, posees) {
    const x = un(id), l = siens().filter(y => y.l === x.l), libres = l.filter(y => !posees.includes('o:' + y.id)), y = A.melange(libres.length ? libres : [x])[0]; posees.push('o:' + y.id);
    return { titre: y.nom, texte: y.e.q[0], bonne: y.e.q[1], fausses: [y.e.q[2], y.e.q[3]], apres: y.e.q[4] };
  }
  const moitie = o => o.pouvoir === 'energie' ? 1 : Math.ceil(o.combien / 100) * 50;
  // celui que l'on propose : le plus avancé dans sa lignée
  const conseil = () => { const l = siens().sort((p, q) => q.i - p.i); return l[0] ? l[0].id : null; };
  return { FAIT, siens, a, tresor, question, moitie, conseil };
})();
