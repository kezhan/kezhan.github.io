// La planche que l'on lève (lois-pente.js), refaite par les forces, pas à pas. verifier.js l'appelle : preuvesPente(ok).
// Ce qui est prouvé : le poids s'annule, à toutes les hauteurs ; la pile de trois briques glisse avant de basculer ; il faut plus de livres sur le tissu ; les livres du jeu touchent bien la planche, et elle ne traverse pas la pile.
// Ce qui ne l'est pas, et que le jeu n'annonce pas : ce que retient la vraie planche de l'enfant.
'use strict';
module.exports = ok => {
  const L = global.LoisPente;
  for (const sol of ['lisse', 'tissu']) {
    const N = L.livres(sol); ok(N > L.DEPART[sol] + 2 && N <= L.MAX, sol + ' : ' + N + ' livres, après au moins trois essais');
    for (let n = 0; n <= L.MAX; n++) for (const p of [0.5, 1, 3, 20, 700]) { const a = Math.atan2(n * L.LIVRE, L.BASE), pousse = p * Math.sin(a), appui = p * Math.cos(a); ok((pousse > appui * L.RETIENT[sol]) === L.glisse(n, p, sol) && L.glisse(n, p, sol) === n >= N, sol + ', ' + n + ' livres, poids ' + p); }
    // trois briques de 9,6 mm, posées dans leur longueur (32 mm) : elles basculent quand la verticale de leur milieu sort du pied
    ok(L.pente(N) < 32 / (3 * 9.6) - 0.3, 'la pile glisse bien avant de basculer');
  }
  ok(L.livres('tissu') > L.livres('lisse') + 2 && L.livres('tissu') < 12, 'le tissu retient plus'); ok(L.LONG * Math.cos(L.angle(L.MAX)) > L.BASE + 0.3, 'la planche dépasse toujours un peu du bord des livres, même tout en haut');
  ok(L.nombre(30, 100) === 0.3 && L.nombre(20, 50) === 0.4 && L.nombre(20, 60) === 0.33, 'les nombres dits');
};
