/* The side of the road. THE ONLY PLACE that reads `gauche` from villes/ID.js: every other file asks here, none looks at the city itself (ticket GR71).
 *   cote.ville(VILLES[id])   said once when a city opens (jeu.js, before anything of the city is built) ; the tools without a screen say it themselves
 *   cote.k        1 where one drives on the right, -1 on the left. « Metres to the right » times k are « metres towards one's own kerb »:
 *                 the lane, the signs, the stop lines, the parked cars, the bicycle one passes, the wrong side of the street all count towards the kerb, so the same code serves both sides.
 *   cote.gauche   true where one drives on the left
 *   cote.bord(c)  for somebody who looks towards c: the unit vector [x, z] towards the kerb of their side
 *   cote.volant   where the driver sits in the frame of a car (x to the left): 1 on the left seat, -1 on the right seat
 *   cote.double   the indicator one puts on to pass a bicycle: 'g' or 'd'
 *   cote.dabord   the hand one looks to first before crossing on foot: 'gauche' where cars drive on the right, 'droite' where they drive on the left */
let k = 1; const force = typeof location !== 'undefined' && (/[?&]cote=(gauche|droite)\b/.exec(location.search) || [])[1];      // for the robots only: ?cote=gauche drives a city on the other side
export const cote = {
  ville(v) { k = (force ? force === 'gauche' : v && v.gauche) ? -1 : 1; return k; },
  get k() { return k; }, get gauche() { return k < 0; }, get volant() { return k; }, get double() { return k < 0 ? 'd' : 'g'; }, get dabord() { return k < 0 ? 'droite' : 'gauche'; },
  bord: c => [-Math.cos(c) * k, Math.sin(c) * k]
};
