// Mission fusée — la série difficile : les calculs (sans 3D) et les questions. outils : ../verifier.js recalcule tout sans navigateur.
// Distances en kilomètres, temps en secondes, vitesses en km/s. La Terre attire vers son centre en 1/r² ; le reste s'en déduit.
export const MU = 398600.44, RAYON = 6371, G_MONDES = { terre: 9.81, mars: 3.71, lune: 1.62, jupiter: 24.79 };
const PI2 = Math.PI * 2;
export const ronde = alt => Math.sqrt(MU / (RAYON + alt));                                   // la vitesse d'une orbite ronde
export const periode = a => PI2 * Math.sqrt(a * a * a / MU);                                 // la durée d'un tour ; a : le demi grand axe, depuis le centre
export const fuite = alt => Math.SQRT2 * ronde(alt);
export const chute = (h, g) => Math.sqrt(2 * h / g);
/** L'orbite d'un engin lancé à l'horizontale, à l'altitude alt, à la vitesse v : altitudes la plus basse et la plus haute, durée du tour. */
export function orbiteDe(alt, v) {
  const r = RAYON + alt, e = v * v / 2 - MU / r;
  if (e >= 0) return { bas: alt, haut: Infinity, tour: Infinity };
  const a = -MU / (2 * e), autre = 2 * a - r - RAYON;
  return { bas: Math.min(alt, autre), haut: Math.max(alt, autre), tour: periode(a), a };
}
/** Le vol, point par point (x, y, à intervalles réguliers), depuis (0, r) vers les x positifs. fin(x, y, t) arrête. */
export function vol(alt, v, duree, n = 700) {
  let x = 0, y = RAYON + alt, vx = v, vy = 0; const pas = duree / n / 12, pts = [[x, y]];
  const acc = () => { const r = Math.hypot(x, y), k = -MU / (r * r * r); return [k * x, k * y]; };
  let a = acc();
  for (let i = 1; i <= n; i++) {
    for (let j = 0; j < 12; j++) {
      x += vx * pas + a[0] * pas * pas / 2; y += vy * pas + a[1] * pas * pas / 2;
      const b = acc(); vx += (a[0] + b[0]) * pas / 2; vy += (a[1] + b[1]) * pas / 2; a = b;
      if (Math.hypot(x, y) < RAYON) { pts.push([x, y]); return { pts, sol: true, t: (i - 1 + j / 12) * duree / n }; }
    }
    pts.push([x, y]);
  }
  return { pts, sol: false, t: duree };
}

// ---- les buts : chacun dit si l'essai convient, et sinon dans quel sens se tromper moins
/** L'orbite ronde à 400 km : jamais sous 100 km (l'air freinerait), jamais au-dessus de 1 000 km. -1 trop lent, 1 trop vite. */
export const jugeRonde = v => { const o = orbiteDe(400, v); return o.bas < 100 ? -1 : o.haut > 1000 ? 1 : 0; };
/** Le relais, à 10 000 km d'altitude : l'orbite doit monter entre 9 000 et 11 000 km. */
export const RELAIS = 10000;
export const jugeRelais = v => { const o = orbiteDe(400, v); return o.haut < 9000 ? -1 : o.haut > 11000 ? 1 : 0; };
/** Partir pour toujours, sans gaspiller : la vitesse de libération, à 0,3 km/s près. */
export const jugeFuite = v => { const f = fuite(400); return v < f ? -1 : v > f + .35 ? 1 : 0; };
/** Le satellite qui reste au-dessus de la même antenne : un tour en 24 h (à une heure près, la Terre tourne en 23 h 56). */
export const JOUR = 86164;
export const jugeFixe = alt => { const t = periode(RAYON + alt); return t < JOUR - 3600 ? -1 : t > JOUR + 3600 ? 1 : 0; };
/** Le deuxième coup de moteur, tout en haut de l'orbite allongée : l'orbite devient ronde. */
export const vHaut = () => Math.sqrt(2 * MU * (1 / (RAYON + RELAIS) - 1 / (2 * RAYON + RELAIS + 400)));
export const jugeArrondi = dv => { const o = orbiteDe(RELAIS, vHaut() + dv); return o.bas < 8500 ? -1 : o.haut > 12000 ? 1 : 0; };
/** La station vole devant, à 2 000 km d'altitude, avec AVANCE degrés d'avance. On freine de dv (m/s ; négatif : on accélère), on fait un tour :
 *  combien de degrés la station a-t-elle encore d'avance ? */
export const AVANCE = 20, STATION = 2000;
export const retard = dv => { const T = periode(RAYON + STATION), t = orbiteDe(STATION, ronde(STATION) - dv / 1000).tour; return AVANCE - (T - t) / T * 360; };
export const jugeRattrape = dv => { const e = retard(dv); return e > 3 ? -1 : e < -3 ? 1 : 0; };
/** Le voyage vers la Lune : l'orbite très allongée, partie de 400 km, qui coupe le chemin de la Lune trois jours plus tard. */
export const LUNE = 384400, VOYAGE = 3, PAR_JOUR = 360 / 27.32;
function kepler(a, e, r) { const E = Math.acos((1 - r / a) / e); return Math.sqrt(a * a * a / MU) * (E - e * Math.sin(E)); }
export function versLune(n = 500) {
  const rp = RAYON + 400; let bas = (rp + LUNE) / 2 * 1.0001, haut = 5e6;
  for (let i = 0; i < 80; i++) { const a = (bas + haut) / 2; if (kepler(a, 1 - rp / a, LUNE) > VOYAGE * 86400) bas = a; else haut = a; }
  const a = (bas + haut) / 2, e = 1 - rp / a, fin = Math.acos((1 - LUNE / a) / e), nn = Math.sqrt(a * a * a / MU), pts = [];
  for (let i = 0; i <= n; i++) {
    const m = VOYAGE * 86400 * i / n / nn; let E = Math.min(fin, Math.cbrt(6 * m) || 0);
    for (let k = 0; k < 40; k++) E -= (E - e * Math.sin(E) - m) / (1 - e * Math.cos(E));
    pts.push([a * (Math.cos(E) - e), a * Math.sqrt(1 - e * e) * Math.sin(E)]);
  }
  return { pts, v: Math.sqrt(MU * (2 / rp - 1 / a)), jours: kepler(a, e, LUNE) / 86400 };
}
export const jugeLune = avance => { const e = avance - VOYAGE * PAR_JOUR; return e < -5 ? -1 : e > 5 ? 1 : 0; };

// ---- les questions (la bonne réponse porte ok ; chaque erreur a son explication)
export const QUESTIONS = {
  vitesse: { q: 'Sur Terre, sans air pour la freiner, une bille qui tombe gagne environ 10 m/s chaque seconde. À quelle vitesse va-t-elle après 3 secondes ?',
    c: [{ t: '30 m/s', ok: true }, { t: '10 m/s', aide: '10 m/s, c’est après une seule seconde. Elle continue d’accélérer !' }, { t: '13 m/s', aide: 'Elle gagne 10 m/s à chaque seconde : 10, puis encore 10, puis encore 10.' }],
    r: '3 × 10 = 30 m/s, plus de 100 km/h ! Tant qu’elle tombe, la vitesse augmente. C’est ça, la gravité : elle accélère les choses.' },
  boulet: { q: 'Sur la Lune, il n’y a pas d’air. On lâche en même temps une petite bille de 1 kg et un boulet de 10 kg. Lequel arrive en premier ?',
    c: [{ t: 'Les deux ensemble', ok: true }, { t: 'Le boulet de 10 kg', aide: 'Il est attiré dix fois plus fort, c’est vrai. Mais il est aussi dix fois plus difficile à mettre en mouvement !' }, { t: 'La petite bille', aide: 'Être légère ne la fait pas tomber plus vite. Regarde ce que chacune gagne et perd…' }],
    r: 'Ensemble ! En 1971, l’astronaute David Scott a lâché un marteau et une plume sur la Lune : ils ont touché le sol au même moment.' },
  jupiter: { q: 'Au sommet des nuages de Jupiter, tout pèse 2,5 fois plus que sur Terre. Un sac qui pèse 20 kg sur ta balance, combien afficherait-elle là-bas ?',
    c: [{ t: '50 kg', ok: true }, { t: '8 kg', aide: 'Tu as divisé. Jupiter est énorme : elle attire plus fort, pas moins fort.' }, { t: '22,5 kg', aide: '2,5 fois plus, ce n’est pas 2,5 de plus : il faut multiplier.' }],
    r: '20 × 2,5 = 50 kg. Le sac n’a pas changé : c’est la planète qui tire plus fort. Le poids dépend de l’endroit, la masse non.' },
  carre: { q: 'Deux fois plus loin du centre de la Terre, elle attire 2 × 2 = 4 fois moins fort. Et trois fois plus loin ?',
    c: [{ t: '9 fois moins fort', ok: true }, { t: '6 fois moins fort', aide: 'Regarde l’exemple : on multiplie la distance par elle-même. Pour 2, c’est 2 × 2. Pour 3, c’est…' }, { t: '3 fois moins fort', aide: 'Ça baisse plus vite que ça : pour 2, c’était déjà 4 fois moins.' }],
    r: '3 × 3 = 9 fois moins. La gravité s’affaiblit vite avec la distance, mais elle ne s’arrête jamais tout à fait.' },
  huit: { q: 'Un satellite fait un tour en 2 heures. Un autre, 4 fois plus loin du centre de la Terre, met 8 fois plus de temps. Combien de tours fait-il en 48 heures ?',
    c: [{ t: '3 tours', ok: true }, { t: '24 tours', aide: 'Ça, c’est pour le premier satellite. L’autre met 8 fois plus de temps pour un tour.' }, { t: '6 tours', aide: 'Son tour dure 8 fois 2 heures. Combien de fois cela tient-il dans 48 heures ?' }],
    r: '8 × 2 = 16 heures pour un tour, et 48 ÷ 16 = 3. Plus loin, le chemin est plus long, et en plus on y va moins vite.' },
  retombe: { q: 'Moteur coupé, la capsule arrive tout en haut. Si on ne fait plus rien, que va-t-elle faire ?',
    c: [{ t: 'Redescendre jusqu’à 400 km, puis remonter', ok: true }, { t: 'Rester là-haut', aide: 'Elle y passe trop lentement pour y rester : la Terre l’attire et la fait redescendre.' }, { t: 'Tomber sur la Terre', aide: 'Elle va redescendre, oui. Mais elle a assez d’élan pour repasser là d’où elle vient, à 400 km.' }],
    r: 'Son orbite est une ellipse, un cercle allongé : elle repasse toujours par les mêmes points. Pour rester en haut, il faut un deuxième coup de moteur.' },
  paradoxe: { q: 'En bas, la capsule allait à 7,7 km/s. Tu as allumé le moteur deux fois pour accélérer. À quelle vitesse va-t-elle maintenant, tout en haut ?',
    c: [{ t: '4,9 km/s', ok: true }, { t: '7,7 km/s', aide: 'Non : en montant, elle a perdu de la vitesse, comme une balle que tu lances en l’air.' }, { t: '10,3 km/s', aide: 'Ce serait la somme de tout. Mais en montant, la capsule ralentit, comme une balle lancée en l’air.' }],
    r: '4,9 km/s seulement ! L’élan des moteurs a servi à monter. Plus une orbite est haute, plus on y vole lentement.' },
  rester: { q: 'Te voilà à côté de la station, mais ton orbite plonge encore vers le bas. Que faire pour rester avec elle ?',
    c: [{ t: 'Réaccélérer d’autant que tu avais freiné', ok: true }, { t: 'Freiner encore un peu', aide: 'Tu plongerais encore plus bas, et tu la dépasserais au tour suivant.' }, { t: 'Rien du tout', aide: 'Au tour suivant, tu repasserais devant elle : ton tour est plus court que le sien.' }],
    r: 'Oui ! Même endroit, même vitesse : tu suis alors exactement la même orbite. Les capsules rejoignent vraiment la station de cette façon.' },
  arrivee: { q: 'La capsule arrive près de la Lune. Comment faire pour rester en orbite autour d’elle ?',
    c: [{ t: 'Allumer le moteur vers l’avant pour freiner', ok: true }, { t: 'Accélérer', aide: 'Tu passerais encore plus vite : la Lune n’aurait pas le temps de te retenir.' }, { t: 'Ne rien faire, la Lune nous attrape', aide: 'La Lune courbe ton chemin, mais tu arrives trop vite : tu repartirais de l’autre côté.' }],
    r: 'Oui, freiner ! C’est ce qu’a fait Apollo 11, derrière la Lune, sans pouvoir parler à la Terre. Sinon, la capsule contourne la Lune et repart.' }
};
