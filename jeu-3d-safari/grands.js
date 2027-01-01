// Le grand safari — « Les grandes enquêtes » : la série difficile (9). Dix missions, quatre familles : compter, mesurer, suivre, relier.
// Ici, rien que des données : aucun écran, aucune 3D. releves.js dessine la scène, enquetes.js pose les questions, ../verifier.js refait tous les comptes.
// Une mission : tours(n, al) → une liste de tours ; n = le niveau, de 1 à 4 ; al() = un nombre au hasard entre 0 et 1.
// Un tour : { t, dit, scene, aide, fait, d (ce qu'il faut au vérificateur pour recompter) } et selon t :
//   calcul : bon, unite, lignes, pieges, virgule    choix : rep [[texte, pourquoi non (vide = la bonne)]], libre (toutes les réponses se valent)
//   ordre : ordre [id…]    route : un chemin à tracer sur les lignes    barres : heures, bon [nombre…]
// Une scène : tout en mètres vrais, vue du ciel ; u vers la droite, v vers le bas, (0, 0) au milieu. Les nombres de bêtes sont des exemples, et le jeu le dit.
const NB = '\u00a0';
export const nb = n => String(n).replace('.', ',').replace(/\B(?=(\d{3})+(?!\d))/g, NB);
const ent = (al, a, b) => a + Math.floor(al() * (b - a + 1)), un = (al, l) => l[ent(al, 0, l.length - 1)];
const melange = (al, l) => { l = l.slice(); for (let i = l.length - 1; i > 0; i--) { const j = ent(al, 0, i);[l[i], l[j]] = [l[j], l[i]]; } return l; };
const essaie = f => { for (let i = 0; i < 20000; i++) { const r = f(); if (r) return r; } throw new Error('aucun tirage ne convient'); };
function calcul(d, dit, scene, lignes, bon, unite, aide, fait, pieges = {}, plus = {}) {
  const p = {}; for (const k in pieges) if (+k > 0 && +k !== bon) p[k] = pieges[k];
  return { t: 'calcul', d, dit, scene, lignes, bon, unite, aide, fait, pieges: p, ...plus };
}
const choix = (d, dit, scene, rep, fait, plus = {}) => ({ t: 'choix', d, dit, scene, rep, fait, ...plus });

export const FAMILLES = [
  { id: 'compter', mot: 'Compter', c: '#d8563c' }, { id: 'mesurer', mot: 'Mesurer', c: '#2f7f86' },
  { id: 'suivre', mot: 'Suivre', c: '#8a5a1c' }, { id: 'relier', mot: 'Relier', c: '#3f7f3a' }
];

// ------------------------------------------------------------------ poser des bêtes sans qu'elles se touchent
/** n bêtes dans un carré de côté c centré en (u, v) : neuf places un peu bougées, jamais à cheval sur une ligne. */
function carre(al, id, n, u, v, c) {
  const p = c / 2 - 1.35, L = []; for (let i = 0; i < 9; i++) L.push([(i % 3 - 1) * p, (Math.floor(i / 3) - 1) * p]);
  return melange(al, L).slice(0, n).map(([a, b]) => ({ id, u: u + a * .96 + (al() - .5) * .3, v: v + b * .96 + (al() - .5) * .3, r: (al() < .5 ? 0 : Math.PI) + (al() - .5) * .9 }));
}
/** n bêtes en liberté : au moins « ecart » mètres entre deux, et là où ok(u, v) le permet. */
export function libres(al, id, n, ecart, W, H, ok = () => true, deja = []) {
  const L = []; let k = 0;
  while (L.length < n && k++ < 6000) { const u = (al() - .5) * W, v = (al() - .5) * H; if (ok(u, v) && L.concat(deja).every(b => Math.hypot(b.u - u, b.v - v) > (k > 4000 ? ecart * .8 : ecart))) L.push({ id, u, v, r: al() * 6.283 }); }
  if (L.length < n) throw new Error('pas assez de place pour ' + n + ' ' + id); return L;
}
export const centre = (g, i) => [(i % g.cols - (g.cols - 1) / 2) * g.cote, (Math.floor(i / g.cols) - (g.rangs - 1) / 2) * g.cote];

// ------------------------------------------------------------------ 1. le troupeau : compter un morceau pour estimer le tout
function troupeau(n, al) {
  const g = n === 1 ? { cols: 4, rangs: 3, cote: 10 } : { cols: 5, rangs: 4, cote: 8 }, N = g.cols * g.rangs, k = [2, 2, 3, 4][n - 1];
  const t = essaie(() => {
    const c = Array.from({ length: N }, () => ent(al, 1, n === 1 ? 7 : 9)), total = c.reduce((a, b) => a + b), L = melange(al, c.map((_, i) => i)), seul = L[0], plus = L.slice(1, 1 + k);
    const s = plus.reduce((a, i) => a + c[i], 0), e1 = c[seul] * N, e2 = s / k * N; if (s % k || c[seul] < 2) return 0;
    return Math.abs(e1 - total) > total * .3 && Math.abs(e2 - total) < total * .12 && e2 !== total ? { c, total, seul, plus, s, e1, e2 } : 0;
  });
  const betes = t.c.flatMap((m, i) => carre(al, 'zebre', m, ...centre(g, i), g.cote)), scene = clair => ({ lieu: 'plaine', grille: g, clair, betes }), m = t.s / k;
  const T = [
    calcul({ k: 'un', g, N, seul: t.seul }, 'Trop de zèbres pour les compter un par un ! Un carré est tiré au sort : compte ses zèbres. S’il y en avait autant partout, combien y en aurait-il ?', scene([t.seul]), [['carrés en tout', nb(N)]], t.e1, 'zèbres',
      'Touche le carré clair pour t’approcher, compte, puis multiplie par ' + N + '.', t.c[t.seul] + ' × ' + N + ' = ' + nb(t.e1) + '. C’est une estimation. Mais ce carré ressemble-t-il aux autres ?', { [t.c[t.seul]]: 'Ça, c’est le nombre de zèbres d’un seul carré. Il y a ' + N + ' carrés.' }),
    calcul({ k: 'plusieurs', g, N, plus: t.plus }, 'Cette fois, ' + k + ' carrés sont tirés au sort. Combien de zèbres par carré en moyenne ? Et alors, combien en tout ?', scene(t.plus), [['carrés comptés', nb(k)], ['carrés en tout', nb(N)]], t.e2, 'zèbres',
      'Additionne les ' + k + ' carrés et divise par ' + k + ' : c’est la moyenne. Puis multiplie par ' + N + '.', t.s + ' ÷ ' + k + ' = ' + m + ', puis ' + m + ' × ' + N + ' = ' + nb(t.e2) + '. Il y a en vrai ' + nb(t.total) + ' zèbres. Avec un seul carré, on disait ' + nb(t.e1) + '.',
      { [t.s]: 'C’est le total des carrés comptés. Il en reste beaucoup d’autres !', [m]: 'C’est la moyenne d’un carré. Combien pour les ' + N + ' carrés ?', [t.s * N]: 'Tu as oublié de diviser par ' + k + ' pour avoir la moyenne.' })
  ];
  if (n >= 3) T.push(calcul({ k: 'ecart', e: t.e2, total: t.total }, 'Ton estimation : ' + nb(t.e2) + ' zèbres. Le vrai nombre : ' + nb(t.total) + '. De combien t’es-tu trompé ?', scene(t.plus), [], Math.abs(t.e2 - t.total), 'zèbres', 'Cherche l’écart entre les deux nombres.',
    'L’écart est de ' + Math.abs(t.e2 - t.total) + ' sur ' + nb(t.total) + '. Une estimation n’est jamais exacte, et ce n’est pas grave : on sait de combien elle peut se tromper.'));
  T.push(choix({ k: 'methode' }, 'Comment choisir les carrés pour bien estimer un troupeau ?', scene([]), [['En tirer plusieurs au sort, un peu partout', ''], ['Prendre celui où il y a le plus de zèbres', 'On croirait alors qu’il y a des zèbres serrés partout : beaucoup trop !'], ['Prendre le plus facile à voir', 'Le plus facile à voir n’est pas forcément comme les autres. Le hasard, lui, ne triche pas.']],
    'Oui ! Plusieurs carrés au hasard : les trop pleins et les trop vides se compensent.'));
  return T;
}

// ------------------------------------------------------------------ 2. déjà vus : marquer et revoir
function dejavus(n, al) {
  const [r, f, M] = essaie(() => { const r = n === 1 ? ent(al, 3, 5) : n === 4 ? un(al, [4, 6]) : ent(al, 2, 4), f = n === 1 ? 2 : n === 2 ? un(al, [3, 4]) : n === 3 ? un(al, [4, 5]) : 2.5, M = [10, 12, 15, 18, 20, 24, 30, 36, 40, 50][ent(al, n === 1 ? 0 : 2, n < 3 ? 6 : 9)]; return r * f <= 20 && Number.isInteger(M * f) && M > r && [r, f, M]; });
  const C = r * f, betes = libres(al, 'zebre', C, 4.1, 34, 26, (u, v) => !(Math.abs(u + 4.4) < 4.4 && Math.abs(v - 4) < 3)).map((b, i) => ({ ...b, marque: i < r })), s = { lieu: 'troupe', betes }, total = M * f;
  const frac = f === 2.5 ? '2 sur 5' : '1 sur ' + f;
  return [
    calcul({ k: 'revus', r }, 'Hier, tu as photographié ' + M + ' zèbres. Aujourd’hui, en voici d’autres… et certains étaient déjà sur tes photos : leurs rayures sont entourées. Combien en revois-tu ?', s, [['photographiés hier', nb(M)]], r, 'zèbres', 'Compte seulement les zèbres entourés d’orange.', 'Tu en revois ' + r + ' sur ' + C + '. Chaque zèbre a ses rayures à lui : pas besoin de l’attraper pour le reconnaître.', { [C]: 'Ce sont tous les zèbres d’aujourd’hui. Lesquels sont entourés ?' }),
    choix({ k: 'part', r, C }, 'Quelle part des zèbres d’aujourd’hui avais-tu déjà vue hier ?', s, melange(al, [[frac, ''], ['1 sur ' + (f === 2.5 ? 4 : f + 1), 'Compte tous les zèbres d’aujourd’hui, puis partage-les en groupes égaux.'], [f === 2.5 ? '3 sur 5' : '1 sur ' + (f + 3), 'Compte les entourés, puis tous les zèbres. Combien de fois les uns dans les autres ?']]), r + ' sur ' + C + ', c’est ' + frac + '.'),
    calcul({ k: 'total', r, C, M }, 'Voici l’astuce : si tu revois ' + frac + ' aujourd’hui, c’est que tes photos d’hier montraient à peu près ' + frac + ' du troupeau. Combien de zèbres en tout ?', s, [['photographiés hier', nb(M)], ['vus aujourd’hui', nb(C)], ['déjà vus', nb(r)]], total, 'zèbres', f === 2.5 ? M + ' zèbres, ce sont 2 parts sur 5. Cherche d’abord 1 part.' : M + ' zèbres, c’est une part. Il y a ' + f + ' parts.', f === 2.5 ? M + ' ÷ 2 = ' + M / 2 + ', puis ' + M / 2 + ' × 5 = ' + total + '. Environ ' + total + ' zèbres, sans les voir tous !' : M + ' × ' + f + ' = ' + total + '. Environ ' + total + ' zèbres, sans les voir tous !', { [M + C]: 'Attention : certains zèbres seraient comptés deux fois.', [M + C - r]: 'Ce sont les zèbres que tu as vus. Mais il y en a d’autres, jamais photographiés !' }),
    choix({ k: 'sens' }, 'Un autre jour, tu ne revois presque aucun zèbre de la veille. Qu’est-ce que cela raconte ?', s, [['Le troupeau est sans doute très grand', ''], ['Le troupeau est sans doute tout petit', 'Dans un petit troupeau, on retombe vite sur les mêmes zèbres.'], ['Les zèbres ont changé de rayures', 'Les rayures d’un zèbre ne changent pas en une nuit.']], 'Oui ! Plus on voit de nouvelles têtes, plus le troupeau est grand.')
  ];
}

// ------------------------------------------------------------------ 3. la soif : compter deux sortes, puis deux étapes de calcul
export const MARE = { u: 7, v: -5, R: 7 };                     // la mare de la savane, dans la vue « mare » (voir LIEUX, releves.js)
const horsEau = (u, v) => Math.hypot(u - MARE.u, v - MARE.v) > MARE.R + 1.6 && v > -7;
function soif(n, al) {
  const A = n === 1 ? 200 : 150, J = n === 1 ? 100 : 50, [a, j, jours] = essaie(() => { const a = ent(al, 2, n < 3 ? 4 : 6), j = ent(al, 2, n < 3 ? 4 : 5), x = ent(al, 3, n < 3 ? 6 : 12); return a !== j && [a, j, x]; });
  const grands = libres(al, 'elephant', a, 5.4, 32, 23, horsEau), betes = grands.concat(libres(al, 'elephanteau', j, 3.6, 33, 24, horsEau, grands)), s = { lieu: 'mare', betes }, jour = a * A + j * J, V = jour * jours, k = ent(al, 2, 4), sem = k * A * 7;
  const L = [['un adulte, par jour', A + NB + 'L'], ['un jeune, par jour', J + NB + 'L']];
  return [
    calcul({ k: 'jour', a, j, A, J }, 'Les éléphants ont soif. Compte les adultes et les jeunes. Combien de litres boivent-ils tous ensemble en un jour ?', s, L, jour, 'L', 'D’abord les adultes, puis les jeunes, et enfin les deux ensemble.', a + ' × ' + A + ' + ' + j + ' × ' + J + ' = ' + nb(jour) + '. ' + nb(jour) + ' litres par jour !', { [a * A]: 'Ce sont les adultes. Et les jeunes ?', [j * J]: 'Ce sont les jeunes. Et les adultes ?', [(a + j) * A]: 'Les jeunes boivent moins que les adultes.', [a * J + j * A]: 'Tu as échangé les adultes et les jeunes.' }),
    calcul({ k: 'duree', V, jour, a, j, A, J }, 'Il ne pleut plus. Il reste ' + nb(V) + ' litres dans la mare. Pendant combien de jours cette famille peut-elle boire ?', s, [['en un jour', nb(jour) + NB + 'L'], ['dans la mare', nb(V) + NB + 'L']], jours, 'jours', 'Combien de fois ' + nb(jour) + ' dans ' + nb(V) + ' ?', nb(V) + ' ÷ ' + nb(jour) + ' = ' + jours + '. Et encore : le soleil en boit aussi, l’eau s’évapore.'),
    calcul({ k: 'semaine', x: k, A }, k + ' autres adultes arrivent. Combien de litres de plus faudra-t-il pour une semaine ?', s, [L[0]], sem, 'L', 'Calcule pour un jour, puis pour 7 jours.', k + ' × ' + A + ' = ' + nb(k * A) + ' par jour, et ' + nb(k * A) + ' × 7 = ' + nb(sem) + ' litres par semaine.', { [k * A]: 'C’est pour un seul jour. Une semaine, c’est 7 jours.', [A * 7]: 'C’est pour un seul éléphant.' })
  ];
}

// ------------------------------------------------------------------ 4. la carte : une échelle, un chemin, une durée
const COLS = 6, RANGS = 5, OASIS = [4, 1];                      // les croisements de la grille : 6 sur 5, tous les 8 mètres
/** Un plus court chemin d'un croisement à l'autre, en suivant les lignes et en évitant les croisements fermés : la liste des croisements, ou null. */
export function parcours(de, a, fermes, cols = COLS, rangs = RANGS) {
  const c = (x, y) => y * cols + x, non = new Set(fermes.map(([x, y]) => c(x, y))), d = { [c(...de)]: null }, file = [de];
  while (file.length) { let [x, y] = file.shift(); if (x === a[0] && y === a[1]) { const l = []; for (let q = [x, y]; q; q = d[c(...q)]) l.unshift(q); return l; } for (const [i, j] of [[1, 0], [-1, 0], [0, 1], [0, -1]]) { const X = x + i, Y = y + j; if (X < 0 || Y < 0 || X >= cols || Y >= rangs || non.has(c(X, Y)) || c(X, Y) in d) continue; d[c(X, Y)] = [x, y]; file.push([X, Y]); } }
  return null;
}
export const court = (...x) => { const l = parcours(...x); return l ? l.length - 1 : Infinity; };
function carte(n, al) {
  const t = essaie(() => {
    const pt = () => [ent(al, 0, COLS - 1), ent(al, 0, RANGS - 1)], camp = pt(), puits = pt(), fermes = n === 1 ? [] : Array.from({ length: n + 1 }, pt), cle = p => p.join(), pris = [camp, puits, OASIS].map(cle);
    if (new Set(pris).size < 3 || fermes.some(p => pris.includes(cle(p)) || p[0] > 2 && p[1] < 2) || new Set(fermes.map(cle)).size < fermes.length) return 0;
    if (court(camp, puits, [...fermes, OASIS]) > court(camp, puits, fermes)) return 0;      // jamais par l'oasis avant le puits
    const L = court(camp, puits, fermes) + court(puits, OASIS, fermes), droit = court(camp, puits, []) + court(puits, OASIS, []), e = un(al, [[2, 4], [2, 4, 6], [4, 6, 8], [6, 8]][n - 1]), km = L * e;
    return L >= 5 && L <= 11 && km % 4 === 0 && (n < 3 ? km <= 40 : km >= 28 && L > droit) ? { camp, puits, fermes, L, e, km } : 0;
  });
  const s = { lieu: 'dunes', grille: { cols: COLS - 1, rangs: RANGS - 1, cote: 8 }, carte: { camp: t.camp, puits: t.puits, oasis: OASIS, fermes: t.fermes } }, h = t.km / 4, cm = un(al, [3, 5, 7, 9]), R = { ...s, trajet: true };
  const T = [
    { t: 'route', d: { k: 'route' }, scene: s, bon: t.L, lignes: [], dit: 'Voici la maquette du désert. Trace le chemin le plus court du camp à l’oasis, en passant par le puits. On suit les lignes.' + (n > 1 ? ' Les croix, c’est du sable trop mou.' : ''), aide: 'Touche les croisements un par un. Va d’abord au puits, puis à l’oasis, sans détour.', fait: t.L + ' côtés de carreau : on ne peut pas faire plus court.' },
    calcul({ k: 'km', L: t.L, e: t.e }, 'Sur cette maquette, un côté de carreau vaut ' + t.e + ' km dans la réalité. Quelle longueur fait ton chemin ?', R, [['ton chemin', t.L + NB + 'côtés'], ['un côté', t.e + NB + 'km']], t.km, 'km', 'Chaque côté de carreau compte pour ' + t.e + ' km.', t.L + ' × ' + t.e + ' = ' + t.km + ' km. L’échelle dit combien vaut un petit morceau de carte en vrai.', { [t.L + t.e]: 'Chaque côté vaut ' + t.e + ' km : il faut multiplier.' }),
    calcul({ k: 'heures', km: t.km, n }, n < 3 ? 'Une caravane de dromadaires avance à 4 km par heure. Combien d’heures de marche ?' : 'Une caravane de dromadaires avance à 4 km par heure, et marche 5 heures par jour. Combien de kilomètres lui reste-t-il après le premier jour ?', R, [['ton chemin', t.km + NB + 'km'], ['en une heure', '4' + NB + 'km']], n < 3 ? h : t.km - 20, n < 3 ? 'heures' : 'km', n < 3 ? 'Combien de fois 4 km dans ' + t.km + ' km ?' : 'Combien de kilomètres en 5 heures ?', n < 3 ? t.km + ' ÷ 4 = ' + h + '. ' + h + ' heures, au pas tranquille d’un marcheur.' : 'En un jour : 4 × 5 = 20 km. Il reste ' + (t.km - 20) + ' km.', { 20: 'C’est la distance du premier jour. Que reste-t-il ?' })
  ];
  if (n > 1) T.push(calcul({ k: 'papier', e: t.e, cm }, 'Sur la carte en papier du guide, ce côté de ' + t.e + ' km mesure 2 cm. Deux puits sont à ' + cm + ' cm l’un de l’autre. Quelle est la vraie distance ?', s, [['2 cm', t.e + NB + 'km'], [cm + ' cm', '?']], t.e / 2 * cm, 'km', 'Cherche d’abord combien vaut 1 cm.', '1 cm vaut ' + t.e / 2 + ' km, donc ' + cm + ' cm valent ' + t.e / 2 * cm + ' km.', { [t.e * cm]: 'Ce sont 2 cm qui valent ' + t.e + ' km, pas 1 cm.' }));
  return T;
}

// ------------------------------------------------------------------ 5. l'ombre : mesurer ce qu'on ne peut pas atteindre
function ombre(n, al) {
  // b : le bâton (cm), ob : son ombre, h : la hauteur de l'animal, oh : son ombre
  const tire = (hs, rs) => essaie(() => { const h = un(al, hs), b = n === 4 ? un(al, [50, 80]) : 100, r = un(al, rs), ob = b * r, oh = h * r; return Number.isInteger(ob) && Number.isInteger(oh) && oh <= 1500 && { b, ob, h, oh }; });
  const HG = n < 3 ? [400, 500] : [420, 440, 460, 480, 500, 520], HE = n < 3 ? [200, 300] : [280, 300, 320], R = n === 1 ? [2] : n === 2 ? [3, .5] : [1.5, 2.5, .5], m = n < 3, L = x => m ? nb(x / 100) + NB + 'm' : nb(x) + NB + 'cm', g = tire(HG, R), e = tire(HE, n === 1 ? [3] : n === 2 ? [2] : [2, .75]);
  const q = (x, id, dit, du) => calcul({ k: 'ombre', ...x }, dit, { lieu: 'ombre', ombre: { id, ...x, m } }, [['le bâton', L(x.b)], ['l’ombre du bâton', L(x.ob)], [du, L(x.oh)]], m ? x.h / 100 : x.h, m ? 'm' : 'cm', x.ob > x.b ? 'L’ombre du bâton est ' + nb(x.ob / x.b) + ' fois plus longue que lui. C’est pareil pour l’animal, à la même heure.' : 'L’ombre du bâton est plus courte que lui. C’est pareil pour l’animal, à la même heure.',
    nb(m ? x.oh / 100 : x.oh) + ' ÷ ' + nb(x.ob / x.b) + ' = ' + nb(m ? x.h / 100 : x.h) + '. Au même moment, toutes les ombres grandissent de la même façon.', { [m ? x.oh / 100 : x.oh]: 'Ça, c’est la longueur de l’ombre. Elle change avec l’heure, pas l’animal.', [m ? x.oh / 100 * (x.ob / x.b) : x.oh * (x.ob / x.b)]: 'L’animal serait plus grand que tout ! C’est dans l’autre sens.' });
  return [
    q(g, 'girafe', 'Impossible de grimper sur une girafe avec un mètre ! Mais un bâton planté à côté a aussi une ombre. Quelle est la hauteur de la girafe ?', 'l’ombre de la girafe'),
    q(e, 'elephant', 'Une autre heure, une autre ombre. Et cet éléphant, quelle est sa hauteur ?', 'l’ombre de l’éléphant'),
    choix({ k: 'midi' }, 'Le soleil monte de plus en plus haut, jusqu’à midi. Que fait l’ombre du bâton ?', { lieu: 'ombre', ombre: { id: 'girafe', ...g, m } }, [['Elle raccourcit', ''], ['Elle s’allonge', 'C’est quand le soleil est bas, le matin et le soir, que les ombres sont très longues.'], ['Elle ne change pas', 'Regarde ton ombre le matin, puis à midi : elle change beaucoup.']], 'Oui ! Plus le soleil est haut, plus l’ombre est courte. C’est pour cela qu’il faut mesurer les deux ombres au même moment.')
  ];
}

// ------------------------------------------------------------------ 6. les pistes : qui est passé d'abord ?
export const PASSANTS = { jaguar: 'Le jaguar', capucin: 'Le singe capucin', caiman: 'Le caïman', ranger: 'Le ranger' };
const croise = (p, q) => { const [a, b, c, d] = p, [e, f, g, h] = q, D = (c - a) * (h - f) - (d - b) * (g - e); if (Math.abs(D) < 1e-6) return null; const s = ((e - a) * (h - f) - (f - b) * (g - e)) / D, t = ((e - a) * (d - b) - (f - b) * (c - a)) / D; return s > .12 && s < .88 && t > .12 && t < .88 ? [a + s * (c - a), b + s * (d - b), s, t] : null; };
function pistes(n, al) {
  const ids = melange(al, n < 3 ? ['jaguar', 'capucin', 'caiman'] : ['jaguar', 'capucin', 'caiman', 'ranger']), W = 8, H = 6;
  const { L, X } = essaie(() => {
    const L = ids.map((_, i) => { const a = (i + al() * .7) * Math.PI / ids.length, d = (al() - .5) * 6, c = Math.cos(a), s = Math.sin(a), t = Math.min(W / Math.max(.01, Math.abs(c)), H / Math.max(.01, Math.abs(s))) * .92, k = al() < .5 ? 1 : -1; return [-s * d - c * t * k, c * d - s * t * k, -s * d + c * t * k, c * d + s * t * k]; });
    if (L.some(p => p.some((x, i) => Math.abs(x) > (i % 2 ? H + 1.2 : W + 1.2)))) return 0;
    const X = []; for (let i = 0; i < L.length; i++) for (let j = i + 1; j < L.length; j++) { const c = croise(L[i], L[j]); if (!c) return 0; X.push({ i, j, u: c[0], v: c[1], s: c[2], t: c[3] }); }
    return X.every((x, i) => X.every((y, j) => i === j || Math.hypot(x.u - y.u, x.v - y.v) > (n < 3 ? 2.3 : 1.7))) && { L, X };
  });
  const traces = [];
  L.forEach((p, i) => {
    const lg = Math.hypot(p[2] - p[0], p[3] - p[1]), r = Math.atan2(p[3] - p[1], p[2] - p[0]), m = Math.round(lg / 1.25), P = Array.from({ length: m + 1 }, (_, k) => ({ s: k / m, cote: k % 2 ? .24 : -.24 }));
    for (const x of X) { const s = x.i === i ? x.s : x.j === i ? x.t : null; if (s === null) continue; const q = P.reduce((a, b) => Math.abs(a.s - s) < Math.abs(b.s - s) ? a : b); q.s = s; q.cote = 0; }
    for (const q of P) traces.push({ qui: ids[i], u: p[0] + (p[2] - p[0]) * q.s - Math.sin(r) * q.cote, v: p[1] + (p[3] - p[1]) * q.s + Math.cos(r) * q.cote, r, z: i, e: .95 });
  });
  const s = { lieu: 'berge', traces, loupes: X.map(x => [x.u, x.v]), qui: ids };
  const [pas, k] = un(al, n < 3 ? [[50, 8], [50, 12], [40, 10], [40, 15]] : [[60, 10], [75, 8], [60, 15], [75, 12]]), lg = pas * k / 100, K = un(al, n < 3 ? [20, 30, 50, 60] : [40, 60, 80, 100]), loin = pas * K / 100;
  const droite = Array.from({ length: k + 1 }, (_, i) => ({ qui: 'jaguar', u: -lg / 2 + i * pas / 100, v: -.3 + (i % 2 ? .17 : -.17), r: 0, z: 0, e: .42 })), s2 = { lieu: 'berge', serre: [lg + 1.6, 4.4], traces: droite, regles: [[-lg / 2, .55, lg / 2, .55]], qui: ['jaguar'] };
  const h = ent(al, 5, 8), d = ent(al, 1, 3), s3 = { lieu: 'berge', serre: [11, 7], qui: ['caiman', 'jaguar'], traces: [[-1.6, 'caiman', true], [1.6, 'jaguar', false]].flatMap(([v, qui, pluie], z) => Array.from({ length: 8 }, (_, i) => ({ qui, u: -4.4 + i * 1.25, v: v + (i % 2 ? .24 : -.24), r: 0, z, e: .95, pluie }))) };
  return [
    { t: 'ordre', d: { k: 'ordre' }, scene: s, ordre: ids, noms: PASSANTS, lignes: [], dit: 'Tous sont passés ici cette nuit, mais pas ensemble. Qui est passé en premier ? Et ensuite ? Regarde là où les pistes se croisent.', aide: 'Touche une loupe. L’empreinte posée par-dessus est la plus récente : elle a écrasé l’autre.', fait: 'Bien lu ! Ce qui est dessus est arrivé après.' },
    calcul({ k: 'pas' }, 'Le mètre est posé le long de la piste du jaguar. D’une empreinte à la suivante, c’est un pas. Quelle distance fait-il en ' + K + ' pas ?', s2, [['pas à compter', nb(K)]], loin, 'm', 'Compte les pas le long du mètre, puis cherche la longueur de 10 pas.', k + ' pas mesurent ' + nb(lg) + ' m. ' + K + ' pas mesurent ' + nb(loin) + ' m.', { [lg]: 'C’est la longueur de la piste que tu vois.', [K]: 'Un pas ne mesure pas 1 m. Regarde bien le mètre.' }),
    choix({ k: 'pluie', h, d }, 'La pluie s’est arrêtée à ' + h + ' h. Il est ' + (h + d) + ' h. La piste du caïman est criblée de gouttes, celle du jaguar est toute nette. Que sait-on du jaguar ?', s3, melange(al, [[d === 1 ? 'Il est passé il y a moins d’une heure' : 'Il est passé il y a moins de ' + d + ' heures', ''], ['Il est passé avant la pluie', 'La pluie aurait laissé de petits trous dans ses empreintes, comme chez le caïman.'], ['Il est passé en même temps que le caïman', 'Alors leurs empreintes auraient reçu les mêmes gouttes.']]), 'Oui ! Ses empreintes n’ont reçu aucune goutte : il est passé après ' + h + ' h. La pluie sert d’horloge.')
  ];
}

// ------------------------------------------------------------------ 7. la course : des points, des secondes, une vitesse
function course(n, al) {
  const z = n < 3 ? un(al, [6, 8, 10]) : un(al, [8, 10]), k = Math.min(5, Math.floor(36 / z)), g = n === 1 ? 2 : un(al, z === 10 ? [2, 4] : [2, 3]), T = ent(al, 3, n < 3 ? 5 : 6), G = g * T, tient = T + (al() < .5 ? -1 : 2), lion = z + g, oui = tient >= T;
  const s1 = { lieu: 'course', points: Array.from({ length: k + 1 }, (_, i) => [-z * k / 2 + i * z, 0]), betes: [{ id: 'zebre', u: z * k / 2, v: 0, r: 0 }], regles: [[-z * k / 2, 2.6, z * k / 2, 2.6]] };
  const s2 = { lieu: 'course', poursuite: { z, lion, G, T, tient: 99 }, betes: [{ id: 'zebre', u: G / 2, v: 0, r: 0 }, { id: 'lion', u: -G / 2, v: 0, r: 0 }], regles: [[-G / 2, 2.6, G / 2, 2.6]] }, s3 = { ...s2, poursuite: { z, lion, G, T, tient } };
  const Q = [
    calcul({ k: 'vitesse', z, n: k }, 'Ce zèbre porte un collier qui note sa place à chaque seconde : un point, une seconde. À quelle vitesse court-il ?', s1, [['entre deux points', '1' + NB + 'seconde']], z, 'm par seconde', 'Combien de mètres entre deux points ? Lis la règle.', 'D’un point au suivant : ' + z + ' m. Il court à ' + z + ' mètres par seconde.', { [z * k]: 'C’est toute la distance, pas celle d’une seconde.' })
  ];
  if (n > 1) Q.push(calcul({ k: 'heure', z }, 'Une voiture en ville roule souvent à 30 km/h. Et ce zèbre ? À ' + z + ' mètres par seconde, combien de mètres ferait-il en une minute ?', s1, [['en 1 seconde', z + NB + 'm']], z * 60, 'm', 'Dans une minute, il y a 60 secondes.', z + ' × 60 = ' + nb(z * 60) + ' m par minute. En une heure, cela ferait ' + nb(z * 3.6) + ' km, mais aucun zèbre ne court si vite si longtemps.'));
  Q.push(calcul({ k: 'rattrape', G, g, z, lion }, 'Le lion part ' + G + ' m derrière. Il court à ' + lion + ' m par seconde, le zèbre à ' + z + '. Dans combien de secondes le rattrape-t-il, tout droit ?', s2, [['l’avance du zèbre', G + NB + 'm'], ['le lion', lion + NB + 'm par seconde'], ['le zèbre', z + NB + 'm par seconde']], T, 'secondes', 'Chaque seconde, de combien de mètres le lion se rapproche-t-il ?', 'Il gagne ' + lion + ' − ' + z + ' = ' + g + ' m par seconde. ' + G + ' ÷ ' + g + ' = ' + T + ' secondes.', { [g]: 'C’est ce qu’il gagne en une seconde. Combien de fois dans ' + G + ' ?' }, { course: true }),
    choix({ k: 'tient', T, tient }, 'Mais un lion s’essouffle vite. Celui-ci ne tient ce rythme que ' + tient + ' secondes. Rattrape-t-il le zèbre ?', s3, [['Oui, juste à temps', oui ? '' : 'Il lui faudrait ' + T + ' secondes, et il n’en tient que ' + tient + '.'], ['Non, il s’arrête avant', oui ? 'Il lui faut ' + T + ' secondes, et il en tient ' + tient + '.' : '']], (oui ? 'Oui, sauf si le zèbre tourne !' : 'Le zèbre s’échappe !') + ' Son meilleur secret, c’est de virer d’un coup : lancé trop vite, le lion ne peut pas prendre le même virage.', { course: true }));
  return Q;
}

// ------------------------------------------------------------------ 8. la mare : fabriquer un graphique, puis le lire
export const HEURES = [7, 10, 14, 19];
function mare(n, al) {
  const q = essaie(() => { const l = [ent(al, 2, 5), ent(al, 7, n < 3 ? 9 : 14), ent(al, 4, n < 3 ? 7 : 11), ent(al, 0, 1)], t = l.reduce((a, b) => a + b); return l[1] > l[2] && new Set(l).size === 4 && t % 4 === 0 && l; }), tot = q.reduce((a, b) => a + b);
  const vues = q.map((m, i) => { const E = i === 2 ? libres(al, 'elephant', 3, 5.6, 32, 23, horsEau) : []; return E.concat(libres(al, 'zebre', m, 3.5, 33, 24, horsEau, E)); });
  const s = { lieu: 'mare', vues, heures: HEURES, betes: vues[0] }, gr = { ...s, barres: q }, L = [];
  const T = [
    { t: 'barres', d: { k: 'barres' }, scene: s, heures: HEURES, bon: q, lignes: L, dit: 'Combien de zèbres viennent boire, et à quelle heure ? Va voir à chaque heure, compte, et monte la barre.', aide: 'Une barre ne va pas. Retourne voir cette heure-là, et touche les zèbres pour les compter.', fait: 'Ton graphique est fini : d’un coup d’œil, on voit toute la journée.' },
    calcul({ k: 'ecart', q }, 'Lis ton graphique. Combien de zèbres de plus à l’heure la plus chargée qu’à l’heure la plus vide ?', gr, L, Math.max(...q) - Math.min(...q), 'zèbres', 'Cherche la barre la plus haute et la plus basse.', Math.max(...q) + ' − ' + Math.min(...q) + ' = ' + (Math.max(...q) - Math.min(...q)) + '. L’écart se voit : c’est ce qui dépasse.', { [Math.max(...q)]: 'C’est la barre la plus haute. Et la plus basse ?' })
  ];
  T.push(n === 1 ? calcul({ k: 'total', q }, 'Combien de zèbres as-tu comptés en tout, sur les quatre visites ?', gr, L, tot, 'zèbres', 'Additionne les quatre barres.', q.join(' + ') + ' = ' + tot + '. Mais attention : un même zèbre a pu venir deux fois !')
    : calcul({ k: 'moyenne', q }, 'Combien de zèbres en moyenne à chaque visite ?', gr, L, tot / 4, 'zèbres', 'Additionne les quatre barres, puis partage en 4.', q.join(' + ') + ' = ' + tot + ', et ' + tot + ' ÷ 4 = ' + tot / 4 + '. La moyenne, c’est la hauteur si toutes les barres étaient égales.', { [tot]: 'C’est le total. Partage-le entre les 4 visites.' }));
  T.push(choix({ k: 'soir' }, 'À 19 h, la mare est presque vide. Pourquoi les zèbres s’en vont-ils au coucher du soleil ?', { ...gr, heure: 3 }, [['Les lions chassent la nuit, et restent près de l’eau', ''], ['L’eau est trop froide le soir', 'Ce n’est pas l’eau qu’ils craignent. Qui se réveille quand la nuit tombe ?'], ['Ils n’ont plus jamais soif', 'Ils reviendront boire demain. Mais cette nuit, quelqu’un rôde…']], 'Oui ! Des chercheurs ont suivi des zèbres : le soir, ils s’éloignent de quelques kilomètres. La nuit, ils croisent ainsi bien moins de lions.'));
  return T;
}

// ------------------------------------------------------------------ 9. sans les lions : une chaîne qui se dérègle (le modèle est equilibre.js)
/** Les zèbres, l'herbe (en centièmes) et les lions, année par année, avec autant de zèbres, de lions et d'herbe au départ. */
export function histoireSavane(Eq, lions, zebres, herbe = .6, ans = 15) { const e = Eq.depart(), L = []; e.h = herbe; e.l = lions; e.z = zebres; for (let a = 0; a <= ans; a++) { L.push({ an: a, z: Math.round(e.z), h: Math.round(e.h * 100), l: Math.round(e.l) }); Eq.vivre(e, 1); } return L; }
function sanslions(n, al, Eq) {
  const dep = ent(al, 16, 24), vert = ent(al, 9, 12) / 20, H = histoireSavane(Eq, 0, dep, vert), avec = histoireSavane(Eq, 7, dep, vert), haut = H.reduce((a, b) => b.z > a.z ? b : a), bas = H.filter(p => p.an > haut.an).reduce((a, b) => b.z < a.z ? b : a);
  const s = plus => ({ lieu: 'troupe', savane: H, avec, an: 0, ...plus });
  return [
    choix({ k: 'avant' }, 'L’herbe nourrit les zèbres, les zèbres nourrissent les lions. Et si tous les lions disparaissaient ? Que penses-tu qu’il arrivera aux zèbres ?', s({ cachee: true }), [['Ils seront de plus en plus nombreux, pour toujours', ''], ['Ils seront plus nombreux, puis moins', ''], ['Rien ne changera', '']], 'Ton idée est notée. Maintenant, fais passer les années et regarde.', { libre: true }),
    calcul({ k: 'sommet', dep }, 'Plus un seul lion. Fais passer les années et regarde la plaine. Combien y a-t-il de zèbres, l’année où ils sont le plus nombreux ?', s(), [], haut.z, 'zèbres', 'Avance année par année, et cherche le point le plus haut de la courbe.', 'Jusqu’à ' + haut.z + ' zèbres, l’année ' + haut.an + ' ! Au départ, il y en avait ' + dep + '.', { [dep]: 'C’est le nombre du départ.', [haut.an]: 'C’est l’année. Combien de zèbres cette année-là ?' }),
    n < 3 ? calcul({ k: 'plus', dep }, 'Combien de zèbres de plus qu’au départ, à ce point le plus haut ?', s({ an: haut.an }), [], haut.z - dep, 'zèbres', 'Compare le premier point et le plus haut.', haut.z + ' − ' + dep + ' = ' + (haut.z - dep) + ' zèbres de plus, sans les lions.')
      : calcul({ k: 'perdus', dep }, 'Et après ? Du point le plus haut au point le plus bas qui suit, combien de zèbres ont disparu ?', s({ an: haut.an }), [], haut.z - bas.z, 'zèbres', 'Continue d’avancer, et cherche le creux de la courbe.', haut.z + ' − ' + bas.z + ' = ' + (haut.z - bas.z) + ' zèbres de moins.', { [haut.z - dep]: 'Ça, c’est ce qu’ils ont gagné depuis le départ.', [bas.z]: 'C’est le nombre de zèbres au creux. Combien en manque-t-il ?' }),
    choix({ k: 'cause', dep }, 'Il n’y a plus aucun lion. Alors pourquoi les zèbres finissent-ils par diminuer ?', s({ an: bas.an, herbe: true }), [['Ils ont mangé l’herbe plus vite qu’elle ne pousse', ''], ['Ils s’ennuient sans les lions', 'Regarde la courbe verte : que devient l’herbe ?'], ['Les lions sont revenus', 'Dans cette histoire, aucun lion ne revient. Regarde la courbe verte.']], 'Oui ! Trop de zèbres, plus assez d’herbe. Avec les lions (les points gris), leur nombre change bien moins. Ce calcul est très simplifié : la vraie savane compte bien d’autres animaux.')
  ];
}

// ------------------------------------------------------------------ 10. la banquise : des carrés aux pourcentages, puis un vrai graphique
// Étendue moyenne de la banquise arctique en septembre, en millions de km² (NSIDC, Sea Ice Index, fichier N_09_extent_v4.0.csv, lu en janvier 2027 ; la source des deux dernières années a changé).
export const GLACE = { de: 1979, v: [7.05, 7.67, 7.14, 7.3, 7.39, 6.81, 6.7, 7.41, 7.28, 7.37, 7.01, 6.14, 6.47, 7.47, 6.4, 7.14, 6.08, 7.58, 6.69, 6.54, 6.12, 6.25, 6.73, 5.83, 6.12, 5.98, 5.5, 5.86, 4.27, 4.69, 5.26, 4.87, 4.56, 3.57, 5.21, 5.22, 4.62, 4.53, 4.82, 4.79, 4.36, 4, 4.95, 4.9, 4.38, 4.35, 4.75, 4.81] };
export const glace = an => Math.round(GLACE.v[an - GLACE.de] * 10) / 10;
function banquise(n, al) {
  const g = { cols: 5, rangs: 4, cote: 8 }, N = 20, demi = n < 3 ? 0 : 2 * ent(al, 1, 3), plein = ent(al, 7, 13), L = melange(al, Array.from({ length: N }, (_, i) => i)), etatG = Array(N).fill(0); L.slice(0, plein).forEach(i => { etatG[i] = 1; }); L.slice(plein, plein + demi).forEach(i => { etatG[i] = .5; });
  const pc = (plein + demi / 2) * 5, sg = { lieu: 'mer', grille: g, glace: etatG }, a = n < 3 ? 1980 : un(al, [1980, 1996, 1986]), b = 2020, r = n === 1, v = an => r ? Math.round(GLACE.v[an - GLACE.de]) : glace(an), dif = Math.round((v(a) - v(b)) * 10) / 10, sc = { lieu: 'mer', grille: null, glace: etatG, courbe: { reperes: [a, b], rond: r } };
  return [
    calcul({ k: 'part', etat: etatG }, 'L’avion survole la mer gelée. Le cadre compte 20 carrés : chacun vaut 5 %. Quelle part de la mer est couverte de glace ?' + (demi ? ' Un carré à moitié blanc compte pour une moitié.' : ''), sg, [['un carré', '5' + NB + '%']], pc, '%', 'Compte les carrés blancs.' + (demi ? ' Deux moitiés font un carré.' : ' Chacun vaut 5 sur 100.'), nb(plein + demi / 2) + ' × 5 = ' + pc + ' %. Les satellites font pareil, avec des milliers de carrés.', { [plein + demi / 2]: 'C’est le nombre de carrés blancs. Chacun vaut 5 %.', [100 - pc]: 'Ça, c’est l’eau libre.', ...(demi ? { [plein * 5]: 'N’oublie pas les carrés à moitié blancs.' } : {}) }),
    calcul({ k: 'perte', a, b, r }, 'Voici de vraies mesures : la banquise de l’Arctique, chaque mois de septembre. Combien de millions de km² a-t-elle perdus de ' + a + ' à ' + b + ' ?', sc, [], dif, 'millions de km²', 'Touche la courbe aux deux points marqués pour lire les mesures, puis cherche l’écart.', nb(v(a)) + ' − ' + nb(v(b)) + ' = ' + nb(dif) + '. C’est toute cette glace en moins, au même mois de l’année.', {}, { virgule: !r }),
    choix({ k: 'tendance' }, 'En 2012, il restait 3,6 millions de km². En 2013, 5,2 : la glace a augmenté ! Alors, la banquise est-elle sauvée ?', { ...sc, courbe: { reperes: [2012, 2013], droite: true } }, [['Non : il faut regarder toute la courbe', ''], ['Oui, elle grandit de nouveau', 'D’une année à l’autre, elle monte et elle descend. Recule : que fait la courbe depuis 1979 ?'], ['On ne peut rien savoir', 'Un seul point ne dit rien, c’est vrai. Mais ici, il y en a presque cinquante !']], 'Oui ! Un point peut tromper, la courbe entière raconte la vérité : elle descend. L’ours polaire, qui chasse sur la glace, a de moins en moins de place.')
  ];
}

// question : ce qu'on se demande avant de commencer, l'ensemble sous les yeux. retenir : l'idée, dite après. vrai : une chose vraie à faire chez soi ou dehors.
export const ENQUETES = [
  { id: 'troupeau', famille: 0, milieu: 0, titre: 'Le troupeau sans fin', question: 'Regarde tout le troupeau d’en haut. Comment savoir combien ils sont, sans les compter tous ?', tours: troupeau, retenir: 'Compter un morceau au hasard suffit pour estimer le tout. En Tanzanie, on compte ainsi les gnous, sur des photos prises d’avion.', vrai: 'Étale du riz sur une feuille quadrillée. Compte les grains de trois carreaux, fais la moyenne, multiplie. Puis vérifie !' },
  { id: 'dejavus', famille: 0, milieu: 0, titre: 'Déjà vus !', question: 'Les zèbres bougent tout le temps. Comment ne pas compter deux fois le même ?', tours: dejavus, retenir: 'Marquer, puis revoir : au Kenya, des centaines de gens photographient les zèbres pendant deux jours, et les rayures servent de noms.', vrai: 'Prends une grosse poignée de haricots secs dans un bol. Fais un point sur 20 d’entre eux, mélange, et reprends-en 20. Combien ont un point ? Calcule le tout.' },
  { id: 'soif', famille: 0, milieu: 0, titre: 'La grande soif', question: 'Une famille d’éléphants arrive à la mare. L’eau durera-t-elle jusqu’à la pluie ?', tours: soif, retenir: 'Deux sortes, deux calculs, puis on additionne. Un éléphant de savane adulte boit environ 150 à 200 litres par jour.', vrai: 'Combien de bouteilles d’eau buvez-vous chez toi en un jour ? Et en une semaine ? Note, puis compte avec un éléphant.' },
  { id: 'carte', famille: 1, milieu: 3, titre: 'La carte de l’oasis', question: 'Le désert tient sur une petite carte. Comment savoir, sans marcher, si l’oasis est loin ?', tours: carte, retenir: 'Une échelle est une promesse : tant sur la carte, toujours tant en vrai.', vrai: 'Dessine ta chambre vue du plafond : 1 carreau pour un de tes pieds. Ton lit a-t-il la bonne taille ?' },
  { id: 'ombre', famille: 1, milieu: 0, titre: 'L’ombre de la girafe', question: 'Elle est bien trop haute pour ton mètre. Qu’y a-t-il à côté d’elle que l’on peut mesurer par terre ?', tours: ombre, retenir: 'À la même heure, toutes les ombres suivent la même règle. On raconte que Thalès, un savant grec, a mesuré ainsi une pyramide.', vrai: 'Par un jour de soleil, plante un bâton d’un mètre. Mesure son ombre, puis celle d’un arbre. Quelle est la hauteur de l’arbre ?' },
  { id: 'pistes', famille: 2, milieu: 1, titre: 'Qui est passé d’abord ?', question: 'Plus personne au bord de la rivière. Et pourtant, le sol raconte toute la nuit. Comment le lire ?', tours: pistes, retenir: 'Une trace dit qui, et parfois quand : ce qui est dessus est venu après.', vrai: 'Dans le sable ou la boue, fais marcher une personne, puis toi par-dessus. Demande à une autre de deviner qui est passé d’abord.' },
  { id: 'course', famille: 2, milieu: 0, titre: 'Un point par seconde', question: 'Le lion court plus vite que le zèbre. Alors, pourquoi le zèbre s’échappe-t-il souvent ?', tours: course, retenir: 'La vitesse, c’est une distance pour un temps. Avec des colliers, des chercheurs ont mesuré que le lion court environ 38 % plus vite que le zèbre. Les vitesses d’ici sont des exemples.', vrai: 'Trace 20 mètres dehors. Cours pendant que quelqu’un compte les secondes. Combien de mètres fais-tu en une seconde ?' },
  { id: 'mare', famille: 3, milieu: 0, titre: 'Une journée à la mare', question: 'La mare change de visiteurs toute la journée. Comment montrer une journée entière en un seul dessin ?', tours: mare, retenir: 'Un graphique montre l’ensemble d’un coup, et pose une question : pourquoi ce creux, le soir ? Les nombres d’ici sont un exemple.', vrai: 'Choisis une fenêtre. Quatre fois dans la journée, compte les oiseaux pendant cinq minutes, et dessine les barres.' },
  { id: 'sanslions', famille: 3, milieu: 0, titre: 'Et sans les lions ?', question: 'Dans la savane, tout se tient : l’herbe, les zèbres, les lions. Que se passe-t-il si l’on enlève un seul maillon ?', tours: sanslions, retenir: 'Une chaîne alimentaire se tient par les deux bouts. Enlève le lion, et c’est l’herbe qui souffre.', vrai: 'Cherche une chaîne près de chez toi : une feuille, un puceron, une coccinelle. Qui manquerait à qui ?' },
  { id: 'banquise', famille: 3, milieu: 2, titre: 'La glace qui recule', question: 'Vue du ciel, la banquise est en morceaux. Comment dire combien il en reste, et si cela change ?', tours: banquise, retenir: 'Un pourcentage permet de comparer, une longue courbe permet de comprendre. Ces mesures viennent de vrais satellites.', vrai: 'Remplis un verre d’eau avec un glaçon dedans et marque le niveau. Une heure après, l’eau a-t-elle monté ? La banquise flotte, comme lui.' }
];
