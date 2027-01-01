/* Les deux grandes images de la première marche des vrais lieux (secrets3d.js) : une question courte, dite à voix haute, et l'on touche une image. Pour qui ne lit pas encore.
 * Un dessin par nom ; les textes sont dans le champ « petit » de chaque secret. */
const N = '#1d2340', t = (d, c = 'none', w = 4) => `<path d="${d}" fill="${c}" stroke="${N}" stroke-width="${w}" stroke-linejoin="round" stroke-linecap="round"/>`, rond = (x, y, r, c, w = 4) => `<circle cx="${x}" cy="${y}" r="${r}" fill="${c}" stroke="${N}" stroke-width="${w}"/>`;
const sol = (y = 104, c = '#a9cf7d') => `<path d="M0 ${y}H140V120H0z" fill="${c}"/>`, ciel = (c = '#d8edfb') => `<path d="M0 0H140V120H0z" fill="${c}"/>`;
const temple = (fronton, bande, colonnes, mur = '#cdbb98') => ciel() + sol() + `<path d="M26 52H114V94H26z" fill="${mur}"/>` + [24, 42, 60, 78, 96].map((x, i) => t(`M${x} 52h14v42H${x}z`, colonnes, 3)).join('') + t('M14 94H126V106H14z', '#efe3cd') + t('M16 38H124V52H16z', bande) + t('M12 38L70 10L128 38z', fronton);
const enfant = (x, y, k = 1) => `<g transform="translate(${x} ${y}) scale(${k})">${t('M-8 0V-16H8V0', '#3b74c9', 3)}${t('M-10-16Q0-36 10-16z', '#e2543b', 3)}${rond(0, -36, 9, '#f2c9a0', 3)}<path d="M-9-38Q0-52 9-38z" fill="#6b4226"/></g>`;
const statue = (x, y, k) => `<g transform="translate(${x} ${y}) scale(${k})">${t('M-15 0L-10-44H10L15 0z', '#f4c542', 3)}${t('M-10-44Q-20-34-16-20M10-44Q22-38 20-24', 'none', 5)}${rond(0, -53, 9, '#f3e3c6', 3)}${t('M-10-54Q-10-68 0-68Q12-68 10-54z', '#e0a81e', 3)}${t('M-3-68Q0-78 10-72', 'none', 4)}</g>`;
const cloche = (x, y, k) => `<g transform="translate(${x} ${y}) scale(${k})">${t('M0-34V-42', 'none', 5)}${rond(0, 4, 6, '#9c6a12', 3)}${t('M-26 0C-16-8-18-34 0-34S16-8 26 0z', '#e3a92c')}${t('M-14-10H14', 'none', 2.5)}</g>`;
const mur = (bras, penche) => ciel() + sol() + (penche ? `<g transform="rotate(13 62 104)">${t('M50 20H74V104H50z', '#ead9b8')}</g>${t('M104 34q10 8 8 20M98 46q6 6 5 13', 'none', 3)}` : t('M30 20H54V104H30z', '#ead9b8')) + (bras ? t('M98 50H122V104H98z', '#ead9b8') + t('M54 30Q92 34 98 62V78Q86 48 54 44z', '#f4c542') : '');
const visage = tete => ciel('#e9e2f5') + t('M34 120Q36 92 70 92T106 120', '#8a63b8') + rond(70, 66, 27, '#f2c9a0') + `<circle cx="61" cy="64" r="3.500" fill="${N}"/><circle cx="79" cy="64" r="3.500" fill="${N}"/>` + t('M61 77Q70 84 79 77', 'none', 3.5) + tete;
const gargouille = jet => ciel('#c9d8e6') + t('M0 30H42V120H0z', '#e2d3b4') + jet + t('M30 42Q60 30 84 44L106 46Q112 52 104 56L110 64Q100 70 88 64Q60 60 30 72z', '#a9aab4') + t('M80 42L76 28L90 42', '#a9aab4', 3.5) + `<circle cx="90" cy="50" r="3" fill="${N}"/>`;
const roue = (x, r = 11) => rond(x, 98, r, '#4a4f63') + `<circle cx="${x}" cy="98" r="4" fill="#fff"/>`;
export const PETITS = {
  enBas: ciel() + t('M0 34L96 98H140V120H0z', '#a9cf7d') + `<path d="M26 34L84 73" stroke="${N}" stroke-width="3" stroke-dasharray="2 8" stroke-linecap="round"/>` + rond(112, 87, 11, '#e2543b'),
  enHaut: ciel() + t('M0 46L96 98H140V120H0z', '#a9cf7d') + rond(20, 44, 11, '#e2543b'),
  temple: temple('#f7ecd6', '#efe0c0', '#fffaf0'),
  igloo: ciel() + sol(100, '#fff') + t('M22 102A48 52 0 0 1 118 102z', '#eef8ff') + t('M52 102V88a18 18 0 0 1 36 0V102z', '#8fb9d6') + t('M29 78H52M88 78H111M42 62H98M70 50V62', 'none', 2.5),
  grue: ciel() + sol() + t('M34 106L58 14L74 106M43 72H67M50 44H62', 'none', 6) + t('M58 14H118', 'none', 6) + t('M108 14V54M116 14V54', 'none', 2.5) + t('M92 54H132V82H92z', '#f1e6d2'),
  souris: ciel() + sol() + t('M86 62H132V104H86z', '#f1e6d2') + t('M20 96Q6 92 10 78', 'none', 3.5) + t('M20 104Q18 74 44 76Q68 80 74 98Q72 104 62 104z', '#b9b4bd') + rond(54, 74, 9, '#f0b9c0', 3.5) + `<circle cx="64" cy="89" r="2.800" fill="${N}"/>` + `<circle cx="75" cy="98" r="3.500" fill="#e2543b"/>`,
  colore: temple('#d9503a', '#2f74d8', '#fffaf0', '#c9573f'),
  blanc: temple('#fff', '#fff', '#fff', '#d9d9d9'),
  geante: ciel('#f0e4d0') + sol(108, '#cdb58d') + statue(54, 108, 1.32) + enfant(112, 110, .5),
  petite: ciel('#f0e4d0') + sol(108, '#cdb58d') + t('M26 86H62V108H26z', '#efe3cd') + statue(44, 86, .5) + enfant(98, 110, 1.35),
  entier: temple('#f7ecd6', '#efe0c0', '#fffaf0'),
  casse: ciel() + sol() + t('M14 94H126V106H14z', '#efe3cd') + t('M24 52h14v42H24z', '#fffaf0', 3) + t('M42 52h14v42H42z', '#fffaf0', 3) + t('M62 74l7-6 7 5v21H62z', '#fffaf0', 3) + t('M104 60l6-7 7 6v35h-13z', '#fffaf0', 3) + t('M18 40H50L60 52H18z', '#efe0c0') + t('M80 94l4-12 14 3 2 9zM112 110l3-9 14 2-2 9z', '#efe0c0', 3),
  etoile: `<path d="M0 0H140V120H0z" fill="#d9cfbd"/>` + t('M70 14L82 44L114 46L89 66L98 98L70 80L42 98L51 66L26 46L58 44z', '#f4c542'),
  carre: `<path d="M0 0H140V120H0z" fill="#d9cfbd"/>` + t('M36 26H104V94H36z', '#8fb9d6'),
  couronne: visage(t('M42 46L38 18L54 30L70 12L86 30L102 18L98 46z', '#f4c542')),
  bonnet: visage(t('M42 48Q42 18 70 18T98 48z', '#3b8fd0') + t('M38 42H102V53H38z', '#fff') + rond(70, 15, 8, '#fff')),
  murTient: mur(true), murTombe: mur(false, true),
  soleil: ciel() + [0, 45, 90, 135, 180, 225, 270, 315].map(a => `<path d="M70 60m0-40v-10" transform="rotate(${a} 70 60)" stroke="#f0a51e" stroke-width="7" stroke-linecap="round"/>`).join('') + rond(70, 60, 28, '#ffd23f'),
  pluie: ciel('#b9c8d6') + t('M36 66a20 20 0 0 1 2-38a26 26 0 0 1 48-6a22 22 0 0 1 18 44z', '#eef2f6') + t('M44 80l-6 16M64 80l-6 16M84 80l-6 16M104 80l-6 16', 'none', 5).replace(N, '#3b8fd0'),
  pompiers: ciel() + sol(108, '#9aa0ad') + t('M10 46H86V98H10z', '#d8402c') + t('M86 56H112L128 76V98H86z', '#e2543b') + t('M94 63H109L118 76H94z', '#cfeaff', 3) + t('M12 34L84 24M12 42L84 32M26 32v8M44 30v8M62 27v8', 'none', 3) + roue(34) + roue(108) + rond(98, 50, 5, '#3b8fd0', 3),
  tracteur: ciel() + sol() + t('M30 30H68V66H30z', '#cfeaff') + t('M24 30H74', 'none', 6) + t('M26 62H118V88H26z', '#4b9b4e') + t('M104 62V42', 'none', 5) + rond(42, 84, 22, '#4a4f63') + rond(42, 84, 9, '#f4c542', 3) + roue(108, 12),
  eau: gargouille(`<path d="M106 58Q128 64 128 120" fill="none" stroke="${N}" stroke-width="15"/><path d="M104 58Q128 62 128 122" fill="none" stroke="#5fb2ec" stroke-width="9"/>`),
  feu: gargouille(t('M104 50Q122 38 134 46Q128 52 136 58Q126 60 130 70Q114 70 104 58z', '#f28a1e')),
  arbre: ciel() + sol() + t('M62 106L64 66H76L78 106z', '#8f5f35') + t('M44 76a20 20 0 0 1-4-38a30 30 0 0 1 58-4a21 21 0 0 1 2 42z', '#5fa84f'),
  vache: ciel() + sol() + t('M34 88V106M46 88V106M84 88V106M96 88V106', 'none', 6) + t('M26 50H98Q106 52 104 66V90H30Q24 88 26 50z', '#fff') + `<path d="M44 52q16-2 16 12t-14 10q-10-8-2-22zM78 64q14-2 14 10t-14 10z" fill="${N}"/>` + t('M94 34H120V54Q120 68 107 68T94 54z', '#fff') + t('M97 56H118Q118 69 107 69T97 56z', '#f0b9c0', 3) + t('M96 34l-6-10M118 34l6-10', 'none', 4) + `<circle cx="102" cy="45" r="2.800" fill="${N}"/><circle cx="113" cy="45" r="2.800" fill="${N}"/>`,
  grosse: ciel('#efe6d6') + cloche(70, 98, 1.85), menue: ciel('#efe6d6') + cloche(70, 88, .72)
};
