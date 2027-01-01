/* Something new every day (ticket GR45): one surprise a day in each city, built from the date alone, no server.
 *   duJour(ville, j) → { sorte, titre, lieu, personne, histoire } ; j: the number of the day (cachees.js, jour()).
 * Five kinds, one after the other: a busker with another tune, a lost thing carried off by the wind, a market day, a balloon seller, a traveller and her train.
 * The place changes too. The story is played by the engine of missions.js, like those of the passers-by: nothing to read for the smallest, three levels.
 * Nobody and nothing here is real: the people, the prices, the tunes are made up. What is asked is true by construction: it is counted, heard or computed.
 * Never a streak, never a countdown: a day missed is simply another surprise. */
const { floor } = Math;
export const SORTES = ['musicien', 'objet', 'marche', 'ballons', 'voyageur'];
const LIEUX = {
  paris: [['place Dauphine', [52, 98]], ['place du Châtelet', [372, -40]], ['sur le parvis de Notre-Dame', [470, 430]], ['quai de la Mégisserie', [372, 14]], ['place du Petit Pont', [345, 470]]],
  luxembourg: [['place d’Armes', [-88, -52]], ['place Guillaume II', [2, 9]], ['place de la Constitution', [-62, 150]], ['rue Notre-Dame', [-48, 90]], ['devant le palais grand-ducal', [188, -24]]]
};
const GENS = {
  musicien: { nom: 'Le musicien', taille: 1.76, t: { peau: 3, poil: 0, coupe: 'court', haut: ['chemise', '#7a5cc4'], bas: ['pantalon', '#2b2f3c'], pieds: ['baskets', '#f4f2ea'], tete: ['chapeau', '#1d2340'] } },
  objet: { nom: 'Inès', taille: 1.2, t: { peau: 1, poil: 0, coupe: 'long', haut: ['tshirt', '#2fa36b'], bas: ['short', '#33456e'], pieds: ['baskets', '#f4f2ea'] } },
  marche: { nom: 'Le maraîcher', taille: 1.8, t: { peau: 0, poil: 2, coupe: 'court', haut: ['pull', '#3f78cf'], bas: ['pantalon', '#5a4636'], pieds: ['bottes', '#3a2a22'], tete: ['beret', '#2b2f3c'] } },
  ballons: { nom: 'La marchande de ballons', taille: 1.66, t: { peau: 2, poil: 4, coupe: 'frange', haut: ['pull', '#f0b429'], bas: ['jupe', '#c9497a'], pieds: ['baskets', '#f4f2ea'] } },
  voyageur: { nom: 'La voyageuse', taille: 1.72, t: { peau: 4, poil: 0, coupe: 'boucles', haut: ['chemise', '#e8e2d2'], bas: ['pantalon', '#33456e'], pieds: ['baskets', '#5a4636'], tete: ['chapeau', '#c99a5c'] } }
};
const SEMAINE = ['dimanche', 'lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi'], Maj = t => t.charAt(0).toUpperCase() + t.slice(1), ROSE = [['le nord', 0, -1], ['l’est', 1, 0], ['le sud', 0, 1], ['l’ouest', -1, 0]];
const hasard = g => () => { g = g + 0x6D2B79F5 | 0; let t = Math.imul(g ^ g >>> 15, 1 | g); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
const q = (qui, n0, n1, n2, plus) => Object.assign({ t: 'q' }, n1 ? { n0, n1, n2 } : n0, plus);

const FAIRE = {
  // a tune of three to five notes on five notes: how many, higher or lower, up or down ; then the same tune, faster or slower
  musicien(a) {
    const n = 3 + floor(a() * 3), sens = floor(a() * 3), b = sens === 1 ? 7 - floor(a() * 2) : sens === 2 ? 1 + floor(a() * 2) : floor(a() * 3), m = 1 + floor(a() * (n - 2)), air = [];
    for (let i = 0; i < n; i++) air.push(sens === 0 ? b + i : sens === 1 ? b - i : b + (i <= m ? i : 2 * m - i)); if (air[n - 1] === air[0]) air[n - 1]--;      // up and down again never ends on the note it began with
    const haut = air[n - 1] > air[0], vite = a() < .5, c0 = [n - 1, n, n + 1].map(String);
    return { titre: 'L’air du jour', appel: 'Bonjour ! Chaque jour, je joue un air nouveau. Tu veux l’écouter ?', oui: 'J’écoute', merci: 'Merci d’avoir écouté ! Chaque jour, mon air change.', revu: 'Tu as de bonnes oreilles ! Tu veux réécouter l’air du jour ?', etapes: [
      q(0, { q: 'Écoute bien mon air. Combien de notes ?', c: c0, im: c0.map(x => 'n' + x), ok: 1, r: n + ' notes ! Tu as de bonnes oreilles.' },
        { q: 'Écoute bien mon air. La dernière note est-elle plus haute ou plus basse que la première ?', c: ['Plus haute', 'Plus basse'], ok: haut ? 0 : 1, r: haut ? 'Plus haute : on dit aussi plus aiguë.' : 'Plus basse : on dit aussi plus grave.' },
        { q: 'Écoute bien mon air. Il monte, il descend, ou il fait les deux ?', c: ['Il monte', 'Il descend', 'Il fait les deux'], ok: sens, r: ['Il monte : chaque note est plus aiguë que la précédente.', 'Il descend : chaque note est plus grave que la précédente.', 'Les deux : il monte, puis il redescend.'][sens] }, { air, tempo: 1 }),
      q(0, { q: 'Je rejoue le même air. Plus vite, ou plus lentement ?', c: ['Plus vite', 'Plus lentement'], im: ['vite', 'lent'], ok: vite ? 0 : 1, r: vite ? 'Plus vite ! Les mêmes notes, mais pressées.' : 'Plus lentement ! Les mêmes notes, qui prennent leur temps.' }, null, null, { air, tempo: vite ? 1.9 : .55 })] };
  },
  // the wind has carried something red away: a compass point, a distance, and a blue one not to be mistaken for it
  objet(a) {
    const [mot, un, forme, titre] = [['ballon', 'un', 'ballon', 'Le ballon perdu'], ['bonnet', 'un', 'bonnet', 'Le bonnet perdu'], ['cerf-volant', 'un', 'cerfvolant', 'Le cerf-volant perdu']][floor(a() * 3)], r = ROSE[floor(a() * 4)], d = [30, 40, 50, 60][floor(a() * 4)], s = d * .6;
    return { titre, appel: 'Oh non ! Le vent a emporté mon ' + mot + ' rouge. Tu m’aides à le retrouver ?', merci: 'Mon ' + mot + ' ! Merci, merci. Cette fois, je le tiens bien.', revu: 'Regarde, je le tiens bien, mon ' + mot + ' ! Tu veux le chercher encore une fois ?', etapes: [
      q(0, { q: 'Mon ' + mot + ' est rouge. Rouge comme…', c: ['Une pomme', 'Un zèbre'], im: ['pomme', 'zebre'], ok: 0, r: 'Rouge comme une pomme ! Suis les flèches.' },
        { q: 'Il est parti vers ' + r[0] + ', à ' + d + ' mètres environ. Un de tes pas fait 50 centimètres. Combien de pas ?', c: [2 * d + ' pas', d + ' pas', d / 2 + ' pas'], ok: 0, r: 2 * d + ' pas : il faut deux pas pour un mètre. Sur la petite carte, cherche ' + r[0] + '.' },
        { q: 'Il est parti vers ' + r[0] + ', à ' + d + ' mètres environ. Si tu marches 100 mètres par minute, il te faut…', c: [s + ' secondes', d + ' secondes', 6 * d + ' secondes'], ok: 0, r: s + ' secondes : 100 mètres en 60 secondes. Sur la petite carte, cherche ' + r[0] + '.' }),
      { t: 'trouver', ou: [r[1] * d, r[2] * d], relatif: true, nom: 'vers ' + r[0], dit: 'Regarde bien par terre !', regarde: 'Regarder', trouve: 'Trouvé !', choses: [{ k: forme, c: ['#e2543b'], d: [0, 0], ok: 1, oui: Maj(un) + ' ' + mot + ' rouge : c’est le bon ! Rapporte-le vite.' }], n1: { choses: [{ k: forme, c: ['#e2543b'], d: [1.2, 0], ok: 1, oui: Maj(un) + ' ' + mot + ' rouge : c’est le bon ! Rapporte-le vite.' }, { k: forme, c: ['#3f78cf'], d: [-2.2, 1.5], non: 'Celui-ci est bleu. Inès a perdu le rouge.' }] }, n2: { choses: [{ k: forme, c: ['#e2543b'], d: [1.2, 0], ok: 1, oui: Maj(un) + ' ' + mot + ' rouge : c’est le bon ! Rapporte-le vite.' }, { k: forme, c: ['#3f78cf'], d: [-2.2, 1.5], non: 'Celui-ci est bleu. Inès a perdu le rouge.' }] } },
      { t: 'aller', retour: true, nom: 'Inès', porte: forme, arrive: 'Tu l’as retrouvé !' }] };
  },
  // a market day: counting, a price, the change
  marche(a) {
    const n = 2 + floor(a() * 3), p = 2 + floor(a() * 3), k = 2 + floor(a() * 2), e = [4, 6, 8][floor(a() * 3)], t = [20, 30, 40][floor(a() * 3)], v = [3, 5][floor(a() * 2)], c0 = [n - 1, n, n + 1].map(String), c1 = [n, n + 1, n + 2].map(String);
    return { titre: 'Le jour de marché', appel: 'Bonjour ! Aujourd’hui, c’est jour de marché. Tu m’aides à compter ?', merci: 'Merci ! Tiens, une pomme pour la route.', revu: 'Voilà mon aide ! Tu veux compter encore avec moi ?', note: 'Ce marché-ci est inventé. La place, elle, est vraie.', decor: [['etal', 0, -1.3], ['etal', 3.4, -1.1], ['caisses', -1.9, -.6]], etapes: [
      q(0, { q: 'Une dame veut ' + n + ' pommes. Montre-moi ' + n + ' !', c: c0, im: c0.map(x => 'n' + x), ok: 1, r: n + ' pommes pour la dame !' },
        { q: 'Un kilo de poires coûte ' + p + ' curios. Un monsieur en prend ' + k + ' kilos. Cela fait…', c: [p * k + ' curios', p + k + ' curios', p * k + p + ' curios'], ok: 0, r: p * k + ' curios : ' + k + ' fois ' + p + '.' },
        { q: 'Les cerises coûtent ' + e + ' curios le kilo. Une dame en prend 500 grammes et donne un billet de 10. Je lui rends…', c: [10 - e / 2 + ' curios', e / 2 + ' curios', 10 - e + ' curios'], ok: 0, r: 10 - e / 2 + ' curios : 500 grammes, c’est un demi-kilo, donc ' + e / 2 + ' curios.' }),
      q(0, { q: 'Elle en a ' + n + ', et elle en veut encore une. Ça fait…', c: c1, im: c1.map(x => 'n' + x), ok: 1, r: n + 1 + ' pommes : une de plus.' },
        { q: 'Cela fait ' + p * k + ' curios. Il me donne un billet de 20. Je lui rends…', c: [20 - p * k + ' curios', 20 + p * k + ' curios', p * k + ' curios'], ok: 0, r: 20 - p * k + ' curios : de ' + p * k + ' pour aller à 20.' },
        { q: 'J’avais ' + t + ' kilos de cerises. J’en ai vendu la moitié ce matin, et ' + v + ' kilos cet après-midi. Il m’en reste…', c: [t / 2 - v + ' kilos', t / 2 + v + ' kilos', t - v + ' kilos'], ok: 0, r: t / 2 - v + ' kilos : la moitié de ' + t + ', moins ' + v + '.' })] };
  },
  // balloons of three colours: how many red ones, how many in all, what is left, a chance out of so many
  ballons(a) {
    const r = 2 + floor(a() * 2), b = 2 + floor(a() * 2), j = 2, T = r + b + j,      // two at least of each: no singular to write
      k = 1 + floor(a() * 2), cr = [r, r + 1, r + 2].map(String), cb = [b, b + 1, b + 2].map(String);
    return { titre: 'Les ballons', appel: 'Bonjour ! Regarde tous mes ballons. Tu veux jouer à compter avec moi ?', oui: 'On compte', merci: 'Bien compté ! Mes ballons te disent au revoir.', revu: 'Te revoilà ! Tu veux compter mes ballons encore une fois ?', decor: [['ballons', 1, .2, r, b, j]], etapes: [
      q(0, { q: 'Regarde mes ballons. Combien de rouges ?', c: cr, im: cr.map(x => 'n' + x), ok: 0, r: r + ' en rouge !' },
        { q: 'Regarde mes ballons. Combien en tout ?', c: [T - 1, T, T + 1].map(String), ok: 1, r: T + ' ballons : ' + r + ' rouges, ' + b + ' bleus, ' + j + ' jaunes.' },
        { q: 'J’ai ' + T + ' ballons, dont ' + r + ' rouges. Si le vent en emporte un au hasard, quelle chance que ce soit un rouge ?', c: [r + ' sur ' + T, r + 1 + ' sur ' + T, T + ' sur ' + T], ok: 0, r: r + ' sur ' + T + ' : ' + r + ' rouges parmi ' + T + ' ballons.' }),
      q(0, { q: 'Et combien de bleus ?', c: cb, im: cb.map(x => 'n' + x), ok: 0, r: b + ' en bleu !' },
        { q: 'Je vends ' + k + ' de mes ' + T + ' ballons. Il m’en reste…', c: [T - k, T + k, T - k - 1].map(String), ok: 0, r: T - k + ' ballons : ' + T + ' moins ' + k + '.' },
        { q: 'Un ballon coûte 3 curios. Pour mes ' + T + ' ballons, cela fait…', c: [3 * T + ' curios', 3 + T + ' curios', 3 * T + 3 + ' curios'], ok: 0, r: 3 * T + ' curios : ' + T + ' fois 3.' })] };
  },
  // a traveller: the days of the week from today's real day, then hours and minutes
  voyageur(a, j) {
    const s = i => SEMAINE[((j + 4 + i) % 7 + 7) % 7], h = 2 + floor(a() * 2), v = [80, 100, 120][floor(a() * 3)];
    return { titre: 'La voyageuse et son train', appel: 'Bonjour ! Je voyage en train, et je m’emmêle dans les jours. Tu m’aides ?', merci: 'Merci ! Grâce à toi, je ne raterai pas mon train.', revu: 'Bonjour, toi ! Tu veux compter les jours encore une fois ?', decor: [['valise', .9, .3]], etapes: [
      q(0, { q: 'Aujourd’hui, c’est ' + s(0) + '. Et demain, ce sera…', c: [Maj(s(1)), Maj(s(3))], ok: 0, r: Maj(s(1)) + ' ! Après ' + s(0) + ' vient ' + s(1) + '.' },
        { q: 'Aujourd’hui, c’est ' + s(0) + '. Je repars dans 3 jours. Ce sera…', c: [Maj(s(3)), Maj(s(2)), Maj(s(4))], ok: 0, r: Maj(s(3)) + ' : ' + s(1) + ', ' + s(2) + ', ' + s(3) + '.' },
        { q: 'Aujourd’hui, c’est ' + s(0) + '. Je suis arrivée il y a 10 jours. C’était un…', c: [Maj(s(-3)), Maj(s(-2)), Maj(s(3))], ok: 0, r: Maj(s(-3)) + ' : 10 jours, c’est une semaine et 3 jours.' }),
      q(0, { q: 'Dans une semaine, il y a combien de jours ?', c: ['5', '7'], im: ['n5', 'n7'], ok: 1, r: '7 jours, de lundi à dimanche.' },
        { q: 'Mon train part dans ' + h + ' heures et demie. Cela fait combien de minutes ?', c: [h * 60 + 30 + ' minutes', h * 60 + ' minutes', h * 100 + 50 + ' minutes'], ok: 0, r: h * 60 + 30 + ' minutes : ' + h + ' fois 60, et encore 30.' },
        { q: 'Mon train roule ' + h + ' heures à ' + v + ' kilomètres à l’heure. Il parcourt…', c: [h * v + ' kilomètres', h + v + ' kilomètres', h * v / 10 + ' kilomètres'], ok: 0, r: h * v + ' kilomètres : ' + h + ' fois ' + v + '.' })] };
  }
};

export function duJour(ville, j) {
  const L = LIEUX[ville]; if (!L) return null; const d = ville === 'paris' ? 0 : 2, sorte = SORTES[((j + d) % 5 + 5) % 5], [lieu, ou] = L[((j * 3 + d) % 5 + 5) % 5], h = FAIRE[sorte](hasard(j * 131 + d * 17 + 5), j);
  return { sorte, titre: h.titre, lieu, personne: GENS[sorte], histoire: Object.assign(h, { v: ville, qui: 'jour', ou, lieu, jour: sorte }) };
}
