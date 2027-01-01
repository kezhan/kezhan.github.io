/* The creatures of Academia, hidden in the streets: three new ones each day, the same for everybody that day. No count of days, nothing lost by not coming. Models and gestures are those of academia/js/jeu3d.
 * cachees(ville, places, o) → { objet, liste, temps(t, dt, pos), proche(pos), fin() } ; places: [[x, z]] ; o: { h(x, z), M, carte, bouton, fermer, gagner, niveau, garder, Son, $, visiter } */
export const CREATURES = {
  matty: { nom: 'Matty', c: '#2C6FC9', mot: 'Je suis un cube qui compte. Je me cachais… en rangeant mes angles !', q: [
    ['Combien de faces a un cube ? Pense à un dé !', ['4', '6', '8'], 1, 'Six, comme les nombres du dé. Et deux faces opposées d’un dé font toujours 7 !'],
    ['9 + 6 ? Donne 1 au 9 pour faire 10…', ['14', '15', '16'], 1, '10 + 5 = 15. Faire 10 d’abord, c’est l’astuce des paresseux intelligents.'],
    ['9 × 7 ? Passe par 10 × 7.', ['63', '70', '61'], 0, '70 − 7 = 63. Un calcul difficile est souvent un calcul facile, un peu corrigé.'] ] },
  plumix: { nom: 'Plumix', c: '#6A3FC4', mot: 'J’ai des plumes ET des pattes. Même moi, je ne sais pas ce que je suis.', q: [
    ['En anglais, « bird », c’est…', ['un oiseau', 'un ours', 'un bateau'], 0, 'Bird, l’oiseau. Et Big Bird, c’est un grand oiseau jaune de la télévision.'],
    ['« Butterfly » veut dire papillon. Mais « butter » tout seul ?', ['l’aile', 'le beurre', 'la fleur'], 1, 'Le beurre ! Mot à mot : une mouche à beurre. Personne ne sait vraiment pourquoi.'],
    ['Quel mot anglais vient du vieux français « bacon » ?', ['bacon', 'breakfast', 'egg'], 0, 'Le mot a traversé la mer avec les Normands, puis il est revenu en France. Les mots prennent aussi le bateau.'] ] },
  barli: { nom: 'Bärli', c: '#7D5130', mot: 'Guten Tag ! Je dormais. Un ours, ça dort : c’est du travail.', q: [
    ['En allemand, « Danke », c’est…', ['merci', 'bonjour', 'pardon'], 0, 'Danke, merci. En anglais, thank : tu entends, ce sont des cousins ?'],
    ['« Handschuh », c’est « Hand » et « Schuh » : main et chaussure. Alors c’est…', ['un gant', 'une botte', 'une bague'], 0, 'Une chaussure pour la main : un gant ! L’allemand colle les mots comme des briques.'],
    ['« Einundzwanzig », c’est « un et vingt ». Quel nombre ?', ['12', '21', '120'], 1, '21 : l’unité d’abord ! En vieux français, on disait aussi « vingt et un ». Chacun son ordre.'] ] },
  leiwchen: { nom: 'Léiwchen', c: '#E07A1F', mot: 'Moien ! Je suis un lion. Un petit, mais un lion quand même.', q: [
    ['« Moien », en luxembourgeois, c’est…', ['bonjour', 'au revoir', 'merci'], 0, 'Bonjour ! Le mot vient du matin, mais on le dit toute la journée.'],
    ['« Merci » en luxembourgeois ? Un piège…', ['Merci', 'Danke', 'Thanks'], 0, 'Merci ! Le luxembourgeois a pris des mots à ses deux voisins. C’est malin.'],
    ['Quelles sont les trois langues officielles du Luxembourg ?', ['luxembourgeois, français, allemand', 'luxembourgeois, anglais, portugais', 'français, italien, allemand'], 0, 'Oui ! Un petit pays, trois langues officielles, et beaucoup d’autres dans la cour de récréation.'] ] },
  cavalin: { nom: 'Cavalin', c: '#8a6a12', mot: 'J’avance de deux cases et une de côté. Pour aller tout droit, c’est l’horreur.', q: [
    ['Rouge, bleu, rouge, bleu, rouge… et après ?', ['rouge', 'bleu', 'vert'], 1, 'Bleu. Tu as trouvé la règle : maintenant, tu peux deviner le centième !'],
    ['1, 2, 4, 8… et après ?', ['10', '12', '16'], 2, '16 : on double. Plie une feuille de papier : les épaisseurs doublent pareil. Essaie d’aller à 8 plis !'],
    ['Tous les chats dorment. Félix dort. Félix est-il un chat ?', ['oui, c’est sûr', 'non, jamais', 'on ne peut pas savoir'], 2, 'Félix est peut-être ton papa ! « Tous les chats dorment » ne dit rien de ceux qui ne sont pas des chats.'] ] },
  poussik: { nom: 'Poussik', c: '#2F8F45', mot: 'Chut… je suis une plante. Enfin, presque.', q: [
    ['De quoi une plante a-t-elle besoin ?', ['d’eau et de lumière', 'de chocolat', 'de chaussures'], 0, 'D’eau, de lumière et d’air. Les chaussures, c’est pour toi, dans la boue.'],
    ['Comment connaît-on l’âge d’un arbre coupé ?', ['on compte ses cernes', 'on compte ses feuilles', 'on lui demande'], 0, 'Un cerne par an : large si l’année était bonne, fin s’il a eu soif. L’arbre écrit son journal.'],
    ['D’où vient presque tout le bois d’un arbre ?', ['de la terre', 'de l’air et de l’eau', 'du soleil, qui se transforme en bois'], 1, 'Du gaz carbonique de l’air, et de l’eau ! Van Helmont a fait pousser un saule cinq ans : la terre du pot avait à peine maigri.'] ] }
};
const { hypot, atan2, floor, random } = Math;
export const jour = (d = new Date()) => floor((d - d.getTimezoneOffset() * 60000) / 864e5);
export function choisir(places, j = jour()) { const F = Object.keys(CREATURES), l = []; let g = (j * 2654435761) >>> 0; const suite = () => (g = (Math.imul(g ^ (g >>> 15), 2246822519) + 1013904223) >>> 0) / 4294967296; for (let i = 0, k = 0; l.length < 3 && i < 200; i++) { const p = places[floor(suite() * places.length)]; if (!p || l.some(q => hypot(q.x - p[0], q.z - p[1]) < 140 - i * .6)) continue; l.push({ x: p[0], z: p[1], f: F[(j * 3 + k++) % 6], n: l.length, dx: suite() * 20 - 10, dz: suite() * 20 - 10 }); } return l; }
export async function cachees(THREE, ville, places, o) {
  const liste = choisir(places), objet = new THREE.Group(), { $ } = o; liste.forEach(q => { q.cle = jour() + '-' + ville + '-' + q.n; }); let fini = false, charge = null, avant = null;
  async function poser(q) { q.la = 1; charge = charge || import('../academia/js/jeu3d/creatures3d.js'); try { const c = await (await charge).creerCreature(q.f + '1'); if (!c || fini) return; q.c = c; c.objet.position.set(q.x, o.h(q.x, q.z), q.z); c.objet.scale.setScalar(.8); objet.add(c.objet); } catch (e) { q.la = 2; console.warn('creature', e.message); } }
  function parler(q) {
    o.enFace(() => q);
    const K = CREATURES[q.f], cle = jour() + '-' + ville + '-' + q.n, deja = (o.M.trouvees || {}).cle === jour() && o.M.trouvees[cle], n = Math.min(2, o.niveau()), Q = K.q[n]; if (q.c) q.c.jouer('joie');
    const fin = () => { const c = o.M.carnet || {}, m = Object.keys(CREATURES).length; o.carte({ nom: K.nom, texte: 'Trouvé ! Une autre sera cachée ailleurs demain.', suite: [...(o.ami() === q.f ? [] : [['Viens avec moi !', () => { o.adopter(q.f); o.fermer(); }]]), ['Continuer', o.fermer, o.ami() !== q.f], ['Aller dans son monde', () => o.visiter('academia'), true]] }); const p = document.createElement('p'); p.className = 'comptoir'; p.textContent = 'Dans ton carnet : {n} créatures sur {m}.'.replace('{n}', Object.keys(c).length).replace('{m}', m); $('carte').appendChild(p); };
    if (deja) return o.carte({ nom: K.nom, texte: 'Alors, tu reviens me voir ?', suite: [...(o.ami() === q.f ? [] : [['Viens avec moi !', () => { o.adopter(q.f); o.fermer(); }]]), ['Continuer', o.fermer, o.ami() !== q.f], ['Aller dans son monde', () => o.visiter('academia'), true]] });
    o.carte({ nom: K.nom, texte: K.mot, suite: [['Continuer', () => { o.carte({ nom: K.nom, texte: Q[0] }); let faux = 0; Q[1].map((t, i) => [t, i]).sort(() => random() - .5).forEach(([t, i]) => { const b = o.bouton($('choix'), t, () => { if (i !== Q[2]) { faux++; b.disabled = true; b.classList.add('faux'); return o.Son.bruit('non'); } [...$('choix').children].forEach(k => { k.disabled = true; }); b.classList.add('juste'); o.Son.bruit('juste'); if (q.c) q.c.jouer('joie'); if (!o.M.trouvees || o.M.trouvees.cle !== jour()) o.M.trouvees = { cle: jour() }; o.M.trouvees[cle] = 1; (o.M.carnet = o.M.carnet || {})[q.f] = 1; o.garder(); if (!faux) o.gagner('creature-' + q.f + n, n); $('texte').textContent = Q[3]; if (o.M.age < 9) o.Son.dire(Q[3]); o.bouton($('suite'), 'Continuer', fin); }); }); }]] });
  }
  return { objet, liste, parler,
    temps(t, dt, pos) { for (const q of liste) { const d = hypot(q.x - pos.x, q.z - pos.z); if (d < 55 && !q.la) poser(q); if (!q.c) continue; q.c.objet.visible = d < 60; if (d < 60) { if (d < 9) { const a = atan2(pos.x - q.x, pos.z - q.z), e = q.c.objet.rotation; e.y += atan2(Math.sin(a - e.y), Math.cos(a - e.y)) * Math.min(1, dt * 5); if (q !== avant && d < 6) { avant = q; q.c.jouer('joie'); } } q.c.temps(dt); } } },
    proche(pos) { const q = liste.find(k => k.c && hypot(k.x - pos.x, k.z - pos.z) < 2.6 && Math.abs(k.c.objet.position.y - pos.y) < 2.5); return q ? { t: 'Dire bonjour', f: () => parler(q) } : null; }, fin() { fini = true; } };
}
