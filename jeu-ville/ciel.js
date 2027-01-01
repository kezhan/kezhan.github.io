/* Creatures that fly: they glide above the roofs, all day, the same ones for the two cities. Whistle and one comes down; with wings on one's back, one can also catch it up there. Imaginary, and said so. Models: academia/js/jeu3d.
 * ciel(THREE, places, o) → { objet, liste, temps(t, dt, pos, enAir), proche(pos), siffler(), fin() } ; places: [[x, z]] ; o: { h(x, z), passe, M, carte, bouton, fermer, gagner, piece(n), niveau, garder, Son, dire, $, adopter, ami() } */
const { sin, cos, hypot, atan2, min, max, random, PI } = Math;
export const VOLANTES = [
  { f: 'poussik2', nom: 'Ailette', petit: 'poussik', mot: 'Tu as sifflé ? J’ai cru que c’était un merle. Il siffle mieux, sans vouloir te vexer.', q: [
    ['Pour monter, un oiseau pousse l’air vers…', ['le bas', 'le haut'], 0, 'Vers le bas ! Il pousse l’air en bas, l’air le pousse en haut. Essaie avec tes bras. Un peu plus vite…'],
    ['Pourquoi beaucoup d’os d’oiseaux sont-ils creux ?', ['pour être légers', 'pour ranger des graines', 'parce qu’ils sont vieux'], 0, 'Légers et solides, avec de petites poutres dedans, comme un pont. La nature est bonne ingénieure.'],
    ['Un oiseau deux fois plus grand partout : son poids est multiplié par…', ['2', '4', '8'], 2, '2 × 2 × 2 = 8 pour le poids, mais 2 × 2 = 4 seulement pour les ailes. Voilà pourquoi les éléphants marchent.'] ] },
  { f: 'plumix3', nom: 'Plume-au-vent', petit: 'plumix', mot: 'Attention, j’atterris ! Dans la vie, décoller est facile. C’est la suite qui compte.', q: [
    ['Quel animal vole, mais n’est pas un oiseau ?', ['la chauve-souris', 'le moineau', 'la poule'], 0, 'La chauve-souris ! Elle a des poils et boit du lait, petite. Son aile est une main, avec des doigts immenses.'],
    ['Icare vole trop haut, le soleil fait fondre sa cire. Et en vrai, plus on monte…', ['plus il fait chaud', 'plus il fait froid', 'rien ne change'], 1, 'Plus froid : environ 6 degrés de moins par kilomètre. La cire d’Icare aurait tenu ! Mais l’histoire parle surtout d’écouter son père.'],
    ['À 10 km de haut, il fait environ −50 °C. S’il fait 15 °C au sol, combien perd-on par kilomètre ?', ['6,5 °C', '5 °C', '10 °C'], 0, 'De 15 à −50, il y a 65 degrés. 65 ÷ 10 = 6,5 °C par kilomètre. Emporte un pull.'] ] },
  { f: 'leiwchen3', nom: 'Lion-des-nuages', petit: 'leiwchen', mot: 'Un lion avec des ailes. Oui, je sais. À Venise, il y en a un en haut d’une colonne, et personne ne lui demande rien.', q: [
    ['Qui a volé en premier dans une montgolfière, en 1783 ?', ['un mouton, un canard et un coq', 'un roi', 'un lion'], 0, 'Un mouton, un canard et un coq, à Versailles ! Pour le canard, ce n’était pas vraiment nouveau.'],
    ['Pourquoi une montgolfière monte-t-elle ?', ['l’air chaud est plus léger', 'le feu la pousse', 'elle a peur du sol'], 0, 'L’air chaud prend plus de place pour le même poids : il est plus léger que l’air froid autour, et il monte. Comme un bouchon dans l’eau.'],
    ['Un avion lourd vole. Que fait surtout son aile ?', ['elle dévie l’air vers le bas', 'elle contient un gaz léger', 'elle bat très vite'], 0, 'Elle dévie beaucoup d’air vers le bas, et l’air la pousse vers le haut. Sors ta main bien à plat dans le vent, et penche-la : tu sens l’aile.'] ] }
];
export function ciel(THREE, places, o) {
  const objet = new THREE.Group(), { $ } = o, liste = []; let charge = null, fini = false, dite = 0, tour = 0;
  VOLANTES.forEach((K, n) => { const p = places[(n * 7 + 3) % (places.length || 1)]; if (p) liste.push({ K, n, x: p[0], z: p[1], cx: p[0], cz: p[1], y: 0, a: n * 2.1, r: 13 + n * 4, cap: 0, mode: 'plane', t: 0, c: null }); });
  async function poser(q) { q.la = 1; charge = charge || import('../academia/js/jeu3d/creatures3d.js'); try { const c = await (await charge).creerCreature(q.K.f); if (!c || fini) return; q.c = c; c.objet.scale.setScalar(1.15); c.objet.traverse(x => { if (x.name === 'aileG') q.g = x; if (x.name === 'aileD') q.d = x; }); q.y = o.h(q.x, q.z) + 21; objet.add(c.objet); } catch (e) { q.la = 2; console.warn('creature', e.message); } }
  const loin = (q, p) => hypot(q.x - p.x, q.z - p.z);
  function rencontre(q) {
    o.enFace(() => q);
    const K = q.K, n = min(2, o.niveau()), Q = K.q[n], fait = 'vole-' + q.n + '-' + n; q.mode = 'parle'; if (q.c) q.c.jouer('joie');
    const fin = () => { o.carte({ nom: K.nom, texte: 'Je remonte ! Mon petit cousin, lui, adorerait se promener avec toi.', suite: [...(o.ami() === K.petit ? [] : [['Qu’il vienne !', () => { o.adopter(K.petit); partir(q); o.fermer(); }]]), ['Bon vol !', () => { partir(q); o.fermer(); }, o.ami() !== K.petit]] }); const p = document.createElement('p'); p.className = 'note'; p.textContent = 'Cette créature est imaginaire. Mais lève le nez, en été : les martinets, eux, volent des mois sans se poser. Dorment-ils en volant ? Les savants cherchent encore.'; $('carte').appendChild(p); };
    o.carte({ nom: K.nom, texte: q.haut ? 'Tu m’as rattrapée en plein ciel ! Personne ne l’avait jamais fait. Enfin, personne sans plumes.' : K.mot, suite: [['Continuer', () => { o.carte({ nom: K.nom, texte: Q[0] }); let faux = 0; Q[1].map((t, i) => [random(), t, i]).sort((a, b) => a[0] - b[0]).forEach(([, t, i]) => { const b = o.bouton($('choix'), t, () => { if (i !== Q[2]) { faux++; b.disabled = true; b.classList.add('faux'); return o.Son.bruit('non'); } [...$('choix').children].forEach(k => { k.disabled = true; }); b.classList.add('juste'); o.Son.bruit('juste'); if (q.c) q.c.jouer('joie'); if (!faux) o.gagner(fait, n); if (q.haut) o.piece(3); $('texte').textContent = Q[3]; if (o.M.age < 9) o.Son.dire(Q[3]); o.bouton($('suite'), 'Continuer', fin); $('carte').scrollTop = 0; }); }); }]] });
  }
  function partir(q) { q.mode = 'monte'; q.t = 0; q.haut = false; q.repos = 40; }
  function siffler(q, pos) { o.Son.bruit('oiseau'); q.mode = 'descend'; q.t = 0; const a = q.a; for (const k of [0, 1, -1, 2, -2, 3]) { const X = pos.x + sin(a + k) * 2, Z = pos.z + cos(a + k) * 2; if (o.passe(pos.x, pos.z, pos.y, X, Z)) { q.vers = [X, Z]; return; } } q.vers = [pos.x, pos.z]; }
  return { objet, liste, siffler: pos => siffler(liste[0], pos),
    proche(pos, enAir) { const q = liste.filter(k => k.c && k.mode === 'plane' && !(k.repos > 0) && loin(k, pos) < 26).sort((a, b) => loin(a, pos) - loin(b, pos))[0], s = liste.find(k => k.mode === 'pose' && loin(k, pos) < 4); if (s) return { t: 'Lui parler', f: () => rencontre(s) }; return q && !enAir ? { t: 'Siffler vers le ciel', f: () => siffler(q, pos) } : null; },
    temps(t, dt, pos, enAir, cache) {
      objet.visible = !cache; if (cache) return; tour++;
      for (const q of liste) {
        const d = loin(q, pos); if (!q.la && d < 130) { poser(q); continue; } if (!q.c) continue; q.t += dt; if (q.repos > 0) q.repos -= dt; const x0 = q.x, z0 = q.z, sol = o.h(q.x, q.z); let bat = .5, vite = 7, pique = 0;
        if (q.mode === 'plane') { q.a += dt * 5 / q.r; q.x = q.cx + sin(q.a) * q.r; q.z = q.cz + cos(q.a) * q.r; if (tour % 12 === q.n || q.hy === undefined) q.hy = sol + 21; q.y += (q.hy + sin(t * .7 + q.n) * 1.2 - q.y) * min(1, dt); if (sin(t * .5 + q.n * 2) > .1) { bat = .12; vite = 2; }
          if (!dite && d < 30 && !(q.repos > 0) && !o.M.sifflet) { dite = 1; o.M.sifflet = 1; o.garder(); o.dire('Quelque chose vole au-dessus de toi… Essaie de siffler !', 6000); }
          if (enAir && hypot(d, q.y - pos.y) < 3.4) { q.haut = true; rencontre(q); } }
        else if (q.mode === 'descend') { const k = 1 - Math.exp(-dt * 1.5), but = o.h(q.vers[0], q.vers[1]), lx = q.vers[0] - q.x, lz = q.vers[1] - q.z; q.x += lx * k; q.z += lz * k; q.y += (but - q.y) * k; vite = 13; bat = .9; pique = .3; if (hypot(lx, lz) < .3 && q.y - but < .25 || q.t > 6) { q.x = q.vers[0]; q.z = q.vers[1]; q.y = but; q.mode = 'pose'; q.t = 0; q.c.jouer('joie'); } }
        else if (q.mode === 'monte') { q.y += dt * 6; q.x += sin(q.cap) * dt * 3; q.z += cos(q.cap) * dt * 3; vite = 14; bat = 1; pique = -.35; if (q.y > sol + 20) { q.mode = 'plane'; q.cx = q.x - sin(q.a) * q.r; q.cz = q.z - cos(q.a) * q.r; } }
        else { bat = 0; q.y = q.haut ? q.y : sol; if (q.mode === 'pose' && (q.t > 25 || d > 16)) partir(q); if (q.mode === 'parle' && q.t > 2 && $('carte').hidden) partir(q); if (q.haut) { bat = .8; vite = 11; } }
        const dx = q.x - x0, dz = q.z - z0, vise = q.mode === 'pose' || q.mode === 'parle' ? atan2(pos.x - q.x, pos.z - q.z) : hypot(dx, dz) > .002 ? atan2(dx, dz) : q.cap; q.cap += atan2(sin(vise - q.cap), cos(vise - q.cap)) * min(1, dt * 5);
        q.c.objet.position.set(q.x, q.y, q.z); q.c.objet.rotation.set(pique, q.cap, q.mode === 'plane' ? .16 : 0); q.c.temps(dt, 0); if (bat && q.g) ailes(q, t, vite, bat);
      }
    },
    fin() { fini = true; objet.removeFromParent(); } };
}
// the wings beat: open wide, then up and down
export function ailes(q, t, vite, bat) { const a = .15 + sin(t * vite) * bat * .75; q.g.rotation.set(0, .1, -a); if (q.d) q.d.rotation.set(0, -.1, a); }
