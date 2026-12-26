// Mission fusée — les missions. Chaque mission est un petit récit : on plante le décor, on donne une consigne,
// on attend le geste de l'enfant, on explique s'il se trompe, on fête quand c'est réussi.
// Les faits (distances, durées, vitesses, gravité) sont relus dans outils/LISEZMOI.md.
import { THREE, V3, E, $, Son, dire, vue, viser, anime, attends, chaque, promesse, doigt, rai, fumee, feu, dose, etincelles, hasard, borne, mel, doux, scene, cam, calme } from './moteur.js';
import { G, F, astres, aller, remonte, allume, habille, pose, copieAstro, amarreLunaire, montre, acteur, orbite, hLune, trace, RT, dirSoleil, lieux } from './monde.js';
import { M9, ICO9, nettoie9 } from './missions9.js';
import { typo, etat, consigne, aide, cacheAide, explique, choisir, bouton, toucher, pointe, tableau, jauge, tenu, manette, actions, glissiere, grand, range, voile, fete } from './interface.js';

const v3 = (x, y, z) => new V3(x, y, z);
const A4 = () => E.age === 4;
const nombre = n => String(Math.round(n)).replace(/\B(?=(\d{3})+(?!\d))/g, '\u202f');
const virgule = (x, n = 1) => x.toFixed(n).replace('.', ',');
const blanc = [1, .96, .9, .8], gris = [.82, .82, .86, 0];

// ------------------------------------------------------------------ la fusée en pièces
const BASES = { etage1: 0, appoints: .1, etage2: 5.47, vaisseau: 8.75, coiffe: 9.12 };
const objs = n => n === 'appoints' ? [F.p.appoint_g, F.p.appoint_d] : n === 'coiffe' ? [F.p.coiffe_g, F.p.coiffe_d] : [F.p[n]];
const PIECES = {
  etage1: { nom: 'le premier étage', c: 'Ça, c’est le gros étage', q4: 'Touche le plus gros morceau : il va tout en bas.', court: 'Le plus gros, tout en bas',
    q: 'Quelle pièce porte les plus gros réservoirs et les cinq moteurs qui soulèvent toute la fusée ? Elle va tout en bas.', r: 'le premier étage : cinq moteurs et d’énormes réservoirs pour arracher la fusée du sol', fait: 'Le premier étage pousse le plus fort : au départ, il soulève tout le reste.' },
  appoints: { nom: 'les fusées d’appoint', c: 'Ça, ce sont les fusées d’appoint',
    q: 'Quelles pièces se fixent sur les côtés du premier étage pour pousser encore plus fort au décollage ?', r: 'les fusées d’appoint : elles se fixent sur les côtés et aident à décoller', fait: 'Les fusées d’appoint aident pendant les premières minutes, puis on les lâche.' },
  etage2: { nom: 'le deuxième étage', c: 'Ça, c’est le petit étage', q4: 'Maintenant, le petit étage : il se pose sur le gros.', court: 'Le petit étage, par-dessus',
    q: 'Quelle pièce s’allumera plus haut, quand le premier étage sera vide et lâché ? Elle n’a qu’un seul moteur.', r: 'le deuxième étage : il prend le relais en altitude, avec un seul moteur', fait: 'Le deuxième étage s’allume en altitude, quand le premier est vide.' },
  vaisseau: { nom: 'la capsule', c: 'Ça, c’est la capsule', q4: 'Puis la capsule : c’est là que s’assoit l’astronaute.', court: 'La capsule de l’astronaute',
    q: 'Quelle pièce emporte l’équipage ? Elle a des hublots.', r: 'la capsule : c’est là que voyage l’équipage', fait: 'La capsule continue le voyage quand tous les étages sont lâchés.' },
  coiffe: { nom: 'la coiffe', c: 'Ça, c’est le chapeau pointu', q4: 'Et le chapeau pointu, tout en haut !', court: 'Le chapeau pointu, tout en haut',
    q: 'Quelle pièce pointue recouvre la capsule pour la protéger du frottement de l’air pendant la montée ?', r: 'la coiffe : ce capuchon pointu protège la capsule pendant la traversée de l’air', fait: 'La coiffe fend l’air. Une fois dans l’espace, elle ne sert plus : on la largue.' }
};
function scenePas(pieces, o = {}) {
  aller('pas'); remonte(pieces); montre(F.g);
  G.passerelle.rotation.y = o.passerelle ? 0 : 1.25;
  astres.dome.material.uniforms.uAlt.value = 0;
  viser({ cible: v3(0, 5, 0), dist: 46, az: o.az || .12, el: .16, champ: 40 }, true);
}
async function monteEnPlace(n, d) {
  const os = objs(n), yh = BASES[n] > 1 ? 3 : (n === 'appoints' ? 1.5 : 2.5), bas = k => k * k;
  Son.prise();
  await anime(.6, k => os.forEach(o => { o.position.y = mel(d.y, yh, k); }));
  await anime(.9, k => os.forEach(o => { o.position.x = mel(d.x, 0, k); o.position.z = mel(d.z, 0, k); }));
  await anime(.5, k => os.forEach(o => { o.position.y = mel(yh, 0, k); }), bas);
  Son.clac(); etincelles(34, v3(0, BASES[n] + .4, 0), 2.6, .6); vue.secousse = .1;
}
async function assembler() {
  const a4 = A4(), ordre = a4 ? ['etage1', 'etage2', 'vaisseau', 'coiffe'] : ['etage1', 'appoints', 'etage2', 'vaisseau', 'coiffe'];
  scenePas(ordre);
  const angles = (a4 ? [-56, -30, 30, 56] : [-62, -40, -19, 19, 40, 62]).sort(() => Math.random() - .5), place = {};
  ordre.forEach((n, i) => {
    const a = angles[i] * Math.PI / 180;
    place[n] = v3(13.5 * Math.sin(a), -1.5 - BASES[n], 13.5 * Math.cos(a) * .8 + 1);
    for (const o of objs(n)) o.position.copy(place[n]);
  });
  viser({ cible: v3(0, 3.6, 2), dist: 44, az: .06, el: .24 }, true);
  for (let i = 0; i < ordre.length; i++) {
    const n = ordre[i], P = PIECES[n];
    etat.etape = n;
    if (a4) consigne(P.court, (i === 0 ? 'On construit la fusée ! ' : '') + P.q4); else consigne(P.q);
    await toucher(ordre.slice(i).map(m => ({ nom: m, objet: objs(m)[0], aussi: objs(m).slice(1), bon: m === n,
      aide: a4 ? PIECES[m].c + '. Ce morceau ira plus haut ! ' + P.q4 : PIECES[m].c.replace('gros étage', 'premier étage').replace('petit étage', 'deuxième étage').replace('le chapeau pointu', 'la coiffe') + ' : ' + PIECES[m].r.split(' : ')[1] + '. Relis bien la question.' })));
    cacheAide();
    await monteEnPlace(n, place[n]);
    viser({ cible: v3(0, 3.6 + i * .9, 2 - i * .5) });
    if (!a4) await explique(P.fait);
  }
  G.passerelle.rotation.y = 1.25;
  anime(1.2, k => { G.passerelle.rotation.y = mel(1.25, 0, k); });
  viser({ cible: v3(0, 6, 0), dist: 40, el: .12 }); vue.tourne = .22;
  if (!a4) {
    consigne('Pourquoi construit-on une fusée en plusieurs étages ?');
    await choisir([
      { t: 'Pour lâcher les réservoirs vides et s’alléger', ok: true },
      { t: 'Pour emporter plus de passagers', aide: 'Non : l’équipage voyage seulement dans la capsule, tout en haut. Les étages, eux, sont remplis de carburant.' },
      { t: 'Pour faire plus joli', aide: 'Elle est jolie, mais ce n’est pas la raison ! Pense à ce que devient un réservoir une fois vide.' }]);
    await explique('Oui ! Un réservoir vide ne sert plus à rien et pèse lourd. On le lâche : la fusée, plus légère, accélère mieux.');
  }
  consigne(a4 ? 'La fusée est prête !' : 'La fusée est assemblée, du premier étage à la coiffe.', a4 ? 'Bravo ! La fusée est prête.' : undefined);
  await fete(v3(0, 10, 0));
  await attends(1.6);
}

// ------------------------------------------------------------------ la combinaison
const TENUE = {
  combi: { nom: 'la combinaison', c: 'Ça, c’est la combinaison', q4: 'D’abord la combinaison : le grand habit blanc.', court: 'La combinaison blanche',
    q: 'Dehors, il fait brûlant au soleil et glacial à l’ombre. Quelle pièce protège tout le corps ?', fait: 'La combinaison garde le corps à bonne température, et de l’air tout autour de lui.' },
  botte: { nom: 'les bottes', c: 'Ça, ce sont les bottes', q4: 'Maintenant les grosses bottes.', court: 'Les grosses bottes',
    q: 'Le sol de la Lune est couvert de poussière et de cailloux. Quelle pièce protège les pieds ?', fait: 'Les bottes ont de grosses semelles : elles laissent de belles empreintes dans la poussière.' },
  gant: { nom: 'les gants', c: 'Ça, ce sont les gants', q4: 'Puis les gants, pour les mains.', court: 'Les gants',
    q: 'Quelle pièce protège les mains tout en laissant tenir les outils ?', fait: 'Les gants sont épais : attraper un outil avec, c’est tout un entraînement !' },
  sac: { nom: 'le sac à dos', c: 'Ça, c’est le sac à dos', q4: 'Le gros sac à dos : dedans, il y a l’air pour respirer.', court: 'Le sac à dos, avec l’air',
    q: 'Dans l’espace, il n’y a pas d’air. Quelle pièce emporte l’air à respirer ?', fait: 'Le sac à dos contient l’oxygène : de quoi respirer plusieurs heures dehors.' },
  casque: { nom: 'le casque', c: 'Ça, c’est le casque', q4: 'Et pour finir, le casque tout rond !', court: 'Le casque, pour finir',
    q: 'Quelle pièce garde l’air autour de la tête et laisse voir dehors ?', fait: 'Le casque est fermé : l’air reste dedans, et la visière laisse voir tout autour.' }
};
const boiteVue = new THREE.Box3(), boiteUne = new THREE.Box3();
function boiteVisible(racine) {
  boiteVue.makeEmpty(); racine.updateWorldMatrix(true, true);
  racine.traverse(o => { if (!o.isMesh) return; let p = o, vu = true; while (p) { if (!p.visible) vu = false; p = p.parent; } if (vu) boiteVue.union(boiteUne.setFromObject(o)); });
  return boiteVue.clone();
}
let etals = null;
async function habiller() {
  const a4 = A4(), a = G.astro, ordre = ['combi', 'botte', 'gant', 'sac', 'casque'];
  aller('vestiaire'); montre(a.racine);
  a.racine.position.set(0, .06, 0); a.racine.rotation.set(0, 0, 0); a.racine.scale.setScalar(1);
  habille(a, []); pose(a, { bg: .42, bd: -.42 });
  viser({ cible: v3(0, 1.5, 0), dist: 9.3, az: 0, el: .1, champ: 40 }, true);
  if (!etals) { etals = {}; for (const k of ordre) { etals[k] = copieAstro(); acteur(etals[k].racine); } }
  const OU = { combi: [-1.55, 0, -1.9], botte: [-2.85, .1, -.35], gant: [-2.85, 1.63, -.35], casque: [2.85, 1.63, -.35], sac: [2.85, .1, -.35] };
  for (const k of ordre) {
    const e = etals[k], r = e.racine;
    r.visible = true; r.position.set(0, 0, 0); r.rotation.set(0, 0, 0); r.scale.setScalar(1); habille(e, [k], true); pose(e, { bg: .42, bd: -.42 });
    const b = boiteVisible(r), c = b.getCenter(new V3());
    r.position.set(OU[k][0] - c.x, k === 'combi' ? .06 : OU[k][1] - b.min.y, OU[k][2] - c.z);
    r.userData.depart = r.position.clone();
    if (!r.userData.repere) r.userData.repere = acteur(new THREE.Object3D());
    r.userData.repere.position.copy(boiteVisible(r).getCenter(new V3())); r.userData.repere.position.y = boiteVisible(r).max.y; r.userData.repere.visible = true;
  }
  const mis = [];
  for (const k of ordre) {
    const P = TENUE[k];
    etat.etape = k;
    if (a4) consigne(P.court, (mis.length ? '' : 'On habille l’astronaute ! ') + P.q4); else consigne(P.q);
    await toucher(ordre.filter(m => !mis.includes(m)).map(m => ({ nom: m, objet: etals[m].racine, cible: etals[m], bon: m === k,
      point: () => boiteVisible(etals[m].racine).getCenter(new V3()), fleche: etals[m].racine.userData.repere,
      aide: TENUE[m].c + '. ' + (a4 ? 'Ce sera pour après. ' + P.q4 : 'Ce n’est pas la pièce qu’il faut ici. Relis bien la question.') })));
    cacheAide();
    const r = etals[k].racine, d = r.userData.depart;
    await anime(.7, t => { r.position.lerpVectors(d, a.racine.position, t); r.position.y += Math.sin(t * Math.PI) * .6; });
    r.visible = false; mis.push(k); habille(a, mis);
    Son.clac(); etincelles(26, v3(0, k === 'botte' ? .3 : k === 'casque' ? 1.9 : 1.2, .3), 1.2, .28);
    if (!a4) await explique(P.fait); else await attends(.5);
  }
  if (!a4) {
    consigne('Dans l’espace, le Soleil éblouit bien plus que sur Terre. Que rabat l’astronaute devant ses yeux ?');
    await choisir([
      { t: 'Une visière dorée', ok: true },
      { t: 'Un petit rideau', aide: 'Un rideau flotterait partout ! C’est une partie du casque, qui brille comme de l’or.' },
      { t: 'Rien du tout', aide: 'Sans protection, la lumière du Soleil abîmerait ses yeux. Le casque a ce qu’il faut.' }]);
    await anime(.9, k => { a.or.rotation.x = mel(-1.15, 0, k); });
    await explique('La visière dorée est comme une paire de lunettes de soleil géante : elle arrête la lumière trop forte.');
    consigne('Sans air, le son ne voyage pas. Dehors, comment deux astronautes se parlent-ils ?');
    await choisir([
      { t: 'Par radio', ok: true },
      { t: 'En criant très fort', aide: 'Même en criant, on n’entendrait rien : le son doit traverser quelque chose, comme l’air ou l’eau. Entre eux deux, il n’y a que du vide.' },
      { t: 'En tapant dans leurs mains', aide: 'Sans air, taper dans ses mains ne fait aucun bruit ! Il faut quelque chose qui traverse le vide.' }]);
    await explique('Par radio ! Les ondes radio, elles, traversent le vide. Il y a un micro et des écouteurs dans le casque.');
    await anime(.6, k => { a.or.rotation.x = mel(0, -1.15, k); });
  }
  consigne(a4 ? 'L’astronaute peut partir !' : 'Combinaison complète : on peut sortir dans l’espace.', a4 ? 'Bravo ! L’astronaute peut partir.' : undefined);
  salue(a); vue.tourne = .2;
  await fete(v3(0, 2.4, 0));
  await attends(1.8);
}
function salue(a) { chaque(() => { a.bras_d.rotation.z = -2.5 + Math.sin(E.t * 7) * .3; a.racine.position.y = .06 + Math.abs(Math.sin(E.t * 4)) * .08; }); }

// ------------------------------------------------------------------ le décollage
const P = new V3(), W = new V3();
function fumeeSol(n, y) {
  // la fumée file au ras du sol tout autour du pas de tir, puis monte doucement en s'éclaircissant
  for (let k = dose(n); k > 0; k--) {
    const a = hasard(0, 6.283), v = hasard(7, 21);
    P.set(Math.cos(a) * 1.2, -1.25 + hasard(0, .5), Math.sin(a) * 1.2);
    W.set(Math.cos(a) * v, hasard(.2, 2.4), Math.sin(a) * v * .8);
    fumee.emet(P, W, hasard(2.6, 4.6), hasard(1.4, 2.4), hasard(5.5, 10), [1, .97, .92, .5], [.86, .86, .9, 0], 1.3, -hasard(.2, .9));
  }
  // et, tant que la fusée est près du sol, le feu des moteurs s'étale sous elle
  if (y < 9) for (let k = dose(n * .7); k > 0; k--) {
    const a = hasard(0, 6.283), v = hasard(5, 14);
    P.set(Math.cos(a) * .7, -1.05, Math.sin(a) * .7); W.set(Math.cos(a) * v, hasard(0, 1.6), Math.sin(a) * v);
    feu.emet(P, W, hasard(.35, .8), hasard(1.2, 2), hasard(2.4, 3.8), [1, .72, .32, .5], [1, .3, .08, 0], 2, 0);
  }
}
function trainee(n, bas) {
  for (let k = dose(n); k > 0; k--) {
    P.copy(bas).add(W.set(hasard(-.6, .6), hasard(-1, 0), hasard(-.6, .6)));
    W.set(hasard(-1.5, 1.5), hasard(-9, -3), hasard(-1.5, 1.5));
    fumee.emet(P, W, hasard(4, 7), hasard(1.6, 2.4), hasard(7, 12), [1, .9, .75, .7], gris, .9, -.3);
  }
}
/** La fusée quitte le pas de tir : flammes, fumée, grondement, et la caméra qui la suit dans le ciel. */
function decolle(o = {}) {
  allume('etage1', 1); if (o.appoints) allume('appoints', 1);
  Son.moteur(1); Son.sourd();
  let t = 0, y = 0, vy = 0, fini = false;
  const bas = new V3();
  const p = promesse(ok => chaque(dt => {
    t += dt;
    if (t > 1.1) { if (y < 700) vy += (1.1 + .55 * (t - 1.1)) * dt; y += vy * dt; }
    F.g.position.y = y;
    vue.secousse = Math.max(vue.secousse, t < 4.5 ? .32 : .1);
    if (y < 34) fumeeSol(y < 10 ? 6 : 3, y);
    if (y > 3) trainee(3, bas.set(0, y - 6, 0));
    vue.b.cible.set(0, 5 + y * .94, 0); vue.b.dist = Math.min(46 + y * .42, 120); vue.b.el = mel(.16, -.34, Math.min(1, y / 110));
    astres.dome.material.uniforms.uAlt.value = Math.min(.55, y / 420);
    Son.moteur(Math.max(.35, 1 - y / 320));
    if (t > (o.duree || 11.5) && (!o.tantQue || !o.tantQue())) { fini = true; ok(); return false; }
  }));
  return p;
}
async function monteABord(a) {
  montre(a.racine); habille(a, ['combi', 'botte', 'gant', 'sac', 'casque']); pose(a);
  a.racine.position.set(0, 10.45, -2.7); a.racine.rotation.set(0, 0, 0); a.racine.scale.setScalar(1);
  viser({ cible: v3(0, 11.3, -1.8), dist: 9.5, az: .75, el: .12 }, true);
  const arret = chaque(() => { a.bras_d.rotation.z = -2.5 + Math.sin(E.t * 7) * .3; });
  await attends(2.4);
  arret(); pose(a);
  await anime(1.1, k => { a.racine.position.z = mel(-2.7, -1.2, k); a.racine.scale.setScalar(1 - k * .7); });
  a.racine.visible = false; Son.clac();
  await anime(1.3, k => { G.passerelle.rotation.y = mel(0, 1.25, k); });
}
async function rebours() {
  scenePas(['etage1', 'etage2', 'vaisseau', 'coiffe'], { passerelle: true });
  consigne('L’astronaute monte à bord', 'L’astronaute monte à bord. Dis-lui au revoir !');
  await monteABord(G.astro);
  viser({ cible: v3(0, 5.5, 0), dist: 44, az: .2, el: .14 });
  consigne('Compte à l’envers : 10, 9, 8…', 'Compte à l’envers, de dix jusqu’à zéro. Touche le dix !');
  const pave = $('pave'); pave.textContent = ''; pave.hidden = false;
  const b = {};
  for (let n = 10; n >= 0; n--) { b[n] = document.createElement('button'); b[n].type = 'button'; b[n].className = 'chiffre'; b[n].textContent = n; b[n].dataset.n = n; pave.appendChild(b[n]); }
  etat.attente = 'pave';
  for (let n = 10; n >= 0; n--) {
    etat.etape = 'compte-' + n;
    await promesse(ok => {
      for (let m = 0; m <= 10; m++) b[m].onclick = () => {
        if (m === n) { ok(); return; }
        b[m].classList.remove('non'); void b[m].offsetWidth; b[m].classList.add('non'); b[n].classList.add('suivant');
        aide(n === 10 ? 'On commence par 10, le plus grand ! Il brille.' : `On compte à l’envers : après ${n + 1}, c’est ${n}. Il brille !`);
      };
    });
    cacheAide(); b[n].classList.remove('suivant'); b[n].classList.add('fait');
    grand(n); Son.bip(n === 0); dire(String(n), false);
    if (n === 3) { allume('etage1', .25); Son.moteur(.25); }
    if (n <= 3 && n > 0) fumeeSol(16, 0);
    await attends(.55);
  }
  pave.hidden = true; etat.attente = '';
  consigne('Décollage !');
  setTimeout(() => grand(null), 900);
  await decolle();
  await voile(true, true);
}
async function poussee() {
  scenePas(['etage1', 'etage2', 'vaisseau', 'coiffe']);
  viser({ cible: v3(0, 5.5, 0), dist: 44, az: .2, el: .14 }, true);
  consigne('La fusée pèse 300 tonnes. Elle ne décolle que si ses moteurs poussent plus fort que son poids. Règle la poussée, puis allume !');
  tableau([{ id: 'poids', nom: 'Poids' }, { id: 'pousse', nom: 'Poussée' }]);
  jauge('poids', 300 / 450, '300 t');
  let moteurs = 150, paire = false, total = 0;
  const maj = () => { total = moteurs + (paire ? 160 : 0); jauge('pousse', total / 450, total + ' t', total > 300 ? 'bon' : 'mal'); etat.total = total; };
  glissiere('Moteurs', 0, 250, moteurs, 10, v => v + ' t', v => { moteurs = v; maj(); });
  while (true) {
    etat.attente = 'actions';
    await promesse(ok => actions([
      { t: paire ? 'Retirer les deux fusées d’appoint' : 'Ajouter deux fusées d’appoint (2 × 80 t)', id: 'bAppoint', f: bt => { paire = !paire; F.p.appoint_g.visible = F.p.appoint_d.visible = paire; if (paire) { Son.clac(); etincelles(20, v3(0, 3, 0), 3, .5); } bt.textContent = typo(paire ? 'Retirer les deux fusées d’appoint' : 'Ajouter deux fusées d’appoint (2 × 80 t)'); maj(); } },
      { t: 'Allumer les moteurs', rouge: true, id: 'bAllumer', f: ok }]));
    actions(null); $('glisse').hidden = true; cacheAide();
    for (let n = 3; n >= 1; n--) { grand(n); Son.bip(false); await attends(.6); }
    grand(null); Son.bip(true);
    if (total > 300) break;
    allume('etage1', Math.max(.15, moteurs / 250) * .8); if (paire) allume('appoints', .8);
    Son.moteur(.6); const arret = chaque(() => { fumeeSol(4, 0); vue.secousse = .12; });
    await attends(2.4);
    arret(); allume('etage1', 0); allume('appoints', 0); Son.moteur(0);
    aide(total === 300 ? 'Poussée 300 t, poids 300 t : égalité ! La fusée ne pèse plus sur le sol, mais elle ne monte pas. Il faut dépasser le poids.'
      : `Poussée ${total} t, poids 300 t : la poussée est plus petite que le poids, la fusée reste clouée au sol. ` + (moteurs >= 250 && !paire ? 'Les moteurs sont déjà à fond : ajoute des fusées d’appoint !' : 'Il faut pousser plus fort que 300 t.'));
    $('glisse').hidden = false;
  }
  consigne(`Poussée ${total} t contre poids 300 t : la fusée s’arrache du sol !`);
  let question = true;
  const vol = decolle({ appoints: paire, tantQue: () => question, duree: 9 });
  await attends(5);
  consigne('En brûlant son carburant, la fusée devient de plus en plus légère. Avec la même poussée, que fait-elle ?');
  await choisir([
    { t: 'Elle accélère de plus en plus', ok: true },
    { t: 'Elle ralentit', aide: 'Au contraire ! La poussée reste la même, mais il y a moins de poids à soulever.' },
    { t: 'Rien ne change', aide: 'Si : chaque seconde, les moteurs brûlent énormément de carburant. La fusée s’allège, donc…' }]);
  await explique('Oui : même poussée, moins de poids, donc la fusée file de plus en plus vite.');
  question = false; tableau(null);
  await vol;
  await voile(true, true);
}

// ------------------------------------------------------------------ la montée : on lâche les étages vides
const MILIEU = { etage1: 6.6, etage2: 9.3, vaisseau: 10.2 };
function lache(n, vers) {
  const dir = v3(0, 1, 0).applyQuaternion(F.g.quaternion);
  objs(n).forEach((o, i) => {
    scene.attach(o);
    const cote = v3(n === 'etage1' || n === 'etage2' ? 0 : (i ? 1 : -1), 0, 0).applyQuaternion(F.g.quaternion).add(v3(0, 0, n === 'coiffe' ? (i ? -1 : 1) * 0 : 0));
    const vit = dir.clone().multiplyScalar(-vers).addScaledVector(cote, n === 'coiffe' ? 4.5 : 2.6), tourne = v3(hasard(-.3, .3), hasard(-.2, .2), (i ? -1 : 1) * hasard(.25, .6));
    let t = 0;
    chaque(dt => { t += dt; o.position.addScaledVector(vit, dt); o.rotation.x += tourne.x * dt; o.rotation.y += tourne.y * dt; o.rotation.z += tourne.z * dt; if (t > 7) { o.visible = false; return false; } });
  });
  Son.clac(); Son.pop();
  etincelles(26, v3(0, BASES[n] + (n === 'coiffe' ? 2 : 6), 0).applyQuaternion(F.g.quaternion).add(F.g.position), 2.5, .5, [1, .95, .8]);
}
async function separer() {
  const a4 = A4();
  aller('espace', { terre: [0, -RT - 24, 0, 1] }); G.station.visible = false;
  remonte(a4 ? ['etage1', 'etage2', 'vaisseau', 'coiffe'] : undefined); montre(F.g);
  const vol = { alt: 24, incl: .45, milieu: 6.6, v: a4 ? 2000 : 1500, km: 12 };
  const ciel0 = new THREE.Color('#4f8fd6'), ciel1 = new THREE.Color('#02030a');
  viser({ cible: v3(0, 0, 0), dist: 36, az: .5, el: .1, champ: 40 }, true);
  chaque(dt => {
    const k = borne((vol.alt - 24) / 30, 0, 1);
    scene.background.copy(ciel0).lerp(ciel1, k); astres.etoiles.material.uniforms.uOp.value = k;
    astres.pivot.position.y = -RT - vol.alt; orbite.v = .0012 + .0035 * vol.v / 28000;
    F.g.rotation.z = -vol.incl;
    F.g.position.set(-Math.sin(vol.incl) * vol.milieu, -Math.cos(vol.incl) * vol.milieu, 0);
  });
  const monte = (d, alt, incl, milieu) => { const a = { ...vol }; return anime(d, k => { vol.alt = mel(a.alt, alt, k); vol.incl = mel(a.incl, incl, k); vol.milieu = mel(a.milieu, milieu, k); }, k => k, true); };
  allume('etage1', 1); if (!a4) allume('appoints', 1);
  Son.moteur(.8, true); vue.secousse = .06;
  const tremble = chaque(() => { if (F.feux.etage1.cible > 0) vue.secousse = Math.max(vue.secousse, .05); });
  if (a4) {
    // 4 ans : trois gestes simples, la pièce à lâcher est montrée du doigt après une hésitation
    const cibles = bon => ['etage1', 'etage2', 'coiffe'].filter(n => objs(n)[0].parent === F.g).map(n => ({ nom: n, objet: objs(n)[0], aussi: objs(n).slice(1), bon: n === bon,
      aide: n === 'etage2' ? 'Pas lui : le petit étage a encore du carburant. ' + (bon === 'etage1' ? 'Lâche le gros, tout en bas.' : 'Lâche le chapeau pointu.') : n === 'coiffe' ? 'Pas encore le chapeau : il protège la capsule. Lâche le gros étage, tout en bas.' : 'Celui-là pousse encore !' }));
    monte(7, 38, .7, 6.6);
    consigne('Le gros étage est vide : touche-le !', 'Le gros étage est vide. Il est lourd et ne sert plus. Touche-le pour le lâcher !');
    etat.etape = 'etage1'; await toucher(cibles('etage1')); cacheAide();
    allume('etage1', 0); lache('etage1', 5); allume('etage2', 1); vol.v = 9000;
    monte(6, 58, .95, 9.3); viser({ dist: 30 });
    await explique('Bravo ! La fusée est plus légère. Le petit étage s’allume.');
    consigne('Presque plus d’air : touche le chapeau !', 'Ici, il n’y a presque plus d’air. Le chapeau pointu ne sert plus. Touche-le pour l’ouvrir !');
    etat.etape = 'coiffe'; await toucher(cibles('coiffe')); cacheAide();
    lache('coiffe', 1.5); vol.v = 16000;
    monte(6, 78, 1.2, 9.3);
    await explique('Le chapeau s’ouvre en deux. Voilà la capsule !');
    consigne('Le petit étage est vide : touche-le !', 'Le petit étage est vide à son tour. Touche-le pour le lâcher !');
    etat.etape = 'etage2'; await toucher(cibles('etage2')); cacheAide();
  } else {
    tableau([{ id: 'alt', nom: 'Altitude', sansBarre: true }, { id: 'vit', nom: 'Vitesse', sansBarre: true }, { id: 'res', nom: 'Réservoir', zone: [0, .12] }]);
    const affiche = chaque(() => { jauge('alt', 0, nombre(vol.km) + ' km'); jauge('vit', 0, nombre(vol.v / 100) + '00 km/h'); });
    /** Un étage brûle pendant d secondes ; il faut le lâcher quand son réservoir est vide (ni avant, ni longtemps après). */
    const brule = async (n, nomRes, d, v1, km1, alt1, incl1, feux) => {
      etat.etape = n;
      let res = 1, clic = null, tard = 0, dit = false;
      const v0 = vol.v, km0 = vol.km, alt0 = vol.alt, incl0 = vol.incl;
      actions([{ t: 'Lâcher ' + PIECES[n].nom, rouge: true, id: 'bLacher', f: () => { if (clic) clic(); } }]);
      await promesse(ok => {
        const arret = chaque(dt => {
          if (res > 0) { res = Math.max(0, res - dt / d); const k = 1 - res; vol.v = mel(v0, v1, k); vol.km = mel(km0, km1, k); vol.alt = mel(alt0, alt1, k); vol.incl = mel(incl0, incl1, k);
            if (res === 0) { feux.forEach(f => allume(f, n === 'appoints' && f === 'etage1' ? 1 : 0)); if (n !== 'appoints') Son.moteur(0); } }
          else { tard += dt; if (tard > 3 && !dit) { dit = true; aide('Réservoir vide ! Il ne pousse plus et il pèse lourd pour rien : lâche-le vite.'); } }
          jauge('res', res, nomRes + ' ' + Math.round(res * 100) + ' %', res <= .12 ? 'bon' : '');
          etat.res = res;
        });
        clic = () => {
          if (res > .12) { aide(`Trop tôt : il reste ${Math.round(res * 100)} % de carburant dans ce réservoir, ce serait du gâchis. Attends qu’il soit vide.`); return; }
          arret(); ok();
        };
      });
      actions(null); cacheAide();
    };
    consigne('Chaque réservoir se vide en poussant. Dès qu’il est vide, lâche-le : il ne pousse plus et il pèse lourd pour rien.');
    await brule('appoints', 'Appoints', 7, 5500, 45, 36, .62, ['appoints', 'etage1']);
    lache('appoints', 3);
    await explique('Les fusées d’appoint retombent. Le premier étage continue de pousser.');
    await brule('etage1', '1er étage', 8, 9500, 75, 50, .85, ['etage1']);
    lache('etage1', 5); allume('etage2', 1); Son.moteur(.5, true); monte(3, 56, .95, 9.3); viser({ dist: 30 });
    await explique('Le deuxième étage s’allume. Dehors, il ne fait presque plus de bruit : il n’y a plus assez d’air pour porter le son.');
    etat.etape = 'coiffe';
    consigne('110 km d’altitude : il n’y a presque plus d’air. La coiffe ne protège plus rien et elle pèse lourd. Largue-la !');
    vol.km = 110; vol.v = 11000;
    await promesse(ok => actions([{ t: 'Larguer la coiffe', rouge: true, id: 'bLacher', f: ok }]));
    actions(null); lache('coiffe', 1.5);
    await explique('La coiffe s’ouvre en deux et s’éloigne. Voilà la capsule !');
    consigne('Dernier réservoir ! Lâche le deuxième étage dès qu’il est vide.');
    await brule('etage2', '2e étage', 9, 28000, 400, 84, 1.38, ['etage2']);
    affiche();
  }
  tremble(); allume('etage2', 0); lache('etage2', 4); Son.moteur(0); vol.v = 28000; vol.km = 400;
  monte(4, 90, 1.5, 10.2); viser({ dist: 19, az: .7, el: .18 });
  await attends(1);
  anime(1.6, k => F.ailes.forEach(a => a.scale.set(1, 1, Math.max(.001, k))));
  Son.oui();
  if (a4) { consigne('Tu es dans l’espace !', 'Bravo ! Tu es dans l’espace. Regarde : la Terre est toute ronde et toute bleue.'); await attends(3); }
  else {
    await explique('Moteur coupé : 28 000 km/h à 400 km d’altitude. La capsule déploie ses panneaux solaires.');
    await newton();
  }
  viser({ dist: 24, az: 1.0, el: .3 }); vue.tourne = .12;
  await fete(v3(0, 0, 0));
  await attends(2);
}
/** L'expérience de la bonne vitesse : trop lente, la capsule retombe ; à 28 000 km/h, elle tombe tout autour de la Terre. */
let ligne = null;
async function newton() {
  await voile(true);
  tableau(null); F.g.visible = false; scene.background.set('#02030a'); astres.etoiles.material.uniforms.uOp.value = 1;
  const Rm = 30, km = Rm / 6371;
  astres.pivot.position.set(0, 0, 0); astres.pivot.scale.setScalar(Rm / RT);
  const tient = chaque(() => { astres.pivot.position.set(0, 0, 0); orbite.v = 0; });
  const c = G.capsule; c.visible = true; c.scale.setScalar(2.4);
  if (!ligne) { ligne = acteur(new THREE.Line(new THREE.BufferGeometry().setAttribute('position', new THREE.BufferAttribute(new Float32Array(1500 * 3), 3)), new THREE.LineBasicMaterial({ color: 0xffd36a }))); ligne.frustumCulled = false;
    // la même trajectoire en pointillés épais, pour qu'on la voie bien sur un petit écran
    const pts = new THREE.Points(ligne.geometry, new THREE.PointsMaterial({ color: 0xffd36a, size: 5, sizeAttenuation: false })); pts.frustumCulled = false; ligne.add(pts); }
  ligne.visible = true; ligne.geometry.setDrawRange(0, 0);
  const place = (x, y, vx, vy) => { c.position.set(x * km, y * km, 0); c.rotation.z = Math.atan2(vy, vx) + Math.PI; };
  place(0, 6771, 1, 0);
  viser({ cible: v3(0, 21, 0), dist: 84, az: 0, el: .05 }, true);
  await voile(false);
  consigne('Et si la capsule allait moins vite ? Essaie : à quelle vitesse faut-il aller pour tourner autour de la Terre sans retomber ?');
  etat.etape = 'vitesse';
  const essai = async (v) => {
    // la vraie loi de la chute : la Terre attire la capsule vers son centre
    let x = 0, y = 6771, vx = v, vy = 0, t = 0, angle = 0; const pts = [x * km, y * km, 0], MU = 398600, pas = 4;
    while (pts.length < 4470) {
      const r = Math.hypot(x, y), a = -MU / (r * r * r);
      vx += a * x * pas; vy += a * y * pas; x += vx * pas; y += vy * pas; t += pas;
      angle = Math.atan2(x, y); pts.push(x * km, y * km, 0);
      if (Math.hypot(x, y) < 6371 || (t > 3000 && angle > -.02 && angle < .05)) break;
    }
    const n = pts.length / 3, tour = Math.hypot(x, y) >= 6371;
    ligne.geometry.attributes.position.array.set(pts); ligne.geometry.attributes.position.needsUpdate = true;
    viser(tour ? { cible: v3(0, 0, 0), dist: 150 } : { cible: v3(Math.min(18, x * km * .5), 22, 0), dist: 70 });
    await anime(tour ? 7 : 2.2 + n / 400, k => { const i = Math.min(n - 1, Math.floor(k * (n - 1))); ligne.geometry.setDrawRange(0, i + 1); place(pts[i * 3] / km, pts[i * 3 + 1] / km, i ? pts[i * 3] - pts[i * 3 - 3] : 1, i ? pts[i * 3 + 1] - pts[i * 3 - 2] : 0); }, k => k, true);
    return tour;
  };
  while (true) {
    etat.attente = 'actions';
    const v = await promesse(ok => actions([10000, 20000, 28000].map(kmh => ({ t: nombre(kmh) + ' km/h', id: 'v' + kmh, f: () => ok(kmh) }))));
    actions(null); cacheAide();
    const tour = await essai(v === 28000 ? 7.67 : v / 3600);
    if (tour) break;
    Son.sourd();
    aide(v === 10000 ? 'À 10 000 km/h, la capsule retombe presque tout de suite : la Terre l’attire vers le sol.' : 'À 20 000 km/h, elle va plus loin… mais elle finit quand même par retomber. Il faut aller encore plus vite.');
    await attends(1.2); viser({ cible: v3(0, 21, 0), dist: 84 }); place(0, 6771, 1, 0); ligne.geometry.setDrawRange(0, 0);
  }
  Son.oui();
  await explique('À 28 000 km/h, la capsule tombe toujours… mais la Terre est ronde : le sol se dérobe sous elle aussi vite qu’elle tombe. Elle tombe tout autour de la Terre. C’est ça, être en orbite !');
  consigne('Dans la capsule, tout flotte. Pourquoi ?');
  await choisir([
    { t: 'Tout tombe en même temps, autour de la Terre', ok: true },
    { t: 'Il n’y a plus de gravité à 400 km', aide: 'Si, elle est toujours là ! À 400 km, la Terre attire presque aussi fort qu’au sol. C’est elle qui courbe la trajectoire.' },
    { t: 'L’air de la capsule porte les objets', aide: 'Non : l’air est bien trop léger pour ça. Il y a aussi de l’air dans ta chambre, et rien n’y flotte ! Pense à la chute.' }]);
  await explique('Oui ! La capsule et tout ce qu’elle contient tombent ensemble, sans jamais toucher le sol. Alors tout flotte.');
  await voile(true);
  tient(); ligne.visible = false;
  astres.pivot.position.set(0, -RT - 90, 0); astres.pivot.scale.setScalar(1); orbite.v = .0035;
  c.scale.setScalar(1); c.position.set(0, 0, 0); c.rotation.set(0, 0, 0);
  viser({ cible: v3(-3, 0, 0), dist: 20, az: .9, el: .25 }, true);
  consigne('Te voilà en orbite : tu fais le tour de la Terre en une heure et demie !');
  await voile(false);
}

// ------------------------------------------------------------------ l'amarrage à la station
const PORT = 6.2;
let guides = null;
function sceneStation(o = {}) {
  aller('espace', o); amarreLunaire(); montre(G.capsule);
  G.capsule.scale.setScalar(1); G.capsule.rotation.set(0, 0, 0);
  G.ailes.forEach(a => { a.rotation.z = .83; }); G.lumStation.color.setScalar(1);
  if (!guides) {
    guides = acteur(new THREE.Group());
    for (let i = 0; i < 3; i++) { const t = new THREE.Mesh(new THREE.TorusGeometry(1.25 + i * .25, .05, 8, 40), new THREE.MeshBasicMaterial({ color: 0x7dffb0, transparent: true, opacity: .75 - i * .18, toneMapped: false })); t.rotation.y = Math.PI / 2; t.position.x = PORT + .6 + i * 2.6; guides.add(t); }
  }
}
function jetLateral(c, dy, dz) {
  for (let k = dose(2); k > 0; k--) { P.copy(c.position).add(W.set(1.6, 0, 0)); W.set(hasard(-.3, .3), -dy * 5 + hasard(-.5, .5), -dz * 5 + hasard(-.5, .5)); feu.emet(P, W, .35, .25, .7, [.8, .9, 1, .7], [.6, .8, 1, 0]); }
}
async function accoste(c, e, d) {
  const d0 = d, e0 = { ...e };
  await anime(2.6, k => { c.position.set(PORT + mel(d0, 0, k), mel(e0.y, 0, k), mel(e0.z, 0, k)); }, k => 1 - (1 - k) * (1 - k), true);
  Son.clac(); Son.sourd(); vue.secousse = .12; etincelles(40, v3(PORT, 0, 0), 2, .4, [.6, 1, .8]);
  guides.visible = false;
}
async function amarrer() {
  const a4 = A4(), c = G.capsule;
  sceneStation(); guides.visible = true;
  const e = { y: a4 ? 3.4 : 3.5, z: a4 ? 4.2 : -2.5 }, vl = { y: a4 ? 0 : .22, z: a4 ? 0 : -.16 };
  let d = a4 ? 15 : 30, vd = 0;
  c.position.set(PORT + d, e.y, e.z);
  if (a4) {
    viser({ cible: v3(11, .5, 0), dist: 24, az: Math.PI / 2 - .62, el: .2, champ: 40 }, true);
    consigne('Glisse la capsule devant le rond vert', 'Voilà la station ! Pose ton doigt sur la capsule, et fais-la glisser devant le rond vert.');
    etat.etape = 'glisser';
    let but = { ...e }, tenue = 0, attente = 0, pris = false;
    const plan = new THREE.Plane(v3(1, 0, 0), 0), pt = new V3();
    doigt.glisse = (x, y, phase) => {
      if (phase === 'fin') { pris = false; return; }
      plan.constant = -c.position.x;
      if (rai(x, y).ray.intersectPlane(plan, pt)) { but = { y: borne(pt.y, -6, 7), z: borne(pt.z, -9, 9) }; pris = true; attente = 0; }
    };
    etat.capsule = () => ({ e, d });
    await promesse(ok => chaque(dt => {
      const k = 1 - Math.exp(-dt * 5);
      e.y += (but.y - e.y) * k; e.z += (but.z - e.z) * k;
      c.position.set(PORT + d, e.y, e.z); c.rotation.x = Math.sin(E.t * .8) * .05;
      const ecart = Math.hypot(e.y, e.z);
      tenue = ecart < 1.15 ? tenue + dt : 0;
      guides.children.forEach((g, i) => g.material.color.set(ecart < 1.15 ? 0xffffff : 0x7dffb0));
      attente += dt;
      if (attente > 11) { attente = 0; aide('Pose ton doigt sur la capsule et fais-la glisser jusqu’au rond vert.', true); pointe(guides.children[0]); }
      if (tenue > .6) { ok(); return false; }
    }));
    doigt.glisse = null; pointe(null); cacheAide(); Son.oui();
    consigne('Bien en face ! On avance…');
    await accoste(c, e, d);
  } else {
    viser({ cible: v3(PORT + d - 7, .6, 0), dist: 15, az: Math.PI / 2 - .42, el: .2, champ: 44 }, true);
    consigne('Avec les flèches, amène le point jaune au centre du viseur : la capsule sera en face du port. Puis avance doucement : au contact, moins de 0,8 m/s.');
    tableau([{ id: 'dist', nom: 'Distance', sansBarre: true }, { id: 'vit', nom: 'Vitesse', zone: [0, .8 / 3] }, { id: 'ecart', nom: 'Écart', sansBarre: true }]);
    $('viseur').hidden = false;
    manette([{ croix: true, touches: [{ k: 'haut', t: '▲', nom: 'Jet vers le haut' }, { k: 'gauche', t: '◀', nom: 'Jet vers la gauche' }, { k: 'bas', t: '▼', nom: 'Jet vers le bas' }, { k: 'droite', t: '▶', nom: 'Jet vers la droite' }] },
      { touches: [{ k: 'frein', t: 'Freiner' }, { k: 'avance', t: 'Avancer', rouge: true }] }]);
    etat.etape = 'piloter';
    etat.capsule = () => ({ e, d, vd, vl });
    let recule = false, sonJet = 0, reculs = 0;
    await promesse(ok => chaque(dt => {
      if (!recule) {
        const ay = (tenu.haut ? 1 : 0) - (tenu.bas ? 1 : 0), az = (tenu.gauche ? 1 : 0) - (tenu.droite ? 1 : 0);
        vl.y = borne(vl.y + ay * .8 * dt, -2, 2); vl.z = borne(vl.z + az * .8 * dt, -2, 2);
        vd = borne(vd + ((tenu.avance ? 1 : 0) - (tenu.frein ? 1 : 0)) * .55 * dt, -1, 3);
        if (ay || az || tenu.avance || tenu.frein) { jetLateral(c, ay, az); sonJet -= dt; if (sonJet <= 0) { Son.jet(); sonJet = .22; } }
        e.y = borne(e.y + vl.y * dt, -9, 9); e.z = borne(e.z + vl.z * dt, -9, 9); d = Math.min(34, d - vd * dt);
        if (Math.abs(e.y) >= 9) vl.y = 0; if (Math.abs(e.z) >= 9) vl.z = 0; if (d >= 34 && vd < 0) vd = 0;
      }
      c.position.set(PORT + d, e.y, e.z);
      vue.b.cible.set(PORT + d - 7, .6 + e.y * .5, e.z * .5);
      // après trois essais manqués, l'ordinateur de bord aide un peu : la tolérance s'élargit (sans le dire)
      const large = Math.min(3, Math.max(0, reculs - 2)), ecart = Math.hypot(e.y, e.z), bon = ecart < .7 + large * .2, vMax = .8 + large * .2;
      jauge('dist', 0, virgule(Math.max(0, d)) + ' m'); jauge('vit', Math.abs(vd) / 3, virgule(vd) + ' m/s', vd <= .8 ? 'bon' : 'mal'); jauge('ecart', 0, virgule(ecart) + ' m', bon ? 'bon' : 'mal');
      $('point').style.transform = `translate(${borne(-e.z / 6, -1, 1) * 4.2}em, ${borne(-e.y / 6, -1, 1) * 4.2}em)`; $('viseur').classList.toggle('bon', bon);
      if (d <= 0 && !recule) {
        if (bon && vd <= vMax) { ok(); return false; }
        recule = true; reculs++; Son.jet();
        aide(!bon ? `Pas en face : la capsule est à ${virgule(ecart)} m du centre. L’ordinateur de bord la fait reculer : ramène le point jaune dans le rond vert avant d’avancer.`
          : `Trop vite : ${virgule(vd)} m/s ! Au contact, il faut moins de 0,8 m/s. L’ordinateur de bord fait reculer la capsule : freine avant d’arriver.`);
        const d0 = d; vd = 0; vl.y = vl.z = 0;
        anime(1.8, k => { d = mel(d0, 12, k); }, doux, true).then(() => { recule = false; }, () => {});
      }
    }));
    manette(null); $('viseur').hidden = true; tableau(null); cacheAide(); Son.oui();
    await accoste(c, e, 0);
    await explique('Amarrage réussi ! Dans le vide, rien ne freine : chaque petit coup de jet te fait glisser jusqu’à ce que tu donnes un coup dans l’autre sens.');
  }
  consigne(a4 ? 'Bien accroché à la station !' : 'La capsule est verrouillée : on peut ouvrir la porte et entrer dans la station.', a4 ? 'Clac ! La capsule est bien accrochée à la station. Bravo !' : undefined);
  viser({ cible: v3(0, 0, 0), dist: 42, az: .6, el: .32 }); vue.tourne = .1;
  await fete(v3(PORT, 0, 0));
  await attends(2.2);
}

// ------------------------------------------------------------------ dans la station
const CHOSES = {
  pomme: { nom: 'la pomme', c: 'Ça, c’est la pomme', i: 'elle est rouge et ronde' }, gourde: { nom: 'la gourde', c: 'Ça, c’est la gourde', i: 'elle est grise, avec une paille' },
  ourson: { nom: 'l’ourson', c: 'Ça, c’est l’ourson', i: 'il est marron et tout doux' }, cle: { nom: 'la clé', c: 'Ça, c’est la clé', i: 'elle est en métal, avec un manche rouge' },
  lampe: { nom: 'la lampe', c: 'Ça, c’est la lampe', i: 'elle est jaune' }, tablette: { nom: 'la tablette', c: 'Ça, c’est la tablette' }, brosse: { nom: 'la brosse à dents', c: 'Ça, c’est la brosse à dents' },
  sachet: { nom: 'le repas en sachet', c: 'Ça, c’est un repas en sachet' }, biscuit: { nom: 'le biscuit', c: 'Ça, c’est un biscuit' }, couchage: { nom: 'le sac de couchage', c: 'Ça, c’est le sac de couchage' }
};
function sceneDedans(noms, taille) {
  const a = G.astro;
  aller('dedans'); montre(a.racine);
  habille(a, []); a.racine.scale.setScalar(1); a.racine.position.set(10.2, -.9, -.5); a.racine.rotation.set(.15, -1.0, .2);
  viser({ cible: v3(7.5, 0, 0), dist: 5.3, az: -Math.PI / 2, el: 0, champ: 50 }, true);
  const places = [0, 1, 2, 3, 4, 5, 6].map(i => [i % 2 ? 7.9 : 7.1, Math.sin(i * .898 + .3) * 1.3, Math.cos(i * .898 + .3) * 1.38]).sort(() => Math.random() - .5).concat([[8.3, -.1, .1]]);
  noms.forEach((n, i) => {
    const o = G.o[n]; o.visible = true; o.scale.setScalar(taille * (n === 'tablette' ? .8 : 1));
    o.userData = { p: v3(...places[i]), ph: hasard(0, 6), vr: v3(hasard(-.5, .5), hasard(-.5, .5), hasard(-.4, .4)), libre: true };
    o.position.copy(o.userData.p);
  });
  chaque(dt => {
    const t = E.t;
    for (const n of noms) { const o = G.o[n], u = o.userData; if (!u.libre) continue;
      o.position.set(u.p.x + Math.sin(t * .35 + u.ph) * .22, u.p.y + Math.sin(t * .5 + u.ph * 2) * .16, u.p.z + Math.cos(t * .4 + u.ph) * .18);
      o.rotation.set(Math.sin(t * .5 + u.ph) * .3, -Math.PI / 2 + Math.sin(t * .37 + u.ph * 2) * .5, u.vr.z + Math.sin(t * .43 + u.ph * 3) * .3); }
    a.racine.position.y = -.9 + Math.sin(t * .6) * .12; a.racine.rotation.z = .2 + Math.sin(t * .4) * .08;
    pose(a, { bg: .9 + Math.sin(t * .7) * .15, bd: -.9 - Math.sin(t * .8) * .15, bgx: -.5, bdx: -.5, jgx: .35 + Math.sin(t * .5) * .1, jdx: -.1, tx: -.1 });
  });
  return a;
}
async function attrape(o, a) {
  o.userData.libre = false;
  const d = o.position.clone(), s = o.scale.x, but = a.racine.position.clone().add(v3(-.3, 1.1, .5));
  Son.pop(); etincelles(18, d, .8, .22);
  await anime(.75, k => { o.position.lerpVectors(d, but, k); o.scale.setScalar(s * (1 - k * .75)); });
  o.visible = false; Son.oui();
}
async function attraper() {
  const cherche = ['pomme', 'ourson', 'gourde', 'lampe', 'cle'], tous = cherche.concat(['tablette', 'brosse']);
  const a = sceneDedans(tous, 1.9);
  consigne('Dans la station, tout flotte !', 'Te voilà dans la station. Ici, tout flotte ! Aide l’astronaute à tout rattraper.');
  await attends(5);
  const restants = tous.slice();
  for (const n of cherche) {
    const C = CHOSES[n];
    etat.etape = n;
    consigne('Attrape ' + C.nom + ' !');
    await toucher(restants.map(m => ({ nom: m, objet: G.o[m], bon: m === n, aide: CHOSES[m].c + '. Cherche ' + C.nom + ' : ' + C.i + '.' })));
    cacheAide(); restants.splice(restants.indexOf(n), 1);
    await attrape(G.o[n], a);
  }
  consigne('Tout est rangé !', 'Bravo ! Tout est rangé. Dans la station, on flotte, comme l’astronaute.');
  await fete(a.racine.position.clone().add(v3(0, 1, 0)), 40);
  await attends(2);
}
async function vivre() {
  // d'abord dehors : les panneaux solaires
  sceneStation(); G.capsule.position.set(PORT, 0, 0);
  viser({ cible: v3(0, 0, 0), dist: 50, az: .55, el: .4, champ: 40 }, true);
  const sx = dirSoleil.x, sy = dirSoleil.y, n = Math.hypot(sx, sy);
  let p = 0;
  consigne('La station fabrique son électricité avec la lumière du Soleil. Tourne les panneaux solaires pour qu’ils reçoivent le plus de lumière possible.');
  tableau([{ id: 'elec', nom: 'Électricité', zone: [.97, 1] }]);
  etat.etape = 'panneaux';
  glissiere('Panneaux', 0, 180, 150, 1, v => v + '°', v => {
    const a = v * Math.PI / 180; G.ailes.forEach(x => { x.rotation.z = a; });
    p = Math.max(0, (Math.cos(a) * sx + Math.sin(a) * sy) / n);
    G.lumStation.color.setScalar(.12 + .88 * p); jauge('elec', p, Math.round(p * 100) + ' %', p >= .97 ? 'bon' : '');
    etat.elec = p;
  });
  while (true) {
    await bouton('C’est bon !');
    if (p >= .97) break;
    aide(p < .3 ? 'Les panneaux tournent presque le dos au Soleil : ils ne reçoivent presque rien. Tourne-les encore.' : `Seulement ${Math.round(p * 100)} % : les panneaux sont de travers. Mets-les bien face au Soleil.`);
  }
  $('glisse').hidden = true; Son.oui();
  await explique('Parfait ! Bien face au Soleil, les panneaux reçoivent le plus de lumière : la station a de l’électricité pour ses lampes, ses ordinateurs et sa cuisine.');
  await voile(true); tableau(null);
  // puis dedans : manger, boire, dormir
  const noms = ['sachet', 'biscuit', 'gourde', 'brosse', 'tablette', 'cle'], a = sceneDedans(noms, 1.7);
  const sac = G.o.couchage; sac.visible = true; sac.scale.setScalar(1); sac.position.set(9.9, -.1, -1.82); sac.rotation.set(0, 0, 0); sac.userData = { libre: false };
  await voile(false);
  const etapes = [
    { bon: 'sachet', q: 'Tu as faim. Que choisis-tu pour manger sans semer des miettes partout ?', fait: 'Un repas en sachet : on l’ouvre à peine, rien ne s’échappe. Certains plats se réchauffent, d’autres se mangent en ajoutant de l’eau.',
      aides: { biscuit: 'Le biscuit fait des miettes : elles flotteraient partout, jusque dans les appareils… ou dans les yeux !' } },
    { bon: 'gourde', q: 'Tu as soif. Ici, l’eau ne coule pas : elle forme des boules qui flottent. Avec quoi bois-tu ?', fait: 'Une gourde souple avec une paille : l’eau reste enfermée jusqu’à la bouche.', aides: {} },
    { bon: 'couchage', q: 'C’est l’heure de dormir. Où t’installes-tu pour ne pas dériver dans toute la station pendant ton sommeil ?', fait: 'Dans un sac de couchage attaché au mur ! Il n’y a ni haut ni bas : on peut dormir debout.', aides: {} }];
  const restants = noms.concat(['couchage']);
  for (const e of etapes) {
    etat.etape = e.bon; consigne(e.q);
    await toucher(restants.map(m => ({ nom: m, objet: G.o[m], bon: m === e.bon, aide: e.aides[m] || CHOSES[m].c + ' : ce n’est pas ce qu’il faut ici. Relis bien la question.' })));
    cacheAide();
    if (e.bon === 'couchage') { Son.oui(); etincelles(30, sac.position, 1.5, .3); } else { restants.splice(restants.indexOf(e.bon), 1); await attrape(G.o[e.bon], a); }
    await explique(e.fait);
  }
  consigne('La station fait le tour de la Terre en 90 minutes environ. En une journée (24 heures), combien de fois environ voit-on le Soleil se lever ?');
  await choisir([
    { t: '16 fois', ok: true },
    { t: '1 fois', aide: 'Une seule fois, c’est sur Terre. La station, elle, fait un tour complet en 1 h 30 : à chaque tour, un lever de Soleil.' },
    { t: '2 fois', aide: 'Bien plus ! Un tour dure 1 h 30. Compte combien de tours tiennent dans 24 heures.' }], false);
  await explique('Environ 16 tours par jour, donc environ 16 levers et 16 couchers de Soleil ! Pour dormir, chacun s’installe dans une petite cabine bien sombre.');
  consigne('Tu sais vivre dans une station spatiale !');
  await fete(a.racine.position.clone().add(v3(0, 1, 0)), 40);
  await attends(2);
}

// ------------------------------------------------------------------ par le hublot (4 ans)
let reperes = null;
async function hublot() {
  aller('espace', { terre: [-473, -330, -765, .42], sol: [.62, .03, .76], lune: [-.52, .15, -.84, 9000, 620] }); G.station.visible = false;
  $('jeu').classList.add('hublot');
  const vueA = { cible: v3(0, 0, 0), dist: 1, az: .554, el: .15, champ: 58 }, vueB = { az: .554 + Math.PI + .13 };
  viser(vueA, true); vue.vite = 1.6;
  if (!reperes) {
    reperes = acteur(new THREE.Group());
    reperes.soleil = new THREE.Mesh(new THREE.SphereGeometry(520, 12, 8), new THREE.MeshBasicMaterial({ visible: false })); reperes.add(reperes.soleil);
    const c = document.createElement('canvas'); c.width = c.height = 64; const x = c.getContext('2d'), g = x.createRadialGradient(32, 32, 0, 32, 32, 32);
    g.addColorStop(0, '#fff'); g.addColorStop(.2, 'rgba(255,250,220,.9)'); g.addColorStop(1, 'rgba(255,240,200,0)'); x.fillStyle = g; x.fillRect(0, 0, 64, 64);
    reperes.etoiles = [];
    // de grosses étoiles faciles à toucher, de chaque côté de la Terre et de la Lune (angles en degrés autour du regard)
    const a0 = Math.atan2(-.52, -.84), vers = (az, el) => { const a = a0 + az * Math.PI / 180, e = el * Math.PI / 180; return [Math.sin(a) * Math.cos(e), Math.sin(e), Math.cos(a) * Math.cos(e)]; };
    for (const d of [vers(-27, -13), vers(-21, 5), vers(21, 8), vers(27, -11), vers(34, 1), vers(-34, -4), vers(180 - 24, -14), vers(180 + 25, -12)]) {
      const s = new THREE.Sprite(new THREE.SpriteMaterial({ map: new THREE.CanvasTexture(c), blending: THREE.AdditiveBlending, depthWrite: false, toneMapped: false }));
      s.position.set(...d).normalize().multiplyScalar(8000); s.scale.setScalar(430); reperes.add(s); reperes.etoiles.push(s);
    }
  }
  reperes.visible = true;
  chaque(() => { reperes.soleil.position.copy(cam.position).addScaledVector(dirSoleil, 9000); reperes.etoiles.forEach((s, i) => s.scale.setScalar(430 + Math.sin(E.t * 3 + i * 2) * 70)); });
  const astresC = {
    terre: { nom: 'la Terre', objet: astres.terre, c: 'Ça, c’est la Terre : la grosse boule bleue, notre maison', fleche: fl(v3(-473, -330, -765)) },
    lune: { nom: 'la Lune', objet: astres.lune, c: 'Ça, c’est la Lune : elle est grise et pleine de trous', marge: 90, fleche: astres.lune },
    soleil: { nom: 'le Soleil', objet: reperes.soleil, c: 'Ça, c’est le Soleil : il brille très fort', marge: 110, fleche: reperes.soleil }
  };
  function fl(p) { const o = new THREE.Object3D(); o.position.copy(p); reperes.add(o); return o; }
  const demande = async (bon, court, voix, vueDe) => {
    etat.etape = bon;
    viser(vueDe); await attends(vueDe === vueA ? .2 : 1.6);
    consigne(court, voix);
    const cibles = Object.keys(astresC).map(k => ({ nom: k, ...astresC[k], bon: k === bon, aide: astresC[k].c + '. ' + voix }));
    reperes.etoiles.forEach((s, i) => cibles.push({ nom: 'etoile' + i, objet: s, bon: bon === 'etoile', marge: 60, aide: 'Ça, c’est une étoile : un petit point qui brille, très très loin. ' + voix }));
    await toucher(cibles, { vide: (x, y, ok) => { if (bon === 'etoile') ok(); else aide('Là, c’est le ciel noir de l’espace, avec ses étoiles. ' + voix); } });
    cacheAide(); Son.oui();
  };
  consigne('Regarde par le hublot !', 'Regarde par le hublot ! Que vois-tu dans l’espace ?');
  await attends(3.6);
  await demande('terre', 'Touche la Terre', 'Touche la Terre : la grosse boule bleue.', vueA);
  await explique('C’est la Terre ! Notre planète, toute bleue avec ses mers.');
  await demande('lune', 'Touche la Lune', 'Touche la Lune : elle est ronde et grise.', vueA);
  await explique('C’est la Lune ! Elle tourne autour de la Terre.');
  await demande('etoile', 'Touche une étoile', 'Touche une étoile : un petit point qui brille.', vueA);
  await explique('Bravo ! Le ciel est plein d’étoiles.');
  await demande('soleil', 'Touche le Soleil', 'Tourne la tête… Touche le Soleil : il brille très fort !', vueB);
  await explique('C’est le Soleil ! C’est une étoile, bien plus proche de nous que les autres. En vrai, ne le regarde jamais en face : il abîme les yeux.');
  await demande('terre', 'Où est notre maison ?', 'Où est notre maison ? Touche-la.', vueA);
  await explique('Oui ! Nous habitons tous sur la Terre.');
  await demande('lune', 'Où va-t-on se poser ?', 'Où va-t-on se poser bientôt ? C’est une boule grise pleine de trous. Touche-la.', vueA);
  consigne('Prochain arrêt : la Lune !', 'Oui ! Prochain arrêt : la Lune !');
  await fete(null);
  await attends(2);
}

// ------------------------------------------------------------------ cap sur la Lune (7 ans)
let jalons = null;
async function cap() {
  const U = 20;                                    // une Terre (son diamètre) mesure 20 unités dans cette maquette
  aller('espace', { terre: [0, 0, 0, U / 2 / RT], sol: [.35, .5, .8] }); G.station.visible = false;
  astres.lune.visible = true; astres.lune.scale.setScalar(U / 2 * .273);
  if (!jalons) {
    const pos = new Float32Array(40 * 3); for (let i = 0; i < 40; i++) pos[i * 3] = U * (i + 1);
    jalons = acteur(new THREE.Points(new THREE.BufferGeometry().setAttribute('position', new THREE.BufferAttribute(pos, 3)), new THREE.PointsMaterial({ color: 0x9fd0ff, size: 4, sizeAttenuation: false })));
  }
  jalons.visible = true;
  let n = 4;
  chaque(dt => { astres.pivot.position.set(0, 0, 0); orbite.v = 0; astres.terre.rotation.y += dt * .15; });
  const place = v => { n = v; astres.lune.position.set(U * n, 0, 0); jalons.geometry.setDrawRange(0, Math.max(0, n - 1)); viser({ cible: v3(U * n / 2, 0, 0), dist: Math.max(70, U * n * 1.12) + 30, az: 0, el: .1 }); etat.terres = n; };
  viser({ cible: v3(40, 0, 0), dist: 120, az: 0, el: .1, champ: 40 }, true); vue.vite = 4;
  etat.etape = 'distance';
  consigne('Voici la Terre et la Lune, à la bonne taille. Mais à quelle distance est la Lune ? Éloigne-la jusqu’à la bonne place : chaque point compte pour une Terre.');
  glissiere('Distance', 2, 40, 4, 1, v => v + ' Terres', place);
  let essais = 0;
  while (true) {
    await bouton('C’est là !');
    if (n >= 27 && n <= 33) break;
    essais++;
    aide(n < 27 ? (essais > 1 ? 'Encore plus loin ! Essaie autour de 30 Terres.' : 'Plus loin ! La Lune est bien plus loin qu’on ne l’imagine.') : 'Un peu trop loin ! Rapproche-la : essaie autour de 30 Terres.');
  }
  $('glisse').hidden = true; Son.oui(); place(30);
  await explique('384 000 km ! On pourrait aligner 30 Terres entre la Terre et la Lune. La station, elle, ne vole qu’à 400 km : presque mille fois plus près.');
  etat.etape = 'duree';
  consigne('En voiture sur l’autoroute, sans jamais s’arrêter, il faudrait 4 mois pour faire 384 000 km. Et en fusée, combien de temps dure le voyage vers la Lune ?');
  await choisir([
    { t: 'Environ 3 jours', ok: true },
    { t: 'Environ 3 heures', aide: 'Ce serait trop beau ! Même à des milliers de km/h, 384 000 km, c’est très long. Il faut dormir à bord plusieurs nuits.' },
    { t: 'Environ 3 mois', aide: 'Non, la fusée va bien plus vite qu’une voiture : pas besoin de compter en mois.' }], false);
  await explique('Environ 3 jours : c’est le temps qu’ont mis les astronautes des missions Apollo. D’autres trajets, moins directs, sont plus longs.');
  // le départ : le moteur s'allume… dans le silence
  const c = G.capsule; c.visible = true; c.scale.setScalar(5); c.rotation.set(0, Math.PI, 0);
  const trajet = k => { c.position.set(mel(16, U * 30 - 14, k), Math.sin(k * Math.PI) * 26, 0); c.rotation.z = -Math.cos(k * Math.PI) * .18; };
  trajet(0);
  // la caméra accompagne la capsule : la Terre rapetisse derrière elle
  const suit = chaque(() => { vue.b.cible.copy(c.position); });
  viser({ cible: c.position.clone(), dist: 62, az: .6, el: .14 });
  etat.etape = 'silence';
  consigne('Le moteur de la capsule s’allume pour partir vers la Lune. Dehors, dans l’espace, quel bruit fait-il ?');
  await choisir([
    { t: 'Aucun bruit', ok: true },
    { t: 'Un grondement énorme', aide: 'Sur le pas de tir, oui : l’air portait le bruit jusqu’à nos oreilles. Mais ici, y a-t-il de l’air ?' },
    { t: 'Un long sifflement', aide: 'Pour siffler, il faut de l’air qui vibre. Dans l’espace, il n’y a pas d’air du tout.' }]);
  allume('capsule', 1); Son.moteur(.35, true);
  const depart = anime(4, k => trajet(k * .5), k => k * k * (3 - 2 * k) * .999, true);
  await explique('Aucun ! Le son doit traverser quelque chose : de l’air, de l’eau, du métal… Dehors, c’est le vide. Dans la capsule, on entend un grondement sourd, venu par les parois.');
  await depart; allume('capsule', 0); Son.moteur(0);
  etat.etape = 'elan';
  consigne('À mi-chemin, le moteur est éteint depuis longtemps. Pourtant la capsule avance toujours. Pourquoi ?');
  await choisir([
    { t: 'Il n’y a pas d’air pour la freiner', ok: true },
    { t: 'Le vent de l’espace la pousse', aide: 'Il n’y a pas de vent dans l’espace : pas d’air, donc rien qui souffle… et rien qui frotte non plus.' },
    { t: 'Elle roule sur une route invisible', aide: 'Pas de route dans l’espace ! Pense à ce qui arrête un vélo sur Terre : les frottements. Et ici ?' }]);
  await explique('Oui ! Sur Terre, l’air et le sol freinent tout. Dans le vide, la capsule garde son élan. La Terre la retient encore un peu, puis la Lune l’attire à son tour.');
  await anime(4, k => trajet(.5 + k * .5), doux, true);
  Son.oui(); suit();
  consigne('Trois jours de voyage… et voilà la Lune !');
  viser({ cible: v3(U * 30 - 8, 0, 0), dist: 70 });
  await fete(c.position.clone(), 50);
  await attends(2.2);
}

// ------------------------------------------------------------------ se poser sur la Lune
function poussiere(x, n) {
  for (let k = dose(n); k > 0; k--) {
    const a = hasard(0, 6.28), v = hasard(4, 11);
    P.set(x + Math.cos(a) * .8, .2, Math.sin(a) * .8); W.set(Math.cos(a) * v, hasard(.3, 2.2), Math.sin(a) * v);
    fumee.emet(P, W, hasard(1.6, 3), .8, hasard(2.5, 4.5), [.78, .77, .74, .5], [.7, .7, .68, 0], 0, 1.62);
  }
}
const GROS = 1.9;
async function sortie(L, a4) {
  // l'astronaute descend et fait ses premiers bonds : sur la Lune, on retombe six fois plus doucement
  const a = G.astro;
  montre(a.racine); habille(a, ['combi', 'botte', 'gant', 'sac', 'casque']); pose(a, { bg: .5, bd: -.5 });
  const x0 = L.position.x + 5, z0 = 3.6;
  a.racine.scale.setScalar(1.25); a.racine.rotation.set(0, .5, 0); a.racine.position.set(x0, hLune(x0, z0), z0);
  viser({ cible: v3(L.position.x + 3, 3.6, 1), dist: 25, az: .42, el: .07 });
  const saut = async (dx, v0 = 2.6) => {
    const x1 = a.racine.position.x, T = 2 * v0 / 1.62;
    Son.pop();
    await anime(T, k => { const t = k * T; a.racine.position.x = x1 + dx * k; a.racine.position.y = hLune(a.racine.position.x, z0) + v0 * t - .81 * t * t; pose(a, { bg: .5 + Math.sin(k * Math.PI) * .9, bd: -.5 - Math.sin(k * Math.PI) * .9, jgx: -Math.sin(k * Math.PI) * .4, jdx: Math.sin(k * Math.PI) * .3 }); }, k => k, true);
    trace(a.racine.position.x - .14, z0, .5); trace(a.racine.position.x + .14, z0 + .1, .5);
    Son.toc(); poussiere(a.racine.position.x, 5);
  };
  await attends(.6);
  await saut(1.6); await saut(1.6);
  return { a, saut };
}
async function alunir() {
  const a4 = A4(), L = G.lunaire;
  aller('lune', { terre: [-405, 320, -2558, .3] }); montre(L);       // la Terre, basse sur l'horizon, à l'écart du module
  G.balises.visible = !a4; G.traces.clear();
  // le module est grossi (à côté de l'astronaute, c'est d'ailleurs sa vraie taille) et part d'assez bas pour qu'on le voie bien
  L.rotation.set(0, 0, 0); L.scale.setScalar(GROS);
  const s = { x: a4 ? 0 : -22, y: a4 ? 34 : 48, vx: a4 ? 0 : 3.2, vy: a4 ? -1.5 : -2, carb: 1 };
  const depart = { ...s };
  L.position.set(s.x, s.y, 0);
  // Le cadrage suit la forme de l'écran : le module juste sous la consigne, le sol où se poser juste au-dessus des
  // boutons, le module à gauche et l'aire à droite. Debout, le champ est plus haut : la caméra s'approche d'autant.
  const cadre = () => { const t = Math.tan(THREE.MathUtils.degToRad(cam.fov / 2)), D = Math.max(46, (s.y + 3) / (1.08 * t)); return { cible: v3(a4 ? .24 * D * t * cam.aspect : s.x * .5, .56 * D * t, 0), dist: D }; };
  viser({ az: .3, el: .06, champ: 42 }, true); viser(cadre(), true);
  etat.module = () => s;
  const G_LUNE = 1.62;
  let pose_ = false, sonJet = 0;
  if (a4) {
    consigne('Appuie sur le gros bouton pour freiner', 'Voilà la Lune ! Pour te poser tout doucement, appuie sur le gros bouton rouge et garde ton doigt dessus.');
    tableau([{ id: 'vit', nom: 'Vitesse', zone: [0, .5] }]);
    // le gros bouton à droite, le module à gauche : le sol où l'on se pose reste visible jusqu'au bout
    manette([{ touches: [] }, { touches: [{ k: 'feu', t: 'Freiner', rouge: true, geant: true, nom: 'Freiner (garder appuyé)' }] }]);
  } else {
    consigne('Pose le module entre les balises vertes. Au contact : moins de 2 m/s en descente, et presque pas de vitesse de côté. Surveille le carburant !');
    tableau([{ id: 'alt', nom: 'Altitude', sansBarre: true }, { id: 'vit', nom: 'Descente', zone: [0, 2 / 14] }, { id: 'cote', nom: 'De côté', sansBarre: true }, { id: 'carb', nom: 'Carburant' }]);
    manette([{ touches: [{ k: 'gauche', t: '◀', nom: 'Jet vers la gauche' }, { k: 'droite', t: '▶', nom: 'Jet vers la droite' }] }, { touches: [{ k: 'feu', t: 'Moteur', rouge: true, geant: true, nom: 'Moteur de freinage (garder appuyé)' }] }]);
  }
  etat.etape = 'descente';
  let gele = false, essais = 0;
  await promesse(ok => chaque(dt => {
    const sol = hLune(s.x, 0);
    if (!gele) {
      const feuOn = tenu.feu && s.carb > 0;
      if (a4) { s.vy += feuOn ? (-1.3 - s.vy) * 2.2 * dt : -G_LUNE * dt; s.vy = Math.max(s.vy, -7); }
      else {
        s.vy += (feuOn ? 4.2 : 0) * dt - G_LUNE * dt;
        const c = (tenu.droite ? 1 : 0) - (tenu.gauche ? 1 : 0);
        if (c && s.carb > 0) { s.vx += c * 1.6 * dt; s.carb -= .012 * dt; P.set(s.x - c * 1.4, s.y + 2.6, 0); W.set(-c * 6, hasard(-.5, .5), hasard(-.5, .5)); if (dose(1)) feu.emet(P, W, .3, .3, .8, [.8, .9, 1, .7], [.6, .8, 1, 0]); }
        if (feuOn) s.carb -= .062 * dt;
        s.carb = Math.max(0, s.carb); s.x += s.vx * dt;
      }
      s.y += s.vy * dt;
      allume('lunaire', feuOn ? 1 : 0); Son.moteur(feuOn ? .45 : 0, true);
      if (feuOn && s.y - sol < 9) poussiere(s.x, 4);
      L.rotation.z = a4 ? 0 : borne(-s.vx * .03, -.2, .2);
      if (s.y <= sol) {
        s.y = sol;
        // après trois essais manqués, les pieds du module amortissent un peu plus (jamais de mission infaisable)
        const large = Math.min(3, Math.max(0, essais - 2));
        const dedans = a4 || Math.abs(s.x) < 6.2 + large * .6, doux_ = -s.vy <= (a4 ? 3.6 : 2.05 + large * .45), droit = a4 || Math.abs(s.vx) <= 1.2 + large * .3;
        if (dedans && doux_ && droit) { pose_ = true; ok(); return false; }
        // raté : jamais de casse, les pieds amortissent et l'ordinateur de bord remonte le module
        gele = true; essais++; allume('lunaire', 1); Son.sourd(); poussiere(s.x, 30); vue.secousse = .2;
        aide(a4 ? 'Boum ! Trop vite : les pieds ont rebondi. Garde le doigt sur le bouton rouge pour freiner.'
          : !doux_ ? `Trop vite : ${virgule(-s.vy)} m/s au contact, il en faut moins de 2. L’ordinateur de bord remonte le module : freine plus tôt, par petites poussées.`
          : !droit ? `Tu glissais de côté à ${virgule(Math.abs(s.vx))} m/s : le module aurait basculé. Annule ta vitesse de côté avant de toucher le sol.`
          : 'Hors de l’aire d’alunissage : ici, le sol est en pente et plein de cailloux. Vise entre les balises vertes.');
        const de = { ...s }, vers = a4 ? { x: 0, y: 20, vx: 0, vy: 0, carb: 1 } : depart;
        anime(2.6, k => { s.x = mel(de.x, vers.x, k); s.y = mel(de.y, vers.y, k); }, doux, true).then(() => { Object.assign(s, vers, { x: vers.x, y: vers.y }); if (!a4) { s.vx = Math.max(1.5, depart.vx - essais * .6); } gele = false; allume('lunaire', 0); }, () => {});
      }
      else if (!a4 && s.carb <= 0 && !gele && s.y - sol > 3) {
        gele = true; essais++;
        aide('Plus de carburant ! L’ordinateur de bord allume la réserve de secours et remonte. Astuce : laisse tomber le module au début, puis freine fort vers la fin.');
        const de = { ...s }; allume('lunaire', 1);
        anime(2.6, k => { s.x = mel(de.x, depart.x, k); s.y = mel(de.y, depart.y, k); }, doux, true).then(() => { Object.assign(s, depart); s.vx = Math.max(1.5, depart.vx - essais * .6); gele = false; allume('lunaire', 0); }, () => {});
      }
    }
    L.position.set(s.x, s.y, 0);
    const c = cadre(); vue.b.cible.copy(c.cible); vue.b.dist = c.dist;
    const h = Math.max(0, s.y - sol);
    if (a4) jauge('vit', -s.vy / 7, s.vy > -3.6 ? 'doucement' : 'trop vite !', s.vy > -3.6 ? 'bon' : 'mal');
    else { jauge('alt', 0, virgule(h) + ' m'); jauge('vit', -s.vy / 14, virgule(Math.max(0, -s.vy)) + ' m/s', -s.vy <= 2.05 ? 'bon' : 'mal'); jauge('cote', 0, virgule(Math.abs(s.vx)) + ' m/s', Math.abs(s.vx) <= 1.2 ? 'bon' : 'mal'); jauge('carb', s.carb, Math.round(s.carb * 100) + ' %', s.carb < .2 ? 'mal' : ''); }
  }));
  manette(null); tableau(null); cacheAide(); allume('lunaire', 0); Son.moteur(0); L.rotation.z = 0;
  Son.sourd(); poussiere(s.x, 40); vue.secousse = .1;
  consigne(a4 ? 'Posé sur la Lune !' : 'Alunissage réussi, tout en douceur !', a4 ? 'Bravo ! Tu t’es posé tout doucement sur la Lune.' : undefined);
  await fete(v3(s.x, 5, 0));
  const { a, saut } = await sortie(L, a4);
  if (a4) {
    consigne('Touche l’astronaute pour le faire sauter', 'L’astronaute marche sur la Lune ! Touche-le pour le faire sauter. Sur la Lune, on saute très haut, tout doucement.');
    etat.etape = 'sauts';
    for (let i = 0; i < 3; i++) { await toucher([{ nom: 'astro', objet: a.racine, bon: true, marge: 110 }]); await saut(i === 1 ? -1.2 : 1.2, 3.1); }
    consigne('Là-haut, la Terre !', 'Regarde, là-haut : c’est la Terre, notre maison, au loin dans le ciel noir.');
    viser({ cible: v3(s.x + 3, 9, -6), dist: 30, az: .06, el: -.12 });
    await attends(3);
  } else {
    etat.etape = 'gravite';
    consigne('Sur la Lune, la gravité est six fois plus faible que sur la Terre. Sur Terre, tu sautes à 30 cm. En sautant aussi fort ici, tu montes à…');
    await choisir([
      { t: '1 m 80 environ', ok: true },
      { t: '30 cm, comme sur Terre', aide: 'Non : ici la Lune te tire vers le bas six fois moins fort que la Terre. Tu montes donc bien plus haut.' },
      { t: '5 cm seulement', aide: 'C’est l’inverse ! Une gravité plus faible te retient moins : tu montes plus haut, pas plus bas.' }], false);
    saut(1.4, 2.42);
    await explique('Six fois plus haut : 6 × 30 cm = 1 m 80. Et tu retombes tout doucement, comme au ralenti.');
    consigne('Avec sa combinaison, l’astronaute pèse 180 kg sur Terre. Sur la Lune, qu’affiche la balance ?');
    await choisir([
      { t: '30 kg', ok: true },
      { t: '180 kg', aide: 'Sur Terre, oui. Mais sur la Lune tout pèse six fois moins : partage 180 en six.' },
      { t: '1 080 kg', aide: 'Tu as multiplié par six : c’est l’inverse. Sur la Lune, tout pèse six fois moins.' }], false);
    await explique('180 ÷ 6 = 30. L’astronaute n’a pas maigri : c’est la Lune, bien plus petite et plus légère que la Terre, qui l’attire moins fort.');
    consigne('Pas d’air, pas de vent, pas de pluie : ces empreintes de pas peuvent rester là pendant des millions d’années.');
    viser({ cible: v3(s.x + 3, 9, -6), dist: 30, az: .06, el: -.12 });
    await saut(1.2, 2.42);
    await attends(2.5);
  }
  await fete(a.racine.position.clone().add(v3(0, 2, 0)));
  await attends(1.5);
}

// ------------------------------------------------------------------ la liste des missions
const ICO = {
  fusee: '<path d="M24 4c7 6 9 16 7 26H17C15 20 17 10 24 4z"/><path d="M17 26l-6 8h8M31 26l6 8h-8"/><path class="plein" d="M20 34h8l-4 10z"/><circle cx="24" cy="17" r="3.5"/>',
  casque: '<circle cx="24" cy="21" r="14"/><path d="M14 20a10 8 0 0 1 20 0v3a10 8 0 0 1-20 0z" class="plein"/><path d="M15 35h18v7H15z"/>',
  compte: '<circle cx="24" cy="26" r="15"/><path d="M24 26V15M24 26l7 5"/><path class="plein" d="M20 4h8v5h-8z"/>',
  flamme: '<path d="M20 6h8v16h-8z"/><path d="M20 22l-5 6h18l-5-6"/><path class="plein" d="M18 30c0 6 3 9 6 14 3-5 6-8 6-14z"/>',
  station: '<rect x="18" y="19" width="12" height="10" rx="3"/><path class="plein" d="M4 16h10v16H4zM34 16h10v16H34z"/><path d="M14 24h4M30 24h4M24 19v-8M21 11h6"/>',
  pomme: '<path class="plein" d="M24 16c-8-5-15 1-13 11 2 9 8 14 13 11 5 3 11-2 13-11 2-10-5-16-13-11z"/><path d="M24 16c0-4 2-8 6-10"/>',
  terre: '<circle cx="24" cy="24" r="17"/><path class="plein" d="M13 15c5-2 9 0 10 4s-3 5-3 9-4 3-6-1-3-8-1-12zM29 28c4-2 8 1 7 5s-5 5-7 2 0-4 0-7z"/>',
  lune: '<path class="plein" d="M30 6a18 18 0 1 0 12 30A19 19 0 0 1 30 6z"/><circle cx="17" cy="22" r="2.5"/><circle cx="24" cy="33" r="2"/>'
};
export const icone = n => `<svg viewBox="0 0 48 48" aria-hidden="true">${ICO[n] || ICO9[n]}</svg>`;
export const MISSIONS = {
  9: M9,
  4: [
    { titre: 'Je construis la fusée', ico: 'fusee', jouer: assembler, bravo: 'Le gros étage en bas, le petit par-dessus, la capsule et son chapeau pointu tout en haut : ta fusée est prête.' },
    { titre: 'J’habille l’astronaute', ico: 'casque', jouer: habiller, bravo: 'L’astronaute a sa combinaison, ses bottes, ses gants, son sac et son casque.' },
    { titre: 'Le compte à rebours', ico: 'compte', jouer: rebours, bravo: 'Avant de décoller, on compte à l’envers, de 10 jusqu’à 0. Et tu sais le faire !' },
    { titre: 'Je lâche les étages', ico: 'flamme', jouer: separer, bravo: 'Une fusée lâche ses étages vides pour être plus légère. Te voilà dans l’espace !' },
    { titre: 'J’arrive à la station', ico: 'station', jouer: amarrer, bravo: 'La capsule est accrochée à la station : c’est la maison des astronautes dans l’espace.' },
    { titre: 'Tout flotte !', ico: 'pomme', jouer: attraper, bravo: 'Tu as tout rattrapé. Dans la station, tout flotte !' },
    { titre: 'Par le hublot', ico: 'terre', jouer: hublot, bravo: 'Tu reconnais la Terre, la Lune, le Soleil et les étoiles.' },
    { titre: 'Je me pose sur la Lune', ico: 'lune', jouer: alunir, bravo: 'Tu t’es posé tout doucement sur la Lune. Là-bas, on saute très haut et on retombe lentement.' }],
  7: [
    { titre: 'Les étages de la fusée', ico: 'fusee', jouer: assembler, bravo: 'Tu sais à quoi sert chaque étage, et pourquoi on lâche les réservoirs vides.' },
    { titre: 'La combinaison', ico: 'casque', jouer: habiller, bravo: 'De l’air, la bonne température, une visière dorée, une radio : la combinaison est un petit vaisseau.' },
    { titre: 'Poussée contre poids', ico: 'compte', jouer: poussee, bravo: 'Pour décoller, la poussée doit dépasser le poids. Et plus la fusée s’allège, plus elle accélère.' },
    { titre: 'Jusqu’à l’orbite', ico: 'flamme', jouer: separer, bravo: 'À 28 000 km/h, on tombe tout autour de la Terre : c’est pour cela que tout flotte.' },
    { titre: 'L’amarrage', ico: 'station', jouer: amarrer, bravo: 'Bien en face, tout doucement : amarrage parfait. Dans le vide, rien ne freine.' },
    { titre: 'Vivre dans la station', ico: 'pomme', jouer: vivre, bravo: 'Panneaux face au Soleil, repas en sachet, sac de couchage au mur, environ 16 levers de Soleil par jour.' },
    { titre: 'Cap sur la Lune', ico: 'terre', jouer: cap, bravo: '384 000 km, environ trois jours de voyage, dans le silence du vide.' },
    { titre: 'L’alunissage', ico: 'lune', jouer: alunir, bravo: 'Sur la Lune, tout pèse six fois moins, et tu as posé le module en douceur.' }]
};
export function nettoie() { $('jeu').classList.remove('hublot'); nettoie9(); orbite.v = .0035; Son.moteur(0); range(); }
