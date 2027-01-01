// Les secrets de la pyramide — les missions ajoutées pour que chaque année d'école ait la sienne (outils-jeux/tickets/K52.md) :
// avant et après (sans lire ni compter), la première marche numérotée (petits nombres, un mot à lire, tout est dit à voix haute), et deux avis à comparer.
import { THREE, V3, M, axeNil, boite, teinte, nil, peintFeuille, doux, VILLAGE } from './monde.js';
import { Son } from './jeu.js';
import * as S from './scenes.js';
import { peintSigne } from './signes.js';
import { lit, ecrit, mot, pain } from './missions9.js';

const cadre = (l, h) => q => q >= 1 ? Math.max(h, l / q) : Math.max(l, h * q);
const TABLE = { l: 'atelier', c: [0, .64, 0], az: 0, el: 1.12, r: cadre(1.2, .74), laz: .35, lel: [.6, 1.35] };
const ENC = '#7a2c14', FO = '#ead7a4', BLEU = '#24406e';
const nu = c => { M.petits.calame.visible = false; c.fin(() => { M.petits.calame.visible = true; peintFeuille(null); }); };
const deplace = (c, o, x, z, ry, y) => { const p = o.position.clone(), r = o.rotation.y; o.position.set(x, y, z); o.rotation.y = ry; M.ombreSale = 3; c.fin(() => { o.position.copy(p); o.rotation.y = r; M.ombreSale = 3; }); };
const sol = (x0, x1, z0, z1, h = .1) => [[x0, z0], [x1, z0], [x1, z1], [x0, z1], [(x0 + x1) / 2, (z0 + z1) / 2]].map(([x, z]) => new V3(x, h, z));

const avant = { titre: 'Avant, après', im: 'ble', bravo: 'Tu sais ce qui vient avant !',
  retenir: 'D’abord, le Nil déborde. Ensuite, le blé pousse. À la fin, on fait du pain.',
  async joue(c) {
    nil({ eau: 0, limon: 0, saison: 0 }); c.fin(() => nil({ eau: 0, limon: 0, saison: 1 }));
    const fleuve = [14, 40].flatMap(z => [-7, 7].map(d => new V3(axeNil(z) + d, .1, z))), champs = sol(31, 46, 20, 36), [X, Z] = VILLAGE, maisons = [0, 4].flatMap(h => sol(X - 6, X + 6, Z - 6, Z + 6, 2 + h));
    c.ecris('Touche le Nil, le grand fleuve !'); await c.vue({ l: 'dehors', c: [37, 1, 27], az: .95, el: .46, r: 20, ombre: 40, laz: .4, d: { r: 17, c: [38, 1, 27], el: .55 } }, 0);
    const parmi = { nil: fleuve, champs, maisons }, est = { nil: 'Ça, c’est le Nil.', champs: 'Ça, c’est le champ.', maisons: 'Ça, c’est le village.' }, aides = a => Object.fromEntries(Object.keys(est).map(k => [k, est[k] + ' ' + a])), E = 'Cherche l’eau, avec le bateau.', T = 'Cherche la terre noire.';
    c.points(0, 3); await c.touche({ txt: 'Touche le Nil, le grand fleuve !', parmi, bon: 'nil', aides: aides(E), aide: E, oui: null }); c.ecris('L’eau monte !'); Son.eau(); await c.anime(2.2, k => nil({ eau: 1.3 * doux(k), limon: doux(k) })); await c.bravo('Oh ! L’eau couvre les champs.');
    c.points(1, 3); await c.touche({ txt: 'Touche encore le Nil !', parmi, bon: 'nil', aides: aides(E), aide: E, oui: null }); Son.eau(); await c.anime(2.2, k => nil({ eau: 1.3 * (1 - doux(k)), limon: 1 })); await c.bravo('L’eau est partie. La terre est toute noire.');
    c.points(2, 3); await c.touche({ txt: 'Touche la terre noire !', parmi, bon: 'champs', aides: aides(T), aide: T, oui: null }); c.ecris('Le blé pousse !'); await c.anime(3, k => nil({ eau: 0, limon: 1 - k, saison: 2 * k })); c.points(3, 3); await c.bravo('D’abord l’eau, ensuite le blé !');
    c.points(0, 0);
    for (const [un, deux, aide, oui] of [[['bloc', 'la pierre'], ['pyramide', 'la pyramide'], 'La pyramide, c’est à la fin.', 'Oui ! D’abord la pierre, ensuite la pyramide.'], [['papyrus', 'la plante'], ['papyrus_roule', 'le rouleau'], 'Le rouleau, c’est à la fin.', 'Oui ! D’abord la plante, ensuite le rouleau pour écrire.'], [['gerbe', 'le blé'], ['boulangere', 'la boulangère'], 'Le pain, c’est à la fin.', 'Oui ! D’abord le blé, ensuite le pain.']])
      await c.choix({ txt: 'Qu’est-ce qui vient avant ?', images: true, options: [{ im: un[0], nom: un[1], ok: true }, { im: deux[0], nom: deux[1], aide }], oui });
  } };

const blocs = { titre: 'Des rangées de blocs', im: 'bloc', bravo: 'Ton mur est bien droit !',
  retenir: 'On construit une pyramide rangée par rangée. Quand les rangées sont pareilles, on compte plus vite.',
  async joue(c) {
    const g = new THREE.Group(); S.lieuPlace().add(g); c.fin(() => S.retire(g)); const LB = 1.5, HB = 1;
    const mur = (par, l, total) => {                         // l : des rangées, chacune { n, neufs } ; les places vides sont dessinées au sol si total est donné
      for (const m of g.children.slice()) S.retire(m);
      l.forEach(({ n, neufs = 0 }, r) => { for (let i = 0; i < n + neufs; i++) { const m = boite(LB * .95, HB * .96, 1.3, 'uni'); teinte(m, i < n ? [.72, .46, .22] : [.95, .8, .5]); m.position.set((i - (par - 1) / 2) * LB, r * HB, 0); m.castShadow = m.receiveShadow = true; m.userData.aMoi = true; g.add(m); } });
      if (total) for (let i = 0; i < total; i++) { const m = boite(LB * .84, .03, 1.9, 'uni'); teinte(m, [.5, .2, .07]); m.position.set((i - (par - 1) / 2) * LB, .01, .35); m.receiveShadow = true; m.userData.aMoi = true; g.add(m); }
      M.ombreSale = 3; };
    const V = (l, h) => ({ l: 'place', c: [0, h * .45, 0], az: .12, el: .3, r: cadre(l, h), ombre: 11, laz: .4 }), bl = n => !n ? '0 bloc' : `${n} ${n > 1 ? 'blocs' : 'bloc'}`, rg = n => `${n} ${n > 1 ? 'rangées' : 'rangée'}`;
    mur(6, [{ n: 4 }], 6); c.points(0, 4); const t0 = 'La rangée a 6 places. Combien de blocs manquent ?'; c.ecris(t0); await c.vue(V(5.6, 2.2), 0);
    await c.regle({ txt: t0, nom: 'Je pose', min: 0, max: 5, pas: 1, val: 0, bon: 2, dit: bl, bouge: v => mur(6, [{ n: 4, neufs: v }], 6), moins: () => 'Il reste une place vide.', plus: () => 'C’est trop ! Un bloc dépasse.', oui: 'Oui ! 4 et 2, cela fait 6.' });
    c.points(1, 4); mur(10, [{ n: 7 }]); const t1 = 'Voici 7 blocs. Il en faut 10. Combien en poses-tu ?'; c.ecris(t1); await c.vue(V(8.4, 2.2), .8);
    await c.regle({ txt: t1, nom: 'Je pose', min: 0, max: 5, pas: 1, val: 0, bon: 3, dit: bl, bouge: v => mur(10, [{ n: 7, neufs: v }]), moins: v => `Cela fait ${bl(7 + v)}. Il en faut plus.`, plus: v => `Cela fait ${bl(7 + v)}. C’est trop !`, oui: 'Oui ! 7 et 3, cela fait 10.' });
    c.points(2, 4); mur(5, [{ n: 5 }, { n: 5 }]); c.ecris('Deux rangées de 5 blocs.'); await c.vue(V(5, 2.6), .8);
    await c.choix({ txt: 'Deux rangées de 5 blocs. Combien de blocs en tout ?', options: [{ l: '10', ok: true }, { l: '7', aide: 'Ne compte pas 5 et 2. Compte 5, et encore 5.' }, { l: '5', aide: 'Il y a 5 blocs en bas. Et au-dessus ?' }], oui: 'Oui ! 5 et 5, cela fait 10.' });
    c.points(3, 4); mur(5, [{ n: 5 }]); const t2 = 'Le chef veut 15 blocs. Combien de rangées de 5 ?'; c.ecris(t2); await c.vue(V(5, 3.6), .8);
    await c.regle({ txt: t2, nom: 'Je fais', min: 1, max: 5, pas: 1, val: 1, bon: 3, dit: rg, bouge: v => mur(5, Array.from({ length: v }, () => ({ n: 5 }))), moins: v => `Cela fait ${bl(5 * v)}. Il en faut plus.`, plus: v => `Cela fait ${bl(5 * v)}. C’est trop !`, oui: 'Oui ! 5, 10, 15 : trois rangées.' });
    c.points(4, 4); c.eclats(new V3(0, 2, 0), 3);
  } };

const partage = { titre: 'À chacun ses pains', s: 'pain', co: '#a8641c', bravo: 'Le partage est juste !',
  retenir: 'Les ouvriers étaient payés en pain. Pour un partage juste, chacun reçoit pareil.',
  async joue(c) {
    nu(c); const table = (total, gens, v) => peintFeuille((x, l) => {
      const donnes = Math.min(total, v * gens), reste = total - donnes, pas = Math.min(150, 1260 / Math.max(1, reste)); for (let i = 0; i < reste; i++) pain(x, l / 2 + (i - (reste - 1) / 2) * pas, 130, pas * .42, 1);
      const P = l / gens, R = Math.min(190, P * .44); for (let k = 0; k < gens; k++) { const u = (k + .5) * P, y = 540; x.beginPath(); x.ellipse(u, y, R, R * .95, 0, 0, 7); x.fillStyle = '#6d8f8a'; x.fill(); x.lineWidth = 10; x.strokeStyle = '#2f5a55'; x.stroke();
        const a = Math.max(0, Math.min(v, total - k * v)), r = a > 4 ? R * .25 : R * .31; for (let i = 0; i < a; i++) { const t = a === 1 ? 0 : i * 6.2832 / a - Math.PI / 2, d = a === 1 ? 0 : R * .56; pain(x, u + Math.cos(t) * d, y + Math.sin(t) * d, r, 1); } } });
    const pa = n => !n ? '0 pain' : `${n} ${n > 1 ? 'pains' : 'pain'}`, tour = (total, gens, max, bon, txt, oui) => { table(total, gens, 0); return c.regle({ txt, nom: 'Chacun reçoit', min: 0, max, pas: 1, val: 0, bon, dit: pa, bouge: v => table(total, gens, v), moins: () => 'Il reste assez de pains en haut. Donnes-en encore !', plus: () => 'Il n’y a pas assez de pains. Les assiettes ne sont plus pareilles.', oui }); };
    table(8, 4, 0); const t0 = 'Voici 8 pains et 4 ouvriers. Chacun reçoit pareil !'; c.ecris(t0); await c.vue(TABLE, 0);
    await tour(8, 4, 4, 2, t0, 'Oui ! Chacun reçoit 2 pains.'); await tour(15, 3, 7, 5, 'Voici 15 pains et 3 ouvriers. Combien chacun ?', 'Oui ! 5, 10, 15 : chacun reçoit 5 pains.');
    await tour(7, 3, 4, 2, 'Voici 7 pains et 3 ouvriers. Donne le plus possible, pareil à chacun.', 'Oui ! 2 pains chacun, et il en reste 1.');
    await c.choix({ txt: 'Il reste 1 pain pour 3 ouvriers. Que fais-tu pour que ce soit juste ?', options: [{ l: 'Je le coupe en 3 parts pareilles', ok: true }, { l: 'Je le donne au plus grand', aide: 'Les deux autres auraient moins. Ce n’est pas pareil !' }, { l: 'Je le coupe en 2', aide: 'Il y a 3 ouvriers. Un ouvrier n’aurait rien !' }], fait: async () => { peintFeuille((x, l, h) => pain(x, l / 2, h / 2, 280, 3)); }, oui: 'Oui ! Une petite part pour chacun.' });
  } };

const signes = { titre: 'Des bâtons et des anses', s: 'anse', co: '#a8441c', bravo: 'Tu écris comme un scribe !',
  retenir: 'Un bâton vaut 1. Une anse vaut 10. Dix bâtons font une anse.',
  async joue(c) {
    nu(c); peintFeuille((x, l) => [['baton', '1'], ['anse', '10']].forEach(([s, n], i) => { const u = (i + .5) * l / 2; peintSigne(x, s, u - 170, 90, 340, ENC, FO); mot(x, n, u, 640, 180, BLEU); }));
    const t0 = 'Le scribe écrit les nombres avec des signes. Le bâton vaut 1, l’anse vaut 10.'; c.ecris(t0); await c.vue(TABLE, 0); await c.suite(t0);
    await lit(c, 12, [3, 21]); await ecrit(c, 14, { max: 10, txt: 'Écris 14 avec les signes.', titre: '14', aide: '14, c’est 10 et 4. Quel signe vaut 10 ?', oui: 'Oui ! Une anse et 4 bâtons.' });
    peintFeuille((x, l) => { for (let i = 0; i < 10; i++) peintSigne(x, 'baton', 70 + i * 124, 270, 240, ENC, FO); }); await c.choix({ txt: 'Voici 10 bâtons. Quel signe vaut autant ?', images: true, options: [{ s: 'anse', nom: 'une anse', ok: true }, { s: ['baton', 'baton'], nom: 'deux bâtons', aide: 'Deux bâtons valent seulement 2.' }, { s: ['anse', 'anse'], nom: 'deux anses', aide: 'Deux anses valent 20. C’est trop !' }], oui: 'Oui ! Dix bâtons font une anse.' });
    await lit(c, 23, [5, 32]); await ecrit(c, 25, { max: 10, txt: 'Écris 25 avec les signes.', titre: '25', aide: '25, c’est 20 et 5. Combien d’anses pour faire 20 ?', oui: 'Oui ! 2 anses et 5 bâtons.' });
  } };

const mots = { titre: 'Lis le mot du scribe', im: 'scribe', bravo: 'Tu sais lire ces mots !',
  retenir: 'Le scribe lisait et écrivait pour tout le monde. Toi aussi, tu lis des mots !',
  async joue(c) {
    const Z = document.createElement('p'); Z.className = 'motlu'; let n = 0; const consigne = 'Lis le mot. Puis touche ce que c’est !';
    const est = { chat: 'Ça, c’est le chat.', table: 'Ça, c’est la table.', scribe: 'Ça, c’est le scribe.', roi: 'Ça, c’est le roi.', bateau: 'Ça, c’est le bateau.', pyramide: 'Ça, c’est la pyramide.' }, oui = { chat: 'Oui ! C’est le chat.', table: 'Oui ! C’est la table.', scribe: 'Oui ! C’est le scribe.', roi: 'Oui ! C’est le roi.', bateau: 'Oui ! C’est le bateau.', pyramide: 'Oui ! C’est la pyramide.' }, eclat = { pyramide: 22, roi: 3, bateau: 3 };
    const lis = async (l, parmi) => { for (const bon of l) { Z.textContent = bon; c.zone().append(Z); await c.touche({ txt: consigne, parmi, bon, aides: Object.fromEntries(Object.keys(parmi).map(k => [k, est[k] + ' Regarde la première lettre du mot.'])), aide: 'Regarde la première lettre du mot.', oui: oui[bon], eclat: eclat[bon] || 1 }); c.points(++n, 6); } };
    c.cotes(true); c.points(0, 6); c.ecris(consigne); Z.textContent = 'chat'; c.zone().append(Z); await c.vue({ l: 'atelier', c: [0, .85, .1], az: .12, el: .5, r: cadre(4.1, 2.35), laz: .5, lel: [.25, .95], d: { r: cadre(3.75, 2.9) } }, 0);
    await lis(['chat', 'table', 'scribe'], { chat: M.chat, table: M.table, scribe: M.scribe }); c.sansOutils();
    nil({ eau: 0, limon: 0, saison: 1 }); M.pilote = true; deplace(c, M.pharaon, 41.5, 12.5, 1.2, M.pharaon.position.y); deplace(c, M.bateau, 51, 2.5, 2.6, .05); const sc = M.pharaon.scale.x; M.pharaon.scale.setScalar(2.9); for (const b of ['ibis', 'crocodile', 'hippopotame']) M.betes[b].visible = false; c.fin(() => { M.pharaon.scale.setScalar(sc); for (const b in M.betes) M.betes[b].visible = true; });
    c.ecris(consigne); await c.vue({ l: 'dehors', c: [29, 7, 6], r: 14, az: 1.22, el: .06, ombre: 34, laz: .35, d: { r: 13.5, c: [34, 6.5, 6.5], el: .12, az: 1.3 } }, 0); await lis(['roi', 'bateau', 'pyramide'], { roi: M.pharaon, bateau: M.bateau, pyramide: M.pyramide }); c.sansOutils();
  } };

const RENDRE = 'La rendre à l’Égypte', GARDER = 'La garder à Londres';
const avis = { titre: 'Faut-il rendre la pierre ?', im: 'rosette', bravo: 'Tu sais écouter deux avis !',
  retenir: 'Des gens sérieux ne sont pas d’accord sur cette question. On vérifie les faits, on écoute les raisons, puis chacun se fait son avis.',
  async joue(c) {
    const U = S.musee(); U.montre('pierre'); const t0 = 'La pierre de Rosette est à Londres depuis 1802. En 2022, des milliers d’Égyptiens ont demandé son retour. Le musée n’est pas de cet avis.'; c.ecris(t0); await c.vue({ l: 'musee', c: [0, 1.45, 0], az: 0, el: .06, r: cadre(1.35, 1.2), laz: .5, lel: [0, .5] }, 0); await c.suite(t0);
    const raison = (txt, rendre, aide, oui) => c.choix({ txt: txt + ' Quel avis cette raison défend-elle ?', fixe: true, options: [{ l: RENDRE, ok: rendre, aide: rendre ? undefined : aide }, { l: GARDER, ok: !rendre, aide: rendre ? aide : undefined }], oui });
    await raison('« En 1801, personne n’a demandé leur avis aux Égyptiens. »', true, 'Si l’on n’a pas demandé l’accord de quelqu’un, cela justifie-t-il de garder l’objet ?', 'Oui. Les Français et les Britanniques se faisaient la guerre en Égypte. La pierre a été remise aux vainqueurs.');
    await raison('« Un accord a été signé en 1801. »', false, 'Celui qui parle d’un accord signé veut montrer que tout s’est fait dans les règles.', 'Oui. Le musée dit qu’un représentant de l’Égypte a signé. C’était un amiral ottoman : l’Égypte dépendait alors du sultan d’Istanbul.');
    await raison('« Peu d’Égyptiens peuvent aller jusqu’à Londres. »', true, 'Où la pierre serait-elle plus facile à voir pour eux ?', 'Oui. L’égyptologue Monica Hanna défend cette idée.');
    await raison('« L’Égypte possède déjà 21 exemplaires du même texte. »', false, 'Celui qui dit cela pense que l’Égypte n’a pas besoin de cette pierre-là.', 'Oui. Le musée compte 28 exemplaires connus, dont 21 en Égypte. Mais c’est celui de Londres qui a aidé à lire les hiéroglyphes.');
    await c.choix({ txt: 'Un fait se vérifie. Un avis se discute. Laquelle de ces phrases est un fait ?', options: [{ l: 'La pierre est arrivée à Londres en 1802', ok: true }, { l: 'La pierre serait plus belle en Égypte', aide: 'Peut-on le mesurer ou le prouver ? Non : c’est un goût, donc un avis.' }, { l: 'Le musée a raison de la garder', aide: '« Avoir raison », ici, cela se discute : c’est un avis.' }], oui: 'Oui ! On peut le vérifier dans des documents de l’époque.' });
    const p = await c.libre({ txt: 'Et toi, que ferais-tu ? Il n’y a pas de mauvaise réponse.', options: [{ l: 'Je la rendrais', v: 1, oui: 'C’est ton avis. Pour bien le défendre, il faut aussi connaître les raisons des autres.' }, { l: 'Je la garderais à Londres', v: 0, oui: 'C’est ton avis. Pour bien le défendre, il faut aussi connaître les raisons des autres.' }, { l: 'Je la prêterais à l’Égypte', v: 1, oui: 'C’est ton avis. En 2009, l’archéologue égyptien Zahi Hawass a proposé un prêt de trois mois.' }] });
    const G = 'L’Égypte a déjà d’autres exemplaires du texte', R = 'Elle a été prise pendant une guerre', d = 'Cette raison va dans l’autre sens. Relis bien la question.';
    await c.choix({ txt: p.v ? 'Quelqu’un veut la garder à Londres. Quelle raison peut-il donner ?' : 'Quelqu’un veut la rendre à l’Égypte. Quelle raison peut-il donner ?', options: [{ l: G, ok: !!p.v, aide: p.v ? undefined : d }, { l: R, ok: !p.v, aide: p.v ? d : undefined }], oui: 'Oui ! Comprendre l’autre avis ne t’oblige pas à changer le tien.' });
  } };

export const NEUVES = { avant, blocs, partage, signes, mots, avis };
