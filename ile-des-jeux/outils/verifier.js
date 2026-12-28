// Vérifie que l'île, les sommaires et les dossiers disent la même chose. Rien à installer, pas de serveur :
//   node ile-des-jeux/outils/verifier.js
// (depuis n'importe où). Affiche OK / ÉCHEC ligne à ligne et sort avec le code 1 au moindre ÉCHEC.
//
// Ce qui est comparé :
//   - chaque jeu des sommaires ../jeux/index.html et ../jeux/noel.html est dans jeux.js, avec le même titre et le même texte ;
//   - chaque jeu de jeux.js a son dossier (avec index.html), un quartier connu, un lieu connu, modélisé dans ile.glb,
//     et qu'aucun autre jeu n'occupe ; il a une image d'aperçu ; il figure dans un sommaire ;
//   - les lieux nommés dans jeux.js existent tous dans le modèle ;
//   - les lieux « enAttente » (bâtis pour un jeu qui arrive) sont nommés et modélisés : ils sont comptés à part,
//     ce ne sont pas des échecs ; le jour où leur jeu est là, il faut les retirer de la liste ;
//   - le premier contact : les sommaires, l'île et les cartes n'ont que des liens et des images qui existent, ne
//     demandent rien à un autre site, disent le bon nombre de jeux ; « Pour commencer » propose de vrais jeux ;
//     ile.glb.gz est bien ile.glb compressé ; les cartes sont complètes et ont leur image.
const fs = require('fs');
const path = require('path');
const vm = require('vm');

const ILE = path.join(__dirname, '..');
const SITE = path.join(ILE, '..');
let echecs = 0;
const ok = (c, m) => { if (!c) echecs++; console.log((c ? 'OK   ' : 'ÉCHEC') + ' ' + m); };
const existe = (...p) => fs.existsSync(path.join(...p));

// ----- jeux.js -----
const bac = { window: {} };
vm.runInNewContext(fs.readFileSync(path.join(ILE, 'jeux.js'), 'utf8'), bac);
const D = bac.window.ILE_DES_JEUX;
ok(D && Array.isArray(D.jeux) && D.jeux.length > 0, 'jeux.js se lit : ' + (D ? D.jeux.length : 0) + ' jeux, ' + (D ? D.quartiers.length : 0) + ' quartiers');
if (!D) process.exit(1);

// ----- les sommaires -----
const decode = (s) => s.replace(/&#x([0-9a-f]+);/gi, (_, h) => String.fromCodePoint(parseInt(h, 16)))
  .replace(/&#(\d+);/g, (_, n) => String.fromCodePoint(+n))
  .replace(/&quot;/g, '"').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&nbsp;/g, '\u00a0').replace(/&amp;/g, '&')
  .replace(/\s+/g, ' ').trim();
const sommaire = [];
['index.html', 'noel.html'].forEach((f) => {
  const html = fs.readFileSync(path.join(SITE, 'jeux', f), 'utf8');
  const re = /<a class="jeu" href="\.\.\/([^"\/]+)\/">([\s\S]*?)<\/a>/g;
  let m, n = 0;
  while ((m = re.exec(html))) {
    n++;
    const titre = /<b>([\s\S]*?)<\/b>/.exec(m[2]), texte = /<span>([\s\S]*?)<\/span>/.exec(m[2]), img = /<img src="([^"]+)"/.exec(m[2]);
    sommaire.push({ page: f, dossier: m[1], titre: titre ? decode(titre[1]) : '', texte: texte ? decode(texte[1]) : '', image: img ? img[1] : '' });
  }
  ok(n > 0, 'jeux/' + f + ' : ' + n + ' tuiles lues');
});

// ----- le modèle : les nœuds de ile.glb -----
const glb = fs.readFileSync(path.join(ILE, 'modeles', 'ile.glb'));
const gltf = JSON.parse(glb.slice(20, 20 + glb.readUInt32LE(12)).toString('utf8'));
const noeuds = new Set(gltf.nodes.map((n) => n.name));
const plan = (gltf.nodes.find((n) => n.name === 'plan') || {}).extras || {};

// ----- sommaires → île -----
const parDossier = {};
D.jeux.forEach((j) => { (parDossier[j.dossier] = parDossier[j.dossier] || []).push(j); });
sommaire.filter((s) => s.dossier !== 'ile-des-jeux').forEach((s) => {
  const j = (parDossier[s.dossier] || [])[0];
  if (!j) { ok(false, `« ${s.titre} » (${s.dossier}, jeux/${s.page}) n'est pas sur l'île`); return; }
  const pareil = j.titre === s.titre && j.texte === s.texte;
  ok(pareil, `${s.dossier} : même titre et même texte que jeux/${s.page}` +
    (pareil ? '' : `\n        sommaire : ${s.titre} — ${s.texte}\n        île      : ${j.titre} — ${j.texte}`));
});

// ----- île → dossiers, quartiers, lieux, images, sommaires -----
const quartiers = new Set(D.quartiers.map((q) => q.id));
const occupe = {};
D.jeux.forEach((j) => {
  const soucis = [];
  if (parDossier[j.dossier].length > 1) soucis.push('dossier en double');
  if (!existe(SITE, j.dossier, 'index.html')) soucis.push('pas de ' + j.dossier + '/index.html');
  if (!quartiers.has(j.quartier)) soucis.push('quartier inconnu « ' + j.quartier + ' »');
  if (j.lieu) {      // un jeu sans lieu n'est que dans la liste
  if (!D.lieux[j.lieu]) soucis.push('lieu sans nom affiché « ' + j.lieu + ' »');
  if (!noeuds.has('lieu_' + j.lieu)) soucis.push('pas d\'objet lieu_' + j.lieu + ' dans ile.glb');
  if (occupe[j.lieu]) soucis.push('lieu déjà pris par ' + occupe[j.lieu]); else occupe[j.lieu] = j.dossier;
  }
  const images = [j.apercu && path.join(ILE, j.apercu), path.join(SITE, 'jeux', 'apercus', j.dossier + '.jpg'), path.join(SITE, j.dossier, 'apercu.jpg')].filter(Boolean);
  if (!j.apercu && !existe(SITE, 'jeux', 'apercus', j.dossier + '.jpg')) soucis.push("pas d'aperçu dans jeux/apercus : la page demande d'abord un fichier absent");
  if (j.apercu && !fs.existsSync(images[0])) soucis.push('aperçu annoncé introuvable : ' + j.apercu);
  if (!images.some((f) => fs.existsSync(f))) soucis.push('aucune image d\'aperçu');
  if (!sommaire.some((s) => s.dossier === j.dossier)) soucis.push('absent des sommaires jeux/index.html et jeux/noel.html');
  if (!j.titre || !j.texte) soucis.push('titre ou texte vide');
  if (j.texte && !/[.!?…]$/.test(j.texte)) soucis.push('le texte ne finit pas par une ponctuation');
  // « ¡Hola! », « ¿Qué? » : en espagnol, le signe final se colle au mot
  if (/\.\.\.|  | [,.]|[^ \u00a0\u202f][:;!?]/.test((j.titre + ' ' + j.texte).replace(/[¡¿]([^¡¿!?]*)[!?]/g, '$1').replace(/[.!?…]$/, ''))) soucis.push('typographie (trois points au lieu de « … », double espace, espace avant une virgule ou manquante avant : ; ! ?)');
  ok(!soucis.length, `${j.dossier} → ${D.lieux[j.lieu] || j.lieu || 'dans la liste seulement'} (${j.quartier})` + (soucis.length ? ' : ' + soucis.join(' ; ') : ''));
});
Object.keys(D.lieux).forEach((l) => { if (!noeuds.has('lieu_' + l)) ok(false, `lieux.${l} n'a pas d'objet lieu_${l} dans ile.glb`); });
const attente = D.enAttente || [];
attente.forEach((l) => {
  const soucis = [];
  if (!D.lieux[l]) soucis.push('pas de nom affiché dans « lieux »');
  if (!noeuds.has('lieu_' + l)) soucis.push('pas d\'objet lieu_' + l + ' dans ile.glb');
  if (occupe[l]) soucis.push('son jeu est arrivé (' + occupe[l] + ') : à retirer de « enAttente » dans jeux.js');
  if (attente.indexOf(l) !== attente.lastIndexOf(l)) soucis.push('cité deux fois');
  ok(!soucis.length, `lieu en attente de son jeu : ${D.lieux[l] || l}` + (soucis.length ? ' : ' + soucis.join(' ; ') : ''));
});
const libres = Object.keys(D.lieux).filter((l) => !occupe[l] && attente.indexOf(l) < 0);
console.log('     lieux en attente de leur jeu : ' + attente.length + (attente.length ? ' (' + attente.join(', ') + ')' : ''));
console.log('     lieux sans jeu (décor) : ' + (libres.join(', ') || 'aucun'));
console.log('     emplacements libres pour de futurs lieux : ' + (plan.libres ? plan.libres.length / 4 : 0) + ' (LIBRES dans outils/lieux.py)');
gltf.nodes.filter((n) => /^lieu_/.test(n.name) && !D.lieux[n.name.slice(5)]).forEach((n) => ok(false, `l'objet ${n.name} de ile.glb n'a pas de nom affiché dans « lieux » (jeux.js)`));
D.quartiers.forEach((q) => ok(D.jeux.some((j) => j.quartier === q.id), `le quartier « ${q.nom} » a au moins un jeu`));

// ----- le premier contact -----
const copie = path.join(ILE, 'modeles', 'ile.glb.gz');
ok(fs.existsSync(copie) && require('zlib').gunzipSync(fs.readFileSync(copie)).equals(glb), 'modeles/ile.glb.gz est bien ile.glb compressé (sinon : gzip -9nk ile.glb)');
[4, 7].forEach((age) => {
  const l = (D.depart || {})[age] || [];
  ok(l.length === 4 && new Set(l).size === 4 && l.every((d) => parDossier[d]), `pour commencer à ${age} ans : ${l.join(', ')}`);
});
['jeux/index.html', 'jeux/noel.html', 'ile-des-jeux/index.html', 'cartes/index.html', 'cartes/defi.html', 'cartes/duel.html', 'cartes/paires.html', 'cartes/imprimer.html'].forEach((f) => {
  if (!existe(SITE, f)) { ok(false, f + ' manque'); return; }
  const html = fs.readFileSync(path.join(SITE, f), 'utf8'), soucis = [];
  for (const m of html.matchAll(/\s(?:href|src)="([^"]*)"/g)) {
    const u = m[1];
    if (/^(#|data:)/.test(u)) continue;
    if (/^(https?:)?\/\//.test(u)) { soucis.push('demande un autre site : ' + u); continue; }
    let cible = path.join(SITE, path.dirname(f), u.split(/[?#]/)[0]);
    if (/\/$/.test(u.split(/[?#]/)[0]) || u === './') cible = path.join(cible, 'index.html');
    if (!fs.existsSync(cible)) soucis.push('lien mort : ' + u);
  }
  for (const m of html.matchAll(/(\d+) jeux/g)) if (+m[1] !== D.jeux.length) soucis.push(`annonce ${m[1]} jeux au lieu de ${D.jeux.length}`);
  ok(!soucis.length, `${f} : liens, images et nombre de jeux` + (soucis.length ? ' : ' + soucis.join(' ; ') : ''));
});
sommaire.forEach((s) => { if (!existe(SITE, 'jeux', s.image)) ok(false, `${s.dossier} : l'image ${s.image} du sommaire manque`); });
const cartes = vm.runInNewContext(fs.readFileSync(path.join(SITE, 'cartes', 'cartes.js'), 'utf8') + ';CARTES');
const ratees = cartes.filter((c) => !existe(SITE, 'cartes', 'images', c.id + '.webp') || !c.nom || !c.fait || !c.decrit || !/^https:/.test(c.source) ||
  (c.sorte === 'perso' ? !(c.pv > 0) || !c.question || new Set([c.question.bonne].concat(c.question.fausses)).size !== 3 : !c.effet || 'pv' in c || 'attaque' in c));   // les points de vie : aux personnages seulement
ok(!ratees.length && new Set(cartes.map((c) => c.id)).size === cartes.length, `les ${cartes.length} cartes ont leur image, leur texte, leur source et trois réponses différentes` + (ratees.length ? ' : ' + ratees.map((c) => c.id).join(', ') : ''));

console.log(echecs ? `\n${echecs} ÉCHEC(S)` : '\nTout correspond : ' + D.jeux.length + ' jeux sur l\'île, ' + (sommaire.length - 1) + ' dans les sommaires (hors île).');
process.exit(echecs ? 1 : 0);
