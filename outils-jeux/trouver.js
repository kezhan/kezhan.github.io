// Se faire trouver par un moteur de recherche : titres, descriptions, image de partage, adresse de référence, données structurées, plan du site et robots.txt.
//   node outils-jeux/trouver.js                  contrôle ; ÉCHOUE si un jeu n'a pas ses textes, si une balise serait fausse, en double ou absente, ou si les pages des parents ne suivent plus les fiches
//   node outils-jeux/trouver.js --ecrire         refait jeux/parents/*.html (après une fiche, un texte ou une page changés ; sur un conflit, relancer la même commande)
//   node outils-jeux/trouver.js --poser RACINE   au déploiement (.github/workflows/static.yml), sur la copie du serveur : pose les balises, écrit les pages anglaises en/<jeu>/, sitemap.xml et robots.txt
// L'anglais : un jeu dont la page est dans joueurs/textes/liste.js (pages, en) a aussi l'adresse en/<jeu>/, avec son titre et sa description anglais (trouver/textes-en.js) ; les deux pages se nomment l'une l'autre (hreflang).
// Cette page anglaise est la page du jeu, mot pour mot, plus une ligne tout en haut : l'adresse redevient <jeu>/?langue=en avant que quoi que ce soit ne se charge. Le jeu ne sait donc pas qu'il a deux portes.
// Le dépôt garde les pages de jeu telles quelles : aucune balise n'y est écrite, donc aucun conflit entre sessions, et rien ne peut être périmé.
// L'adresse du site n'est écrite que dans trouver/site.json. Les textes des jeux : trouver/textes.js. Les pages des parents : trouver/pages.js.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), args = process.argv.slice(2);
const SITE = require('./trouver/site.json'), TEXTES = require('./trouver/textes.js'), PAGES = require('./trouver/pages.js'), A = SITE.adresse;
global.window = { AVEC_LISTE: {} }; require('../ile-des-jeux/jeux.js'); require('../joueurs/avec.js'); require('../joueurs/liens.js');
const LIENS = globalThis.LiensJeux || window.LiensJeux, ILE = window.ILE_DES_JEUX.jeux, JEUX = ILE.map(j => j.dossier).filter((d, i, l) => l.indexOf(d) === i && fs.existsSync(path.join(R, d, 'index.html')));
const lire = f => fs.readFileSync(f, 'utf8'), FICHES = {}; JEUX.forEach(d => { const f = path.join(__dirname, 'pertinence', d + '.json'); if (fs.existsSync(f)) FICHES[d] = JSON.parse(lire(f)); });
/* ---- l'anglais ---- */
const EN = require('./trouver/textes-en.js'); require('../joueurs/textes/liste.js'); const PAGES_EN = window.LANGUES.pages.en;
// le titre anglais d'une page : celui que langues.js montrerait, lu dans ses fichiers de textes, sinon le nom du jeu sur l’accueil
function titreEn(dossier, fr) {
  const net = t => apos(t).replace(/[\u00a0\u202f]/g, ' '), M = {}, avant = globalThis.Langues;
  globalThis.Langues = window.Langues = { textes: (l, n, m) => Object.keys(m).forEach(k => { if (!(net(k) in M)) M[net(k)] = m[k]; }) };
  try { PAGES_EN[dossier].concat('jeux').forEach(f => { const x = path.join(R, 'joueurs/textes/en', f + '.js'); delete require.cache[x]; require(x); }); } finally { globalThis.Langues = window.Langues = avant; }
  return M[net(fr)] || '';
}
const attr = t => t.replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
const clair = t => t.replace(/&nbsp;|&#160;/g, '\u00a0').replace(/&#8239;/g, '\u202f').replace(/&#x27;|&#39;/g, '’').replace(/&quot;/g, '"').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&amp;/g, '&').trim();
const apos = t => t.replace(/'/g, '’'), nomDe = d => apos(ILE.find(j => j.dossier === d).titre);
const APERCU = { 'calendriers-avent': 'vaisseau' }, image = d => 'jeux/apercus/' + (APERCU[d] || d) + '.jpg';   // la même image que sur l'accueil
const des = d => Math.max(Math.min(...Object.keys(FICHES[d].avec).map(Number)), Math.min(...FICHES[d].ages));   // l'âge le plus jeune auquel le jeu a vraiment été regardé

/* ---- les balises ---- */
const SITEWEB = { '@type': 'WebSite', name: SITE.nom, url: A + 'jeux/' };
const SITEWEB_EN = { '@type': 'WebSite', name: SITE.nomEn, url: A + 'en/jeux/' };
function donneesJeu(d, nom, dit, en) {
  const x = { '@context': 'https://schema.org', '@type': ['VideoGame', 'LearningResource'], name: nom, url: A + d + '/', description: dit, image: A + image(d), inLanguage: 'fr', isAccessibleForFree: true, learningResourceType: 'Jeu éducatif', gamePlatform: 'Navigateur web', isPartOf: SITEWEB };
  if (FICHES[d]) x.typicalAgeRange = des(d) + '-';
  if (en) Object.assign(x, { url: A + 'en/' + d + '/', inLanguage: 'en', learningResourceType: 'Educational game', gamePlatform: 'Web browser', isPartOf: SITEWEB_EN });
  else if (LIENS.jeux[d]) x.teaches = LIENS.jeux[d][1].replace(/ (En partie au|Au|Culture, au)-delà du programme\.$/, '');
  return x;
}
// Rend la page avec ses balises. mots : ajoutés après « nom du jeu | », que joueurs.js coupe pour ne garder que le nom dans le carnet de points. Refaire deux fois donne la même page.
const jumelles = p => p.en ? [['fr', p.en.fr], ['en', p.en.url], ['x-default', p.en.fr]] : [];   // la même page dans l'autre langue ; une autre langue encore : la française
function poser(html, p) {
  html = html.replace(/<!--trouver-->[\s\S]*?<!--\/trouver-->/, '');
  const t = html.match(/<title>([^<]*)<\/title>/i); if (!t) return null;
  const nu = t[1].split(' | ')[0], plein = nu + (p.mots ? ' | ' + attr(p.mots) : ''), nom = clair(nu), deja = html.match(/<meta name="description" content="([^"]*)">/i), dit = p.dit || (deja ? clair(deja[1]) : '');
  html = html.replace(t[0], () => '<title>' + plein + '</title>');
  if (dit && deja) html = html.replace(deja[0], () => '<meta name="description" content="' + attr(dit) + '">');
  const og = (k, v) => v ? '<meta property="og:' + k + '" content="' + attr(v) + '">' : '';
  const bloc = '<!--trouver-->' + (dit && !deja ? '<meta name="description" content="' + attr(dit) + '">' : '') + '<link rel="canonical" href="' + attr(p.url) + '">' + jumelles(p).map(x => '<link rel="alternate" hreflang="' + x[0] + '" href="' + attr(x[1]) + '">').join('') + og('type', 'website') + og('site_name', p.anglais ? SITE.nomEn : SITE.nom) + og('locale', p.anglais ? 'en_GB' : 'fr_FR') + (p.en ? og('locale:alternate', p.anglais ? 'fr_FR' : 'en_GB') : '') + og('title', clair(plein)) + og('description', dit) + og('url', p.url) +
    og('image', A + p.image) + og('image:width', '640') + og('image:height', '360') + '<meta name="twitter:card" content="summary_large_image">' +
    '<script type="application/ld+json">' + JSON.stringify(p.donnees(nom, dit)).replace(/</g, '\\u003c') + '</script><!--/trouver-->';
  return /<\/head\s*>/i.test(html) ? html.replace(/<\/head\s*>/i, m => bloc + m) : html.replace(/<\/title>/i, m => m + bloc);   // sans </head> (L’Île aux Mots) : après le titre, comme ajouter_mesure.py
}
// La page anglaise, faite de la page française du dépôt. null : pas de quoi la faire (le contrôle le dit).
function anglaise(html, p) {
  html = html.replace(/<!--trouver-->[\s\S]*?<!--\/trouver-->/, ''); const t = html.match(/<title>([^<]*)<\/title>/i), tete = (html.match(/<head[^>]*>/i) || html.match(/^(?:\s*<!doctype[^>]*>)?/i))[0]; if (!t) return null;   // sans <head> (L’Île aux Mots) : tout en haut
  const nom = clair(t[1].split(' | ')[0]), en = titreEn(p.source, nom); if (!en) return null;
  const meta = html.match(/<meta charset=[^>]*>/i), ici = '../../' + p.source;
  // d'abord l'encodage ; puis <base>, pour ce que le navigateur va chercher d'avance ; puis l'adresse du jeu, et <base> s'en va : il casserait les liens « #… »
  const porte = '<!--anglais-->' + (meta ? meta[0] : '<meta charset="utf-8">') + '<base href="' + ici + '"><script>history.replaceState(null,"","?langue=en"+location.search.replace(/^\\?/,"&").replace(/&langue=\\w*/,"").replace(/&$/,"")+location.hash);document.querySelector("base").remove()</script><!--/anglais-->';
  if (meta) html = html.replace(meta[0], ''); if (!/<html\b/i.test(html)) { html = html.slice(tete.length); html = tete + '<html lang="en">' + porte + html; } else html = html.replace(tete, m => m + porte).replace(/<html([^>]*) lang="fr"/i, '<html$1 lang="en"');
  html = poser(html.replace(t[0], () => '<title>' + attr(en) + '</title>'), p);
  return html.replace('<title>', () => '<title data-nom="' + attr(nom) + '">');
}
const ACCUEIL = JEUX.length + ' jeux éducatifs gratuits en français, de la maternelle au collège : lire, compter, sciences, musique, langues, histoire. On ouvre un jeu et on joue, sans inscription.';
const HUB = { id: 'index', titre: 'Jeux éducatifs gratuits, par âge et par matière', desc: 'Choisir un jeu éducatif pour son enfant : par âge, de la maternelle au collège, ou par matière. Ce que chaque jeu apprend, et s’il se joue seul ou avec un parent.' };
// tout ce qui a des balises : { fichier, url, … }
function cibles() {
  const l = [{ f: 'jeux/index.html', url: A + 'jeux/', mots: 'Jeux gratuits pour enfants', dit: ACCUEIL, image: 'jeux/apercus/ile-des-jeux.jpg', donnees: (n, dit) => Object.assign({ '@context': 'https://schema.org' }, SITEWEB, { description: dit, inLanguage: 'fr', isAccessibleForFree: true }) }];
  [HUB].concat(PAGES).forEach(p => l.push({ f: 'jeux/parents/' + p.id + '.html', url: A + 'jeux/parents/' + (p === HUB ? '' : p.id + '.html'), mots: '', dit: p.desc, image: image(p.une || 'jeu-ferme'),
    donnees: (n, dit) => ({ '@context': 'https://schema.org', '@type': 'CollectionPage', name: n, url: A + 'jeux/parents/' + (p === HUB ? '' : p.id + '.html'), description: dit, inLanguage: 'fr', isAccessibleForFree: true, isPartOf: SITEWEB }) }));
  JEUX.forEach(d => { const t = TEXTES[d] || ['', '']; l.push({ f: d + '/index.html', jeu: d, url: A + d + '/', mots: t[0], dit: t[1], image: image(d), donnees: (n, dit) => donneesJeu(d, n, dit) }); });
  const enAnglais = l.filter(c => /^[^/]+\/index\.html$/.test(c.f) && PAGES_EN[c.f.replace('index.html', '')] && EN[c.f.split('/')[0]]).map(c => {   // sans sa ligne anglaise, pas de page anglaise (et le contrôle la réclame)
    const s = c.f.replace('index.html', ''), t = EN[s.slice(0, -1)]; c.en = { fr: c.url, url: A + 'en/' + s };
    return { f: 'en/' + c.f, de: c.f, source: s, jeu: c.jeu, anglais: true, en: c.en, url: c.en.url, mots: t[0], dit: t[1], image: c.image,
      donnees: c.jeu ? (n, dit) => donneesJeu(c.jeu, n, dit, true) : (n, dit) => Object.assign({ '@context': 'https://schema.org' }, SITEWEB_EN, { description: dit, inLanguage: 'en', isAccessibleForFree: true }) };
  });
  return l.concat(enAnglais);
}
const plan = () => '<?xml version="1.0" encoding="UTF-8"?>\n<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" xmlns:xhtml="http://www.w3.org/1999/xhtml">\n' + cibles().map(c => '<url><loc>' + attr(c.url) + '</loc>' + jumelles(c).map(x => '<xhtml:link rel="alternate" hreflang="' + x[0] + '" href="' + attr(x[1]) + '"/>').join('') + '</url>\n').join('') + '</urlset>\n';
// rien n'est interdit : les pages personnelles de l'auteur restent lisibles comme avant. Un robots.txt déjà là garde ses lignes.
const LIGNE = 'Sitemap: ' + A + 'sitemap.xml', robots = deja => deja ? (deja.includes(LIGNE) ? deja : deja.replace(/\n*$/, '\n\n') + LIGNE + '\n') : 'User-agent: *\nAllow: /\n\n' + LIGNE + '\n';

/* ---- les pages des parents ---- */
const MOTS = { seul: 'Seul', cote: 'Un parent pas loin', ensemble: 'Ensemble' };
function avecA(d, age) { window.AVEC_LISTE[d] = FICHES[d].avec; return window.AVEC.pour(d, age); }
function avecQui(d) {   // « Un parent pas loin au début, seul vers 7 ans »
  const min = des(d), pas = [[min, avecA(d, min)]]; Object.keys(FICHES[d].avec).map(Number).filter(a => a > min).sort((a, b) => a - b).forEach(a => { const n = avecA(d, a); if (n !== pas[pas.length - 1][1]) pas.push([a, n]); });
  const petit = { seul: 'seul', cote: 'un parent pas loin', ensemble: 'ensemble' };
  return pas.length === 1 ? MOTS[pas[0][1]] + ', dès ' + min + ' ans' : MOTS[pas[0][1]] + ' vers ' + min + ' ans, ' + pas.slice(1).map(p => petit[p[1]] + ' vers ' + p[0] + ' ans').join(', puis ');
}
function signes() { return '<svg width="0" height="0" aria-hidden="true" style="position:absolute">' + Object.keys(MOTS).map(n => '<symbol id="' + n + '" viewBox="0 0 32 24">' + window.AVEC.signe(n).replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</symbol>').join('') + '</svg>'; }
const signe = (n, t) => '<p class="avec ' + n + '"><svg width="32" height="24" aria-hidden="true"><use href="#' + n + '"/></svg>' + t + '</p>';
const img = (d, tot) => '<img src="../../' + image(d) + '" alt="Une image du jeu « ' + attr(nomDe(d)) + ' »" width="640" height="360"' + (tot ? '' : ' loading="lazy"') + '>';
function carte(p, d) {
  const x = FICHES[d], l = LIENS.jeux[d], n = p.age ? avecA(d, p.age) : avecA(d, des(d));
  let t = '<h3><a href="../../' + d + '/">' + attr(nomDe(d)) + '</a></h3>';
  if (p.age) t += signe(n, MOTS[n]) + '<p>' + attr(x.pourquoi) + '</p>' + (x.parent && n !== 'seul' ? '<p class="vous"><b>Vous</b> ' + attr(x.parent.replace(/^Vous /, '')) + '</p>' : '');
  else t += '<p>' + attr(TEXTES[d][1]) + '</p>' + signe(n, avecQui(d)) + (l[3][0] ? '<p class="ligne">Au programme : « ' + attr(l[3][0][1].replace(/\.$/, '').replace(/« ?/g, '“').replace(/ ?»/g, '”')) + ' » <small>' + attr(LIENS.textes[l[3][0][0]]) + '</small></p>' : /au-delà du programme/i.test(l[1]) ? '<p class="ligne">Au-delà du programme de l’école.</p>' : '');
  return '<li class="jeu">' + img(d) + '<div>' + t + '</div></li>';
}
const CSS = path.join(R, 'jeux/parents/style.css'), v = () => require('crypto').createHash('sha256').update(fs.readFileSync(CSS)).digest('hex').slice(0, 6);
const tete = (p, titre) => '<!doctype html>\n<!-- Fait par « node outils-jeux/trouver.js --ecrire » d’après outils-jeux/trouver/pages.js et les fiches de pertinence. Ne pas corriger ici. -->\n<html lang="fr">\n<head>\n<meta charset="utf-8">\n<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">\n<title>' + attr(titre) + '</title>\n<meta name="description" content="' + attr(p.desc) + '">\n<link rel="icon" href="data:,">\n<link rel="preload" href="../../ile-des-jeux/lib/baloo2-latin.woff2" as="font" type="font/woff2" crossorigin>\n<link rel="stylesheet" href="style.css?v=' + v() + '">\n</head>\n';
const pied = '<footer><p>Pour chercher parmi tous les jeux, et lire les lignes des programmes officiels : <a href="../programme.html">à quoi servent les jeux</a>. Pour ce soir : <a href="../../joueurs/ensemble.html">trois jeux à faire ensemble</a>.</p></footer>\n';
const autres = p => '<nav class="autres" aria-label="Autres pages pour les parents"><h2>Par âge</h2><ul>' + lien(p, x => x.age) + '</ul><h2>Par matière</h2><ul>' + lien(p, x => x.matiere) + '</ul></nav>\n';
const lien = (p, f) => PAGES.filter(f).map(x => x === p ? '' : '<li><a href="' + x.id + '.html">' + attr(x.court) + '</a></li>').join('');
function page(p) {
  return tete(p, p.titre) + '<body style="--fort:' + p.couleur + ';--fond:' + p.fond + '">\n' + signes() + '\n<header><div class="large"><nav class="fil" aria-label="Où l’on est"><a href="../">Les jeux</a><a href="./">Pour les parents</a></nav>\n<div class="une"><div><h1>' + attr(p.h1) + '</h1><p class="sous">' + attr(p.sous[0].toUpperCase() + p.sous.slice(1)) + '</p>' + p.intro.map(t => '<p>' + attr(t) + '</p>').join('') + '</div>' + img(p.une, true) + '</div></div></header>\n<main class="large">\n' +
    p.parties.map((s, i) => '<section><h2' + (p.matiere ? ' class="etape"><b>' + (i + 1) + '</b><span>' + attr(s.h2) + '</span>' : '>' + attr(s.h2)) + '</h2><p>' + attr(s.dit) + '</p>\n<ul class="jeux n' + s.jeux.length + '">\n' + s.jeux.map(d => carte(p, d)).join('\n') + '\n</ul></section>\n').join('') +
    '<section class="conseils"><h2>Pour aider, sans faire à sa place</h2><ul>' + p.conseils.map(t => '<li>' + attr(t) + '</li>').join('') + '</ul></section>\n' + autres(p) + pied + '</main>\n</body>\n</html>\n';
}
function hub() {
  const tuile = p => '<li class="jeu"><img src="../../' + image(p.une) + '" alt="" width="640" height="360"><div><h3><a href="' + p.id + '.html">' + attr(p.court) + '</a></h3><p>' + attr(p.sous[0].toUpperCase() + p.sous.slice(1)) + '</p></div></li>';
  const q = [['Est-ce gratuit ?', 'Oui. Il n’y a ni compte à créer, ni achat dans les jeux.'],
    ['Seul, ou avec moi ?', 'Chaque jeu a été essayé en se posant cette question. Trois signes le disent : <b>seul</b>, <b>un parent pas loin</b> pour lire un mot ou rassurer, ou <b>ensemble</b>, quand le jeu perd son sens sans vous.'],
    ['Est-ce que cela suit l’école ?', 'Beaucoup de jeux travaillent une ligne des programmes officiels français, que nous recopions mot pour mot. D’autres vont au-delà, et nous le disons. Aucun ne remplace l’enseignant : le jeu fait comprendre et donne envie de refaire.'],
    ['Que garde le site ?', 'Les joueurs, les points et les dessins restent sur votre appareil, dans le navigateur : effacer ses données les efface aussi. L’<a href="../../joueurs/parents.html">espace des parents</a> permet de les exporter. Le site compte par ailleurs ses visites avec un outil de mesure de Google.'],
    ['Et sans réseau ?', 'On peut <a href="../hors-ligne.html">garder les jeux sur l’appareil</a> avant un voyage.']];
  return tete(HUB, HUB.titre) + '<body class="hub" style="--fort:#1f5fa8;--fond:#e4f0fd">\n<header><div class="large"><nav class="fil" aria-label="Où l’on est"><a href="../">Les jeux</a></nav>\n<h1>Quel jeu pour mon enfant ?</h1><p>' + JEUX.length + ' jeux en français pour apprendre en jouant. En voici quelques-uns, choisis par âge et par matière, avec ce que l’enfant y apprend et la place que vous pouvez y prendre.</p></div></header>\n<main class="large">\n' +
    '<section><h2>Par âge</h2><ul class="jeux n4">' + PAGES.filter(p => p.age).map(tuile).join('\n') + '</ul></section>\n<section><h2>Par matière</h2><ul class="jeux n5">' + PAGES.filter(p => p.matiere).map(tuile).join('\n') + '</ul></section>\n' +
    '<section class="questions"><h2>Ce que les parents demandent</h2>' + q.map(x => '<h3>' + x[0] + '</h3><p>' + x[1] + '</p>').join('') + '<p><a href="../../joueurs/pourquoi.html">Pourquoi ces jeux, et comment un jeu apprend</a></p></section>\n' + pied + '</main>\n</body>\n</html>\n';
}
const insecables = h => h.replace(/>[^<]+/g, t => t.replace(/ (?=[»?!:;])/g, '\u00a0').replace(/« /g, '«\u00a0'));   // jamais un « ? » seul au début d’une ligne
const parents = () => [['index.html', hub()]].concat(PAGES.map(p => [p.id + '.html', page(p)])).map(([f, h]) => [f, insecables(h)]);

/* ---- écrire, poser ---- */
if (args[0] === '--ecrire') { parents().forEach(([f, h]) => fs.writeFileSync(path.join(R, 'jeux/parents', f), h)); console.log(PAGES.length + 1 + ' pages pour les parents écrites dans jeux/parents/'); }
else if (args[0] === '--poser') {
  if (!args[1]) { console.error('--poser RACINE : dire où'); process.exit(2); }
  const racine = path.resolve(args[1]), aEcrire = []; let laissees = 0;   // tout est préparé avant d'écrire : une erreur ne laisse jamais un site à moitié fait
  cibles().forEach(c => { const f = path.join(racine, c.f), s = path.join(racine, c.de || c.f); if (!fs.existsSync(s) || c.de && fs.existsSync(f) && !lire(f).includes('<!--anglais-->')) { laissees++; return; }   // en/ garde aussi des pages de l'auteur : jamais touchées
    const b = fs.readFileSync(s), h = b.toString('utf8'), n = Buffer.from(h).equals(b) ? (c.anglais ? anglaise : poser)(h, c) : null; if (n) aEcrire.push([f, n]); else laissees++; });
  const r = path.join(racine, 'robots.txt'); aEcrire.push([path.join(racine, 'sitemap.xml'), plan()], [r, robots(fs.existsSync(r) ? lire(r) : '')]);
  aEcrire.forEach(([f, t]) => { fs.mkdirSync(path.dirname(f), { recursive: true }); fs.writeFileSync(f, t); }); console.log('balises posées sur ' + (aEcrire.length - 2) + ' pages, ' + laissees + ' laissées ; plan du site : ' + cibles().length + ' adresses');
} else {
  /* ---- le contrôle ---- */
  let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } }, vus = {};
  const seul = (genre, t, qui) => { const k = genre + clair(t).toLowerCase(); ok(!vus[k], qui + ' : ' + genre + ' déjà pris par ' + vus[k]); vus[k] = qui; };
  // les propriétés permises, relevées dans le vocabulaire officiel (paquet schema-dts, écrit par Google d'après schema.org)
  const CW = ['name', 'url', 'description', 'image', 'inLanguage', 'isAccessibleForFree', 'isPartOf', 'typicalAgeRange'], PERMIS = { VideoGame: CW.concat('gamePlatform'), LearningResource: CW.concat('teaches', 'learningResourceType'), WebSite: CW, CollectionPage: CW };
  const conforme = (x, qui) => { const T = [].concat(x['@type']), p = [].concat(...T.map(t => PERMIS[t] || [])); ok(T.every(t => PERMIS[t]), qui + ' : type inconnu ' + T); Object.keys(x).filter(k => k[0] !== '@').forEach(k => { ok(p.includes(k), qui + ' : « ' + k + ' » n’existe pas pour ' + T); if (x[k] && x[k]['@type']) conforme(x[k], qui); }); ok(x.name && x.url, qui + ' : nom et adresse'); };
  ok(/^https:\/\/[a-z0-9.-]+\/([\w-]+\/)*$/.test(A), 'trouver/site.json : une adresse en https, finie par /');
  ILE.forEach(j => ok(TEXTES[j.dossier] || !JEUX.includes(j.dossier), j.dossier + ' : pas de titre ni de description, ajouter sa ligne à outils-jeux/trouver/textes.js'));
  Object.keys(TEXTES).forEach(d => ok(JEUX.includes(d), 'trouver/textes.js : ' + d + ' n’est plus un jeu'));
  JEUX.forEach(d => ok(FICHES[d], d + ' : pas de fiche de pertinence'));
  Object.keys(PAGES_EN).filter(s => JEUX.includes(s.slice(0, -1)) || s === 'jeux/').forEach(s => ok(EN[s.slice(0, -1)], s + ' : traduit, mais sans titre ni description anglais : ajouter sa ligne à outils-jeux/trouver/textes-en.js'));
  Object.keys(EN).forEach(d => ok(d === 'jeux' || JEUX.includes(d), 'trouver/textes-en.js : ' + d + ' n’est plus un jeu'));
  const carnet = t => clair(t).split(/ [—–|:-] /)[0].slice(0, 60);   // comme titre() de joueurs.js
  cibles().forEach(c => {
    const f = path.join(R, c.de || c.f), faire = c.anglais ? anglaise : poser; if (!fs.existsSync(f)) return ok(false, c.f + ' manque (--ecrire)');
    const avant = lire(f), h = faire(avant, c); if (!h) return ok(false, c.f + (c.anglais ? ' : pas de <title>, ou le titre de la page n’est pas dans ses textes anglais' : ' : pas de <title>, impossible de poser les balises'));
    if (c.anglais) { ok(!fs.existsSync(path.join(R, c.f)), c.f + ' : une page de l’auteur est déjà là'); ok(h.indexOf('<!--anglais-->') < h.search(/<(link|script|img|style)\b/i) && (h.match(/<base /g) || []).length === 1 && (h.match(/<meta charset/gi) || []).length === 1 && /<html[^>]* lang="en"/.test(h), c.f + ' : l’adresse du jeu revient avant tout le reste'); ok(faire(poser(avant, cibles().find(x => x.f === c.de)), c) === h, c.f + ' : faite de la page déjà posée, elle change'); }
    const un = (re, t) => { const l = h.match(new RegExp(re, 'gi')) || []; ok(l.length === 1, c.f + ' : ' + l.length + ' fois ' + t); return l[0] || ''; }, titre = clair(un('<title[^>]*>[^<]*</title>', 'le titre').replace(/<[^>]*>/g, '')), dit = clair(un('<meta name="description"[^>]*>', 'la description').replace(/.*content="|">$/g, ''));
    jumelles(c).forEach(x => un('<link rel="alternate" hreflang="' + x[0] + '" href="' + x[1] + '">', 'hreflang ' + x[0]));
    ok(c.anglais || poser(h, c) === h, c.f + ' : poser deux fois change la page');
    ok(un('<link rel="canonical"[^>]*>', 'l’adresse de référence').includes('"' + c.url + '"'), c.f + ' : adresse de référence'); ['title', 'description', 'url', 'image', 'type'].forEach(k => un('<meta property="og:' + k + '"[^>]*>', 'og:' + k));
    ok(titre.length >= 15 && titre.length <= 75, c.f + ' : titre de ' + titre.length + ' signes (15 à 75) : ' + titre); ok(dit.length >= 70 && dit.length <= 175, c.f + ' : description de ' + dit.length + ' signes (70 à 175)');
    ok(!/\bbest\b(?! with)|guaranteed|meilleur|n°\s?1|numéro 1|garanti|sans effort|avis|étoiles sur/i.test(titre + ' ' + dit) || c.jeu === undefined, c.f + ' : pas de réclame'); seul('titre', titre, c.f); seul('description', dit, c.f);
    ok(fs.existsSync(path.join(R, c.image)), c.f + ' : image absente ' + c.image);
    const t0 = (avant.match(/<title>([^<]*)/i) || ['', ''])[1]; ok(carnet(t0) === carnet(h.match(c.anglais ? /<title data-nom="([^"]*)/ : /<title>([^<]*)/i)[1]), c.f + ' : le nom dans le carnet de points changerait');
    let x = null; try { x = JSON.parse(un('<script type="application/ld\\+json">[\\s\\S]*?</script>', 'les données structurées').replace(/<[^>]*>/g, '')); } catch (e) { ok(false, c.f + ' : données structurées illisibles'); }
    if (x) { ok(x['@context'] === 'https://schema.org', c.f + ' : @context'); conforme(x, c.f); ok(!/rating|review|"offers"/i.test(JSON.stringify(Object.keys(x))), c.f + ' : ni note ni avis'); if (c.jeu) ok(/^\d+-$/.test(x.typicalAgeRange) && (x.teaches || c.anglais) || !LIENS.jeux[c.jeu], c.f + ' : âge et ce que l’on apprend'); }
    ok(Buffer.byteLength(h) - Buffer.byteLength(avant) < 5000, c.f + ' : trop lourd'); ok(!/noindex/i.test(h), c.f + ' : la page se cache des moteurs');
  });
  const P = plan(), L = [...P.matchAll(/<loc>([^<]*)<\/loc>/g)].map(m => m[1]); ok(new Set(L).size === L.length && JEUX.every(d => L.includes(A + d + '/')), 'plan du site : chaque jeu, une fois');
  ok(L.every(u => { const d = u.slice(A.length).replace(/^en\//, '').split('/')[0]; return d === 'jeux' || JEUX.includes(d); }), 'plan du site : seulement les jeux'); ok(!/disallow/i.test(robots('')) && robots(robots('')) === robots('') && /^x\n\nSitemap/.test(robots('x\n')), 'robots.txt : rien d’interdit');
  // les pages des parents
  parents().forEach(([f, h]) => { const g = path.join(R, 'jeux/parents', f); ok(fs.existsSync(g) && lire(g) === h, 'jeux/parents/' + f + ' ne suit plus les fiches : node outils-jeux/trouver.js --ecrire'); ok(!/undefined|NaN|\[object/.test(h), 'jeux/parents/' + f + ' : un mot manque');
    [...h.matchAll(/(?:href|src)="(\.[^"#]*|[a-z][^":#]*)"/g)].forEach(m => { const x = path.join(R, 'jeux/parents', m[1].split('?')[0]); ok(fs.existsSync(/\/$/.test(m[1]) ? path.join(x, 'index.html') : x), f + ' : lien mort ' + m[1]); }); });
  fs.readdirSync(path.join(R, 'jeux/parents')).filter(f => /html$/.test(f)).forEach(f => ok(f === 'index.html' || PAGES.some(p => p.id + '.html' === f), 'jeux/parents/' + f + ' n’a plus de page'));
  ['age', 'matiere'].forEach(k => { const l = [].concat(...PAGES.filter(p => p[k]).map(p => [].concat(...p.parties.map(s => s.jeux)))); l.forEach((d, i) => { ok(JEUX.includes(d) && FICHES[d], 'pages.js : ' + d); ok(l.indexOf(d) === i, 'pages.js : ' + d + ' deux fois (' + k + ')'); }); });
  const NB = { dix: 10, onze: 11, douze: 12, treize: 13, quatorze: 14, quinze: 15 }; PAGES.filter(p => p.age).forEach(p => { const m = p.desc.toLowerCase().match(/\b(dix|onze|douze|treize|quatorze|quinze) (jeux|expériences)/); ok(m && NB[m[1]] === [].concat(...p.parties.map(s => s.jeux)).length, p.id + ' : le nombre de jeux annoncé'); });
  ok(/href="parents\/"/.test(lire(path.join(R, 'jeux/programme.html'))), 'jeux/programme.html mène aux pages des parents');
  ok(lire(path.join(R, 'joueurs/francais.js')).includes("split(' | ')[0]"), 'joueurs/francais.js garde le nom du jeu, pas les mots de recherche');
  // l'adresse n'est écrite qu'une fois, et le déploiement passe bien par ici
  const hote = A.replace(/^https:\/\/|\/$/g, ''); ['trouver.js', 'trouver/textes.js', 'trouver/textes-en.js', 'trouver/pages.js'].map(f => path.join(__dirname, f)).concat(parents().map(x => path.join(R, 'jeux/parents', x[0]))).forEach(f => ok(!fs.existsSync(f) || !lire(f).includes(hote), path.relative(R, f) + ' : l’adresse du site ne s’écrit que dans trouver/site.json'));
  const w = path.join(R, '.github/workflows/static.yml'); if (fs.existsSync(w)) { const y = lire(w), i = y.indexOf('outils-jeux/trouver.js --poser'), j = y.indexOf('liste_hors_ligne.py'); ok(i > 0 && i < j, 'static.yml : les balises se posent avant la liste hors ligne'); }
  console.log(n + ' contrôles, ' + ko + ' échec(s) : ' + JEUX.length + ' jeux, ' + (PAGES.length + 1) + ' pages pour les parents.'); process.exitCode = ko ? 1 : 0;
}
