// L'équipement d'un combat. Seuls les personnages se battent ; l'énergie, les pouvoirs, les outils et les compagnons sont ce qu'on leur donne
// (l'auteur, 26/12/2026 : « le combat, c'est toujours entre les personnages […] des combinaisons intéressantes […] conseiller des cartes »).
//   un équipement : { perso, energie, cartes: [3 au plus] } ; la force d'une carte est un calcul, et l'ordre des calculs compte.
//   duo(e, id) : le lien vrai entre deux cartes de l'équipement ; elle coûte alors une énergie de moins. conseil(e) : ce qui manque, et la carte à mettre.
window.Equipement = (function () {
  'use strict';
  const A = window.Album, PLACES = 3, PLEIN = 6;
  const ENERGIES = ['soleil', 'lumiere', 'orage', 'volcan', 'noyau-terre', 'trou-noir', 'aurore', 'arc-en-ciel'], AUTRES_GENS = ['pharaon', 'ninja'];
  // ce que chaque compagnon apporte, et pourquoi (sa carte le dit)
  const COMPAGNONS = {
    't-rex': [{ plus: 500 }, 'sa mâchoire broie tout'], 'baleine-bleue': [{ plus: 500 }, 'le plus gros animal du monde'], 'calmar-colossal': [{ plus: 400 }, 'ses bras ont des crochets'], quetzalcoatlus: [{ plus: 400 }, 'une ombre géante dans le ciel'], komodo: [{ plus: 400 }, 'sa morsure est venimeuse'],
    'crevette-mante': [{ plus: 300 }, 'le coup le plus rapide de la mer'], faucon: [{ plus: 300 }, 'le plus rapide en piqué'], guepard: [{ plus: 300 }, 'le plus rapide à la course'], 'raie-torpille': [{ plus: 300 }, 'elle envoie des décharges'], narval: [{ plus: 300 }, 'sa longue dent en spirale'],
    'poisson-archer': [{ plus: 200 }, 'il vise juste'], araignee: [{ plus: 200 }, 'sa soie retient tout'], vampire: [{ plus: 200 }, 'elle sent la chaleur'], dionee: [{ plus: 200 }, 'son piège compte jusqu’à deux'], baudroie: [{ plus: 200 }, 'sa lumière attire'], renne: [{ plus: 200 }, 'ses sabots ne glissent pas'], pakicetus: [{ plus: 200 }, 'l’ancêtre des baleines court vite'], 'pop-corn': [{ plus: 200 }, 'la vapeur le fait éclater'],
    taupe: [{ plus: 100 }, 'elle creuse un passage'], colibri: [{ plus: 100 }, 'il vole même en arrière'], levure: [{ plus: 100 }, 'elle fait gonfler la pâte'], tartine: [{ plus: 100 }, 'le goûter donne des forces'], pliage: [{ fois: 2 }, 'chaque pliage double'], cerveau: [{ fois: 2 }, 'deux têtes valent mieux qu’une'],
    scarabee: [{ bouclier: 300 }, 'il porte cent fois son poids'], squelette: [{ bouclier: 300 }, 'une charpente solide'], tardigrade: [{ bouclier: 500 }, 'il résiste à tout'], hexagone: [{ bouclier: 200 }, 'aucun trou entre les cases'], sapin: [{ bouclier: 200 }, 'il tient tout l’hiver'], flocon: [{ bouclier: 100 }, 'six branches de glace'], salamandre: [{ bouclier: 200 }, 'sa peau la protège'],
    cameleon: [{ esquive: true }, 'on ne le voit plus'], pieuvre: [{ esquive: true }, 'elle se déguise'], seiche: [{ esquive: true }, 'ses couleurs hypnotisent'], 'grenouille-verre': [{ esquive: true }, 'elle est transparente'], 'chauve-souris': [{ esquive: true }, 'elle entend venir le coup'], 'feu-follet': [{ esquive: true }, 'il disparaît'], oignon: [{ esquive: true }, 'il fait pleurer celui d’en face'],
    axolotl: [{ soin: 500 }, 'il fait repousser ce qui est abîmé'], arbres: [{ soin: 400 }, 'les arbres s’entraident'], dauphin: [{ soin: 300 }, 'il soutient ses amis'], quokka: [{ soin: 300 }, 'son sourire redonne le moral'], 'fou-rire': [{ soin: 300 }, 'rire fait du bien']
  };
  // des liens vrais, dans l'histoire ou dans la nature. Sources : prisme, Royal Society 1672 ; Stevin, De Beghinselen der Weeghconst, 1586 ; Ahmès, papyrus Rhind ;
  // Brahmagupta, 628 ; Tesla, Colorado Springs, 1899 ; chaleur de la Terre, KamLAND 2011 ; Einstein, 1905 (lumière) et 1915 (gravité).
  const DUOS = [
    ['newton', 'prisme', 'Avec un prisme, Newton a montré que la lumière blanche contient toutes les couleurs.'], ['newton', 'arc-en-ciel', 'Newton a expliqué d’où viennent les couleurs de l’arc-en-ciel.'], ['newton', 'miroir', 'Newton a construit un télescope avec un miroir.'],
    ['archimede', 'levier', '« Donne-moi un point d’appui, et je soulèverai la Terre », aurait dit Archimède.'], ['archimede', 'miroir-archimede', 'La légende dit qu’Archimède a brûlé des bateaux avec des miroirs.'], ['galilee', 'loupe', 'Avec deux lentilles dans un tube, Galilée a regardé la Lune et Jupiter.'], ['galilee', 'soleil', 'Avec sa lunette, Galilée a observé les taches du Soleil : il a vu que le Soleil tourne.'],
    ['tesla', 'courant', 'Tesla a fait avancer le courant alternatif, celui de nos prises.'], ['tesla', 'orage', 'En 1899, Tesla fabriquait des éclairs dans son laboratoire.'], ['tesla', 'aimant', 'Le moteur de Tesla tourne grâce à des aimants électriques.'], ['einstein', 'lumiere', 'En 1905, Einstein a compris que la lumière arrive par petits paquets.'], ['einstein', 'trou-noir', 'La théorie d’Einstein permet de comprendre les trous noirs.'], ['einstein', 'eclipse', 'En 1919, pendant une éclipse, on a mesuré que le Soleil dévie la lumière des étoiles, comme Einstein l’avait prévu.'],
    ['curie', 'noyau-terre', 'La radioactivité, qu’a étudiée Marie Curie, donne à la Terre une grande part de sa chaleur.'], ['curie', 'squelette', 'Avec ses ambulances à rayons X, Marie Curie montrait les os cassés.'], ['alkhwarizmi', 'addition', 'Al-Khwârizmî a expliqué comment calculer avec les dix chiffres.'], ['alkhwarizmi', 'soustraction', 'Al-Khwârizmî a expliqué comment calculer avec les dix chiffres.'],
    ['brahmagupta', 'zero', 'En 628, Brahmagupta a écrit les règles du zéro : un nombre fois zéro, cela fait zéro.'], ['stevin', 'levier', 'En 1586, Stevin a écrit un livre sur l’équilibre et les leviers.'], ['ahmes', 'x2', 'Ahmès multipliait en doublant : 1, 2, 4, 8…'], ['ahmes', 'addition', 'Ahmès doublait, puis il additionnait les bonnes lignes.'], ['pharaon', 'levier', 'Pour bouger de lourdes pierres, un levier aide beaucoup.'],
    ['noether', 'miroir', 'Emmy Noether étudiait les symétries, comme celle d’un miroir.'], ['noether', 'flocon', 'Un flocon a six fois la même branche : une symétrie, comme les aimait Emmy Noether.'], ['galois', 'miroir', 'Galois a vu des symétries cachées dans les équations.'], ['ninja', 'vantablack', 'La nuit, un ninja se cachait dans le noir.'], ['ninja', 'cameleon', 'Le ninja et le caméléon : deux maîtres du camouflage.'], ['ninja', 'encre', 'Un espion écrit ses messages en secret.'],
    ['soleil', 'prisme', 'La lumière du Soleil et un prisme : voilà un arc-en-ciel.'], ['soleil', 'loupe', 'Une loupe rassemble la lumière du Soleil en un point très chaud. Ne le fais jamais seul.'], ['soleil', 'miroir-archimede', 'Un miroir creux rassemble la lumière du Soleil.'], ['soleil', 'sapin', 'Le sapin fabrique sa nourriture avec la lumière du Soleil.'], ['soleil', 'eclipse', 'Pendant une éclipse, la Lune passe devant le Soleil.'], ['lumiere', 'prisme', 'Le prisme étale les couleurs cachées dans la lumière.'], ['lumiere', 'miroir', 'Le miroir renvoie la lumière.'], ['lumiere', 'illusion', 'Nos yeux reçoivent la lumière, et le cerveau se trompe parfois.'], ['arc-en-ciel', 'prisme', 'Une goutte de pluie sépare les couleurs, comme un prisme.'],
    ['orage', 'paratonnerre', 'Le paratonnerre conduit la foudre jusque dans le sol.'], ['orage', 'courant', 'Un éclair est un énorme courant électrique.'], ['orage', 'raie-torpille', 'L’éclair et la raie : deux décharges électriques.'], ['volcan', 'tsunami', 'Un volcan sous la mer peut lancer un tsunami.'], ['volcan', 'sel', 'Dans les cendres d’un volcan sous-marin, on a trouvé des cristaux de sel.'], ['noyau-terre', 'boussole', 'Le fer du noyau crée le champ magnétique que suit la boussole.'], ['noyau-terre', 'aimant', 'La Terre se comporte comme un aimant géant.'], ['aurore', 'aimant', 'Le champ magnétique de la Terre guide les aurores vers les pôles.'], ['trou-noir', 'vantablack', 'Le trou noir ne laisse pas sortir la lumière, le noir absolu l’avale.'],
    ['eclipse', 'chauve-souris', 'Même dans le noir, la chauve-souris se guide avec l’écho.'], ['bathyscaphe', 'baudroie', 'Au fond de la mer, le bathyscaphe rencontre des poissons lumineux.'], ['x2', 'pliage', 'Plier une feuille, c’est doubler à chaque fois.'], ['illusion', 'cerveau', 'L’illusion se passe dans le cerveau, pas dans les yeux.'], ['casque', 'cerveau', 'Le casque capte les ondes du cerveau.'], ['illusion', 'cameleon', 'Le caméléon trompe les yeux.'], ['tsunami', 'baleine-bleue', 'Le géant des mers et la vague géante.']
  ];
  // ce que chacun connaît, de 1 à 3 : c'est une note de jeu, tirée de ce qu'il a surtout travaillé. Il répond, et il interroge, d'après elle.
  const SAIT = { newton: [3, 2, 3], einstein: [2, 2, 3], curie: [2, 1, 3], tesla: [2, 1, 3], archimede: [3, 2, 2], galilee: [2, 1, 3], alkhwarizmi: [3, 2, 1], brahmagupta: [3, 1, 2], stevin: [3, 1, 2], ahmes: [2, 1, 1], galois: [3, 3, 1], noether: [3, 3, 1], pharaon: [1, 2, 1], ninja: [1, 3, 1] };
  Object.keys(SAIT).forEach(k => { const [maths, logique, sciences] = SAIT[k]; SAIT[k] = { maths, logique, sciences }; });
  // moi : ce que l'enfant a vraiment appris dans chaque matière
  function saitMoi(m) { try { const n = Q.notions.filter(x => x.matiere === m), s = n.filter(maitrisee).length / (n.length || 1); return s > 0.6 ? 3 : s > 0.25 ? 2 : 1; } catch (e) { return 2; } }
  const fort = id => { const s = SAIT[id]; if (!s) return 'ce que tu sais'; const m = Math.max(s.maths, s.logique, s.sciences); return ['maths', 'logique', 'sciences'].filter(k => s[k] === m).slice(0, 2).join(' et '); };
  // sans lumière, un prisme, une loupe ou un miroir ardent ne font que la moitié de leur force
  const LUMIERE = ['soleil', 'lumiere', 'arc-en-ciel', 'orage', 'aurore'], BESOIN = { prisme: LUMIERE, loupe: LUMIERE, 'miroir-archimede': LUMIERE };
  const estPersonne = c => c.famille === 'savants' || AUTRES_GENS.indexOf(c.id) >= 0, estEnergie = c => ENERGIES.indexOf(c.id) >= 0;

  // « moi » : le personnage de l'enfant. Il grandit avec les étapes de savoir qu'il a comprises (evolution.html).
  function moi() {
    const j = Joueurs.courant() || {}, evo = A.lire().evo || {}, n = Object.keys(evo).filter(k => window.Evoluer && Evoluer.savoirs[k]).reduce((s, k) => s + (+evo[k] || 0), 0);
    return { id: 'moi', sorte: 'perso', famille: 'joie', nom: j.nom || 'Moi', pv: Math.min(4500, 3000 + 100 * n), attaque: 'Mon idée', stat: 'C’est toi !', fait: '' };
  }
  const carte = id => id === 'moi' ? moi() : A.parId[id], ai = id => id === 'moi' || !!A.lire().cartes[id];
  const gens = tout => [moi()].concat(A.persos.filter(c => estPersonne(c) && (tout || ai(c.id))));
  const energies = tout => A.persos.filter(c => estEnergie(c) && (tout || ai(c.id)));
  const outils = tout => A.atouts.concat(A.persos.filter(c => COMPAGNONS[c.id])).filter(c => tout || ai(c.id));
  const membres = e => [e.perso, e.energie].concat(e.cartes).filter(Boolean);
  const lien = (a, b) => (DUOS.find(d => (d[0] === a && d[1] === b) || (d[0] === b && d[1] === a)) || [])[2] || '';
  function duo(e, id) { const b = membres(e).filter(x => x !== id && lien(x, id))[0]; return b ? { avec: b, texte: lien(b, id) } : null; }
  function duos(e) { const l = [], m = membres(e); m.forEach((a, i) => m.slice(i + 1).forEach(b => { if (lien(a, b)) l.push([a, b, lien(a, b)]); })); return l; }
  function faible(e, id) { return !!BESOIN[id] && BESOIN[id].indexOf(e.energie) < 0; }
  function effet(e, id) { const c = carte(id), x = Object.assign({}, c.sorte === 'perso' ? COMPAGNONS[id][0] : c.effet); if (e && faible(e, id) && x.plus) x.plus = Math.round(x.plus / 2 / 50) * 50; return x; }
  const role = x => x.plus ? 'plus' : x.fois ? 'fois' : 'defense';
  const prix = x => x.fois ? (x.fois > 2 ? 3 : 2) : x.plus ? (x.plus >= 700 ? 4 : x.plus >= 500 ? 3 : x.plus > 200 ? 2 : 1) : x.annule ? 4 : x.esquive ? 3 : 2;
  const cout = (e, id) => Math.max(1, prix(effet(e, id)) - (duo(e, id) ? 1 : 0));
  const court = x => x.plus ? '+ ' + A.nombre(x.plus) : x.fois ? '× ' + x.fois : x.bouclier ? '− ' + A.nombre(x.bouclier) : x.annule ? '× 0' : x.moitie ? '÷ 2' : x.soin ? '+ ' + A.nombre(x.soin) + ' vie' : 'esquive';
  const pourquoi = c => c.sorte === 'perso' ? COMPAGNONS[c.id][1] : '';
  const force = c => Math.round(c.pv / 1000) * 100, vie = (e, etoiles) => carte(e.perso).pv + 200 * duos(e).length + 100 * (etoiles || 0);
  const enchainer = (n, l) => l.reduce((x, y) => y.plus ? x + y.plus : x * y.fois, n);
  function ordres(l) { return l.length < 2 ? [l] : l.reduce((s, x, i) => s.concat(ordres(l.slice(0, i).concat(l.slice(i + 1))).map(r => [x].concat(r))), []); }
  // la plus belle frappe possible avec l'énergie donnée : { force, cartes }
  function meilleure(e, energie) {
    const base = force(carte(e.perso)), l = e.cartes.filter(id => role(effet(e, id)) !== 'defense'); let m = { force: base, cartes: [] };
    for (let k = 1; k < 1 << l.length; k++) { const s = l.filter((x, i) => k >> i & 1); if (s.reduce((t, id) => t + cout(e, id), 0) > energie) continue; ordres(s).forEach(o => { const f = enchainer(base, o.map(id => effet(e, id))); if (f > m.force) m = { force: f, cartes: o }; }); }
    return m;
  }
  // les cinq points d'un bon équipement
  function bilan(e) {
    const r = e.cartes.map(id => role(effet(e, id)));
    return [{ cle: 'energie', nom: 'Une énergie', ok: !!e.energie }, { cle: 'plus', nom: 'Une carte qui ajoute', ok: r.indexOf('plus') >= 0 }, { cle: 'fois', nom: 'Une carte qui multiplie', ok: r.indexOf('fois') >= 0 }, { cle: 'defense', nom: 'Une défense', ok: r.indexOf('defense') >= 0 }, { cle: 'duo', nom: 'Un duo', ok: duos(e).length > 0 }];
  }
  function note(e, c) {      // ce que vaut une carte pour cet équipement-là
    const x = effet(e, c.id), r = role(x), deja = e.cartes.some(id => id !== c.id && role(effet(e, id)) === r), bons = membres(e).filter(m => m !== c.id && lien(m, c.id)).length;
    return bons * 5 + (deja ? 0 : 4) + (faible(e, c.id) ? -4 : 0) + (x.plus ? x.plus / 300 : x.fois ? x.fois : x.annule || x.esquive ? 1.5 : 1);
  }
  const noteEnergie = (e, c) => membres({ perso: e.perso, cartes: e.cartes }).filter(m => lien(m, c.id)).length * 5 + Object.keys(BESOIN).filter(k => e.cartes.indexOf(k) >= 0 && BESOIN[k].indexOf(c.id) >= 0).length * 3;
  const triees = (e, tout) => outils(tout).map(c => [note(e, c), c]).sort((a, b) => b[0] - a[0]).map(x => x[1]);
  function completer(e, tout, places) {
    e = { perso: e.perso, energie: e.energie, cartes: e.cartes.slice() };
    if (!e.energie) { const l = energies(tout).sort((a, b) => (outils(tout).filter(c => lien(c.id, b.id)).length + 9 * !!lien(e.perso, b.id)) - (outils(tout).filter(c => lien(c.id, a.id)).length + 9 * !!lien(e.perso, a.id))); if (l.length) e.energie = l[0].id; }
    while (e.cartes.length < (places == null ? PLACES : places)) { const c = triees(e, tout).filter(x => e.cartes.indexOf(x.id) < 0)[0]; if (!c) break; e.cartes.push(c.id); }
    return e;
  }
  // une phrase et, si on l'a, la carte à mettre : d'abord ce qui manque, puis un duo ; une carte qu'on n'a pas encore devient une envie
  function conseil(e) {
    const qui = carte(e.perso).nom, faibles = e.cartes.filter(id => faible(e, id));
    if (!e.energie) { const c = energies().sort((a, b) => noteEnergie(e, b) - noteEnergie(e, a))[0]; return c ? { carte: c.id, place: 'energie', texte: 'Sans énergie, ' + qui + ' ne peut presque rien faire.' } : { texte: 'Sans énergie, ' + qui + ' est moins puissant. Le Soleil ou l’Orage t’en donneraient : ils sont dans les paquets.' }; }
    if (faibles.length) { const c = energies().filter(x => BESOIN[faibles[0]].indexOf(x.id) >= 0)[0]; return { carte: c && c.id, place: 'energie', texte: carte(faibles[0]).nom + ' : sans lumière, sa force est coupée en deux.' }; }
    const manque = bilan(e).filter(b => !b.ok)[0], reste = triees(e).filter(c => e.cartes.indexOf(c.id) < 0);
    if (manque && manque.cle !== 'duo') { const c = reste.filter(x => role(effet(e, x.id)) === manque.cle)[0], dit = { plus: 'Il te manque une carte qui ajoute de la force.', fois: 'Il te manque une carte qui multiplie : elle change tout.', defense: 'Sans défense, ' + qui + ' prend tous les coups.' }[manque.cle]; if (c || e.cartes.length < PLACES) return { carte: c && c.id, texte: dit + (c ? '' : ' Tu en gagneras dans les paquets.') }; }
    const d = reste.filter(c => membres(e).some(m => lien(m, c.id)))[0]; if (d && !duos(e).length) return { carte: d.id, texte: lien(membres(e).filter(m => lien(m, d.id))[0], d.id) };
    const envie = outils(true).concat(energies(true)).filter(c => !ai(c.id) && lien(e.perso, c.id))[0]; if (envie) return { envie: envie.id, texte: lien(e.perso, envie.id) + ' Cette carte te manque encore.' };
    return { texte: 'Bel équipement ! L’ordre des cartes compte : essaie d’ajouter avant de multiplier.' };
  }
  return { SAIT, saitMoi, fort, PLACES, PLEIN, DUOS, COMPAGNONS, BESOIN, moi, carte, ai, gens, energies, outils, duo, duos, faible, effet, role, cout, court, pourquoi, force, vie, enchainer, ordres, meilleure, bilan, triees, noteEnergie, completer, conseil, lien };
})();
