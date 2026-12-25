// node verifier.js : prouve que chaque manche de chaque mission a une solution, et une seule lecture possible,
// que chaque erreur possible a son explication, et que chaque dessin cité existe. Sort avec le code 1 sinon.
'use strict';
var D = require('./dessins-grands.js'), MI = require('./grands.js');
var soucis = 0, manches = 0;
function dit(ok, texte) { if (!ok) { soucis++; console.log('  ECHEC ' + texte); } }
function dessins(img, ou) { (typeof img === 'string' ? [img] : img || []).forEach(function (n) { dit(!!D.I[n], ou + ' : dessin inconnu « ' + n + ' »'); }); }
function texte(t, ou) { dit(typeof t === 'string' && t.length > 3, ou + ' : texte manquant'); }

[4, 7, 9].forEach(function (age) {
  var l = MI.M[age], ids = {};
  console.log('série ' + age + ' : ' + l.length + ' missions');
  dit(l.length >= 8, age + ' ans : il faut au moins 8 missions');
  l.forEach(function (m, k) {
    var ou0 = age + ' ans, mission ' + (k + 1) + ' (' + m.id + ')';
    dit(!ids[m.id], ou0 + ' : identifiant en double'); ids[m.id] = 1;
    texte(m.titre, ou0 + ' titre'); texte(m.retenir, ou0 + ' retenir'); dessins(m.ico, ou0);
    dit(m.manches.length >= 4, ou0 + ' : moins de 4 manches');
    var resume = [];
    m.manches.reduce(function (t, x, i) { return t.concat((x.var || [{}]).map(function (v) { return { x: Object.assign({}, x, v), i: i }; })); }, []).forEach(function (z) {
      var x = z.x, i = z.i;
      if (x.calc) {   // le calcul est refait : une seule réponse a la bonne valeur
        var juste = Function('return ' + x.calc)(), lu = function (o) { var h = /^(\d+)\s*h\s*(\d+)$/.exec(o.gros); return h ? h[1] * 60 + +h[2] : parseFloat(o.gros); };
        dit(x.options.filter(function (o) { return Math.abs(lu(o) - juste) < 1e-9; }).length === 1 && Math.abs(lu(x.options.filter(function (o) { return o.ok; })[0]) - juste) < 1e-9, ou0 + ', manche ' + (i + 1) + ' : le calcul donne ' + juste);
      }
      var ou = ou0 + ', manche ' + (i + 1) + ' ' + x.t; manches++;
      texte(x.txt, ou + ' consigne'); texte(x.savoir, ou + ' savoir');
      if (x.t === 'ordre') {
        dit(x.cartes.length >= 3 && x.cartes.length <= 5, ou + ' : 3 à 5 cartes');
        var vus = {};
        x.cartes.forEach(function (c) { dessins(c.img, ou); texte(c.mot, ou); dit(!vus[c.mot] && !vus[JSON.stringify(c.img)], ou + ' : deux cartes identiques, l’ordre serait ambigu'); vus[c.mot] = vus[JSON.stringify(c.img)] = 1; });
        if (age > 4) texte(x.aide, ou + ' aide');
        resume.push('ordre ' + x.cartes.length);
      } else if (x.t === 'tri') {
        var bacs = x.bacs.map(function (b) { return b.id; }), mots = {};
        x.bacs.forEach(function (b) { if (b.img) dessins(b.img, ou); else dit(!!b.gros, ou + ' : bac sans image'); });
        dit(x.n >= 3 && x.n <= x.items.length, ou + ' : n entre 3 et le nombre de cartes');
        x.items.forEach(function (it) { dessins(it.img, ou); texte(it.mot, ou); texte(it.aide, ou + ' aide de « ' + it.mot + ' »'); dit(bacs.indexOf(it.bac) >= 0, ou + ' : « ' + it.mot + ' » n’a pas de bac'); dit(!mots[it.mot], ou + ' : carte en double'); mots[it.mot] = 1; });
        bacs.forEach(function (b) { dit(x.items.some(function (it) { return it.bac === b; }), ou + ' : le bac ' + b + ' ne reçoit jamais rien'); });
        (x.toujours || []).forEach(function (n) { dit(x.items.some(function (it) { return it.img === n; }), ou + ' : carte obligatoire absente ' + n); });
        // réussir au hasard : une chance sur (nombre de bacs) puissance n
        resume.push('tri ' + x.n + '/' + x.items.length + ' (hasard : 1 sur ' + Math.pow(bacs.length, x.n) + ')');
      } else if (x.t === 'choix') {
        dessins(x.img, ou);
        var bonnes = x.options.filter(function (o) { return o.ok; });
        dit(bonnes.length === 1, ou + ' : il faut exactement une bonne réponse');
        dit(x.options.length >= 3, ou + ' : il faut au moins 3 réponses (à deux, on réussit une fois sur deux au hasard)');
        var motsVus = {}; x.options.forEach(function (o) { dit(!motsVus[o.mot], ou + ' : réponse en double « ' + o.mot + ' »'); motsVus[o.mot] = 1; });
        x.options.forEach(function (o) { if (!o.gros) dessins(o.img, ou); dit(!!(o.gros || o.img), ou + ' : réponse sans image'); texte(o.mot, ou); if (!o.ok) texte(o.aide, ou + ' aide de « ' + o.mot + ' »'); });
        resume.push('choix 3' + (x.options.length > 3 ? ' parmi ' + x.options.length : ''));
      } else if (x.t === 'frotte') {
        dit(!!D.SCENES[x.modele], ou + ' : scène inconnue');
        var T = D.SCENES[x.modele] ? D.SCENES[x.modele].taches : [];
        T.forEach(function (t) { dit(t.x - t.r >= 0 && t.x + t.r <= 600 && t.y - t.r >= -6 && t.y + t.r <= 426, ou + ' : tache hors de l’image'); texte(t.mot, ou + ' mot'); });
        resume.push('frotte ' + T.length);
      } else if (x.t === 'assiette') {
        var pris = [], faux = 0;
        x.plateau.forEach(function (id) { dit(!!MI.ALIMENTS[id], ou + ' : aliment inconnu ' + id); dessins(id, ou); });
        x.cases.forEach(function (c) {
          dit(!!MI.CASES[c], ou + ' : case inconnue ' + c);
          var id = x.plateau.filter(function (a) { return pris.indexOf(a) < 0 && MI.CASES[c].veut.indexOf(MI.ALIMENTS[a].fam) >= 0; })[0];
          dit(!!id, ou + ' : rien sur le plateau pour la case ' + c); pris.push(id);
        });
        // compte les remplissages possibles et ceux qui sont justes
        var total = 0, justes = 0;
        (function remplir(i, deja) {
          if (i === x.cases.length) {
            total++;
            var fam = deja.map(function (a) { return MI.ALIMENTS[a].fam; }), ok = x.cases.every(function (c, j) { return MI.CASES[c].veut.indexOf(fam[j]) >= 0; });
            if (!ok && !x.etiquettes) { var qf = x.cases.indexOf('quartF'), qv = x.cases.indexOf('quartV'), t = fam[qf]; fam[qf] = fam[qv]; fam[qv] = t; ok = x.cases.every(function (c, j) { return MI.CASES[c].veut.indexOf(fam[j]) >= 0; }); }
            if (ok) justes++; return;
          }
          x.plateau.forEach(function (a) { if (deja.indexOf(a) < 0) remplir(i + 1, deja.concat(a)); });
        })(0, []);
        dit(justes > 0 && justes / total < 0.05, ou + ' : trop facile au hasard');
        dit(x.plateau.some(function (a) { return MI.ALIMENTS[a].fam === 'sucre'; }), ou + ' : pas de piège sur le plateau');
        Object.keys(MI.ALIMENTS).forEach(function (a) { dit(!!MI.NOMS_FAM[MI.ALIMENTS[a].fam], 'famille sans nom : ' + a); });
        resume.push('assiette (' + justes + ' bonnes sur ' + total + ')');
      } else if (x.t === 'appel') {
        dit(['15', '18', '112'].indexOf(x.numero) >= 0, ou + ' : numéro inattendu ' + x.numero);
        dessins(x.img, ou); if (!x.guide) texte(x.aide, ou + ' aide');
        dit(x.txt.indexOf(x.numero) < 0 || !!x.guide, ou + ' : la consigne donne la réponse');
        resume.push('appel ' + x.numero);
      } else dit(false, ou + ' : type inconnu');
    });
    console.log('  ' + (k + 1) + '. ' + m.titre + ' : ' + resume.join(', '));
  });
});
// Les médicaments, les produits ménagers et le vaccin : ce que chaque âge doit entendre, et ce qu'on n'écrit nulle part.
function net(o) { return JSON.stringify(o).replace(/\u00a0/g, ' ').toLowerCase(); }
[4, 7, 9].forEach(function (age) {
  var tout = net(MI.M[age]), voulu = {
    'on ne touche pas seul aux médicaments': /jamais (tout )?seul[^"]*médicament|médicament[^"]*jamais tout seul/, 'les produits ménagers': /produits? (ménagers?|pour nettoyer)/, 'ce qui ressemble à un bonbon': /ressemble à un bonbon/,
    'qui donne un médicament': /adulte de ma famille ou un (docteur|soignant)/, 'on le dit tout de suite si on a avalé': /avalé[^"]*(tout de suite|que fais-tu)/, 'on n’est pas grondé': /(ne serai pas|personne ne sera) grondé/
  };
  if (age === 7) { voulu['le vaccin apprend au corps'] = /vaccin[^"]*apprend (au|à mon) corps à reconnaître un microbe avant de le rencontrer/; voulu['le 15 ou le 112 si on a avalé un produit'] = /l’adulte appelle le 15 ou le 112/; }
  if (age === 9) voulu = { 'jamais un médicament sans un adulte': /jamais un médicament sans un adulte/, 'une peine se dit': /adulte de confiance/, 'protéger d’abord': /d’abord protéger/, 'le numéro européen': /112/ };
  Object.keys(voulu).forEach(function (q) { dit(voulu[q].test(tout), age + ' ans : il manque « ' + q + ' »'); });
  dit(!/\d ?(mg|ml|cl|gouttes?|comprimés?|cuill)/.test(tout), age + ' ans : un dosage est écrit');
  dit(!/doliprane|efferalgan|dafalgan|advil|nurofen|spasfon|javel|ajax|ariel|skip|destop/.test(tout), age + ' ans : un nom de marque ou de produit est écrit');
});
console.log(manches + ' manches vérifiées, ' + Object.keys(D.I).length + ' dessins. ' + (soucis ? soucis + ' ÉCHEC(S)' : 'Tout a une solution.'));
process.exit(soucis ? 1 : 0);
