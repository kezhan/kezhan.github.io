// Six steps, one per school year (K52): the seven new experiments, then which experiment is in which step.
// An experiment keeps its old series (4, 7 or 9) for ever: it is the name of its page in the saved lab book. Series 4: pictures, no conclusion to read.
(function () {
'use strict';
var E = window.EXPERIENCES, n4 = [], n7 = [];
var VO = function (m, f) { return [['boit', (f ? 'Elle' : 'Il') + ' boit l’eau', 'boit'], ['glisse', 'L’eau glisse', 'glisse']]; }, PIP = 'Amène le compte-gouttes au-dessus, et regarde les gouttes.';
n4.push({ id: 'boit', titre: 'Qui boit l’eau ?', icone: 'eponge', sim: 'boit', libre: 1, carnet: 'L’éponge et le papier boivent l’eau. Sur le ciré et sur l’assiette, l’eau glisse.', essais: [
  { o: { objet: 'eponge' }, q: 'L’éponge : elle boit l’eau, ou l’eau glisse dessus ?', choix: VO(0, 1), faire: PIP, pourquoi: 'L’éponge boit l’eau ! L’eau entre dans tous ses petits trous.' },
  { o: { objet: 'cire' }, q: 'Le ciré de pluie : il boit l’eau, ou l’eau glisse dessus ?', choix: VO(0), faire: PIP, pourquoi: 'L’eau glisse sur le ciré. Dessous, tu restes au sec !' },
  { ou: [
    { o: { objet: 'mouchoir' }, q: 'Le mouchoir en papier : il boit l’eau, ou l’eau glisse dessus ?', choix: VO(0), faire: PIP, pourquoi: 'Le papier boit l’eau. Il est pratique pour essuyer !' },
    { o: { objet: 'assiette' }, q: 'L’assiette : elle boit l’eau, ou l’eau glisse dessus ?', choix: VO(0, 1), faire: PIP, pourquoi: 'L’eau glisse sur l’assiette. L’eau ne peut pas entrer dedans.' }] }] });
var TT = [['tient', 'Il tient', 'tient'], ['tombe', 'Il s’écroule', 'tombe']], SEAU = 'Porte le seau jusqu’au rond, puis soulève-le.';
n4.push({ id: 'chateau', titre: 'Le château de sable', icone: 'tient', sim: 'chateau', libre: 1, carnet: 'Avec du sable un peu mouillé, le château tient. Avec du sable sec, il s’écroule.', essais: [
  { o: { sable: 'sec' }, q: 'Un château en sable tout sec : il tient, ou il s’écroule ?', choix: TT, faire: SEAU, pourquoi: 'Il s’écroule ! Les grains secs roulent les uns sur les autres.' },
  { o: { sable: 'mouille' }, q: 'Un château en sable un peu mouillé : il tient, ou il s’écroule ?', choix: TT, faire: SEAU, pourquoi: 'Il tient ! Un peu d’eau entre les grains les colle ensemble.' }] });
n4.push({ id: 'laine', titre: 'Le gant de laine', icone: 'gant', sim: 'laine', libre: 1, carnet: 'La laine ne chauffe pas. Elle garde au chaud ce qui est chaud, et au froid ce qui est froid.', essais: [
  { o: { mode: 'glacon' }, q: 'Un glaçon tout nu, l’autre dans un gant de laine. Lequel fond le premier ?', choix: [['nu', 'Le glaçon nu', 'glacon'], ['laine', 'Dans le gant', 'gant']], faire: 'Mets le gant sur un glaçon, puis touche l’horloge.', pourquoi: 'Le glaçon nu fond le premier ! La laine empêche la chaleur d’entrer.' },
  { o: { mode: 'chocolat' }, q: 'Une tasse toute nue, l’autre dans un gant de laine. Laquelle reste chaude le plus longtemps ?', choix: [['nu', 'La tasse nue', 'chocolat'], ['laine', 'Dans le gant', 'gant']], faire: 'Mets le gant sur une tasse, puis touche l’horloge.', pourquoi: 'La tasse dans le gant reste chaude ! La laine empêche la chaleur de sortir.' }] });
var PMP = [['plus', 'Plus d’eau', 'plusdeau'], ['pareil', 'Pareil', 'pareildeau'], ['moins', 'Moins d’eau', 'moinsdeau']];
n4.push({ id: 'transvase', titre: 'L’eau change de verre', icone: 'verres', sim: 'transvase', libre: 1, carnet: 'L’eau prend la forme du verre, mais il y en a toujours autant.', essais: [
  { o: { forme: 'tube' }, q: 'On verse l’eau dans un verre haut et fin. Il y en a plus, moins, ou pareil ?', choix: PMP, faire: 'Verse l’eau dans le verre fin, puis reverse-la.', pourquoi: 'Pareil ! L’eau monte haut, parce que le verre est étroit. Rien ne s’est ajouté.' },
  { o: { forme: 'plat' }, q: 'On verse l’eau dans un plat large. Il y en a plus, moins, ou pareil ?', choix: PMP, faire: 'Verse l’eau dans le plat, puis reverse-la.', pourquoi: 'Pareil ! L’eau s’étale dans le plat. Quand on la reverse, elle revient au trait.' }] });
var RO = [['chaude', 'de l’eau chaude', 'chaude'], ['froide', 'de l’eau froide', 'froide']];
n7.push({ id: 'bain', titre: 'Un bain à 37 degrés', icone: 'bain', sim: 'bain', carnet: 'Le thermomètre mesure la température en degrés Celsius (°C). Pour un bain, 37 °C, c’est bien tiède.', essais: [
  { o: { de: 22, a: 37 }, q: 'Le bain est à 22 °C. On le veut à 37 °C. Que faut-il ajouter ?', choix: RO, faire: 'Ouvre le bon robinet, et lis le thermomètre : arrête-toi à 37 °C.', pourquoi: '37, c’est plus que 22 : il fallait réchauffer, de 15 degrés. Le liquide rouge est monté de 15 petits traits.' },
  { o: { de: 45, a: 37 }, q: 'Ce bain est à 45 °C : ça brûle ! On le veut à 37 °C. Que faut-il ajouter ?', choix: RO, faire: 'Ouvre le bon robinet, et lis le thermomètre : arrête-toi à 37 °C.', pourquoi: '37, c’est moins que 45 : il fallait refroidir, de 8 degrés. En vrai, c’est toujours un adulte qui règle l’eau chaude.' },
  { o: { de: 12, a: 27 }, q: 'Défi : la petite piscine est à 12 °C. Amène-la à 27 °C.', faire: 'À toi de choisir le robinet, et de t’arrêter au bon trait.', pourquoi: 'Pour 27, on monte jusqu’à 20, puis encore 7 petits traits. Tu sais lire un thermomètre !' }],
  conclusion: { q: 'Comment lit-on 37 °C sur ce thermomètre ?', choix: [
    ['On va jusqu’à 30, puis on compte 7 petits traits.', 1],
    ['On compte 37 grands traits.', 0, 'Les grands traits vont de dix en dix : 10, 20, 30… Un seul grand trait compte déjà pour dix.'],
    ['On regarde si l’eau fume.', 0, 'La fumée ne donne pas de nombre. Pour savoir combien de degrés, il faut mesurer.']] } });
n7.push({ id: 'cloche', titre: 'Le verre « vide »', icone: 'cloche', sim: 'cloche', carnet: 'Un verre « vide » est plein d’air. L’air prend de la place : tant qu’il ne sort pas, l’eau n’entre pas.', essais: [
  { o: {}, q: 'Un papier est collé au fond du verre. On enfonce le verre dans l’eau, la tête en bas. Le papier sera…', choix: [['sec', 'sec', 'sec'], ['mouille', 'mouillé', 'mouille']], faire: 'Enfonce le verre tout droit, jusqu’au fond du bac.', pourquoi: 'Sec ! Le verre n’était pas vide : il est plein d’air. L’air garde la place, et l’eau ne peut pas entrer.' },
  { o: { trou: 1 }, q: 'Cette fois, il y a un trou en haut du verre. Le papier sera…', choix: [['sec', 'sec', 'sec'], ['mouille', 'mouillé', 'mouille']], faire: 'Enfonce le verre tout droit, et guette les bulles.', pourquoi: 'Mouillé ! L’air s’échappe par le trou : ce sont les bulles. Alors l’eau prend sa place.' },
  { o: { flotte: 1 }, q: 'Un petit bateau flotte. On pose le verre par-dessus et on l’enfonce. Le bateau va…', choix: [['descend', 'descendre', 'descend'], ['haut', 'rester en haut', 'enhaut']], faire: 'Enfonce le verre tout droit, avec le bateau dessous.', pourquoi: 'Il descend, et sa voile reste sèche ! L’air du verre repousse l’eau vers le bas, et le bateau flotte toujours sur elle.' }],
  conclusion: { q: 'Qu’y a-t-il dans un verre « vide » ?', choix: [
    ['De l’air.', 1],
    ['Rien du tout.', 0, 'S’il n’y avait rien, l’eau serait montée dans le verre. Et d’où seraient venues les bulles ?'],
    ['De l’eau invisible.', 0, 'Le papier est resté sec : ce n’était donc pas de l’eau.']] } });
n7.push({ id: 'linge', titre: 'Le linge sèche', icone: 'calme', sim: 'linge', libre: 1, carnet: 'L’eau du linge s’évapore : elle part dans l’air. Elle part plus vite au soleil, au vent, et quand le linge est étalé.', essais: [
  { o: { but: 'soleil' }, q: 'Deux torchons pareils : l’un au soleil, l’autre à l’ombre. Lequel sèche le premier ?', choix: [['soleil', 'Au soleil', 'soleil'], ['ombre', 'À l’ombre', 'ombre']], faire: 'Accroche les deux torchons sur le fil.', pourquoi: 'Celui au soleil. La chaleur fait partir l’eau plus vite dans l’air : elle s’évapore.' },
  { o: { but: 'vent' }, q: 'Deux torchons pareils : l’un dans le vent, l’autre à l’abri. Lequel sèche le premier ?', choix: [['vent', 'Dans le vent', 'vent'], ['calme', 'À l’abri', 'calme']], faire: 'Accroche les deux torchons sur le fil.', pourquoi: 'Celui dans le vent. Le vent emporte l’air humide, et de l’air plus sec prend sa place.' },
  { o: { but: 'etale' }, q: 'Deux torchons pareils : l’un étalé, l’autre en boule. Lequel sèche le premier ?', choix: [['etale', 'L’étalé', 'etale'], ['boule', 'En boule', 'boule']], faire: 'Accroche les deux torchons sur le fil.', pourquoi: 'Le torchon étalé : il touche l’air de partout. Dans la boule, l’eau du milieu est enfermée.' }],
  conclusion: { q: 'Où est passée l’eau du torchon sec ?', choix: [
    ['Dans l’air : elle s’est évaporée.', 1],
    ['Elle est restée cachée dans le tissu.', 0, 'Le torchon serait encore mouillé, et plus lourd.'],
    ['Elle a disparu pour toujours.', 0, 'L’eau ne disparaît pas. On ne la voit plus, mais elle peut revenir : en buée, ou en pluie.']] } });
function propre(o) { for (var k in o) { if (typeof o[k] === 'string') { if (k !== 'id' && k !== 'sim' && k !== 'icone') o[k] = o[k].replace(/ ([:;!?»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (°C|g\b)/g, '$1\u00a0$2'); } else if (o[k] && typeof o[k] === 'object') propre(o[k]); } }
propre(n4); propre(n7); E[4] = E[4].concat(n4); E[7] = E[7].concat(n7);

// ★ 1 2 3 4 5. To add an experiment: its entry above, its name here, its truth in verifier.js.
window.MARCHES_MATIERE = [
  ['flotte1', 'boit', 'aimant1', 'lourd', 'melange1', 'chateau', 'chaud', 'glace4'],
  ['laine', 'flotte2', 'transvase', 'aimant2', 'flaque', 'melange2', 'limaille4'],
  ['etats', 'cloche', 'metaux', 'bain', 'bateau', 'linge'],
  ['fusion', 'poles', 'gel', 'boussole', 'buee', 'lignes'],
  ['gaz', 'sel', 'ebullition', 'matiere', 'filtre', 'enquete', 'tri'],
  ['volume', 'calcule', 'liquides', 'tiede', 'tour', 'satur', 'bobine', 'pression']
].map(function (l) { return l.map(function (id) { var r = null; [4, 7, 9].forEach(function (s) { E[s].forEach(function (x) { if (x.id === id) { x.serie = s; r = x; } }); }); if (!r) throw new Error(id); return r; }); });
})();
