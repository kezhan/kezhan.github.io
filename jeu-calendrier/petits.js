// La ronde du temps : les toutes premières questions, pour qui ne sait pas encore lire. Deux images, une seule est bonne, et tout est dit à voix haute.
// Une image s'écrit [dessin, ce qu'il montre] : jeu.js la dessine, verifier.js sait ce qu'on y voit.
(function (racine) {
'use strict';
function q(t, bon, faux, aide) { return { t: t, bon: bon, faux: faux, aide: aide }; }
var P = {
  // le niveau de chaque étape (voir Joueurs.avance)
  NIVEAUX: [3, 3.1, 3.2, 3.4, 3.6, 3.8],
  ETAPES: [
    { id: 'journuit', t: 'Le jour et la nuit', retenir: 'Le jour, il y a le soleil. La nuit, il fait noir et on dort.', questions: [
      q('Où est la nuit ?', ['ciel', 'nuit'], ['ciel', 'midi'], 'La nuit, il fait tout noir.'),
      q('Où est le soleil ?', ['ciel', 'midi'], ['ciel', 'nuit'], 'Le soleil est jaune. Il brille le jour.'),
      q('Où est la lune ?', ['ciel', 'nuit'], ['ciel', 'midi'], 'La lune se voit bien dans le ciel noir.'),
      q('Où fait-il jour ?', ['ciel', 'midi'], ['ciel', 'nuit'], 'Le jour, le ciel est clair et le soleil brille.')] },
    { id: 'timi', t: 'Que fait Timi ?', retenir: 'Timi mange le jour, et il dort la nuit.', questions: [
      q('Où est-ce que Timi dort ?', ['activite', 'nuit'], ['activite', 'midi'], 'Timi dort dans son lit.'),
      q('Où est-ce que Timi mange ?', ['activite', 'midi'], ['activite', 'nuit'], 'Timi mange à table.'),
      q('Où est-ce que Timi regarde un livre ?', ['activite', 'soir'], ['activite', 'midi'], 'Timi tient son livre dans ses mains.'),
      q('Où est-ce que Timi ferme les yeux ?', ['activite', 'nuit'], ['activite', 'soir'], 'Timi ferme les yeux pour dormir.')] },
    { id: 'chaudfroid', t: 'Chaud ou froid ?', retenir: 'En été, il fait chaud. En hiver, il fait froid.', questions: [
      q('Où est la neige ?', ['saison', 'hiver'], ['saison', 'ete'], 'La neige est blanche et froide.'),
      q('Où fait-il chaud ?', ['saison', 'ete'], ['saison', 'hiver'], 'Il fait chaud quand le soleil brille fort.'),
      q('Où fait-il froid ?', ['saison', 'hiver'], ['saison', 'ete'], 'Il fait froid quand il neige.'),
      q('Où est l’été ?', ['saison', 'ete'], ['saison', 'hiver'], 'L’été, le soleil brille et il n’y a pas de neige.')] },
    { id: 'habits', t: 'On s’habille !', retenir: 'Un bonnet quand il fait froid, un chapeau au soleil, des bottes sous la pluie, un pyjama au lit.', questions: [
      q('Il neige ! Où est le bonnet ?', ['tenue', 'hiver'], ['tenue', 'ete'], 'Le bonnet tient chaud à la tête.'),
      q('Timi va au lit. Où est le pyjama ?', ['tenue', 'pyjama'], ['tenue', 'hiver'], 'Le pyjama, c’est pour dormir.'),
      q('Il pleut ! Où sont les bottes ?', ['tenue', 'pluie'], ['tenue', 'pyjama'], 'Les bottes gardent les pieds au sec.'),
      q('Il fait très chaud ! Où est le short ?', ['tenue', 'ete'], ['tenue', 'hiver'], 'Avec un short, on n’a pas trop chaud.')] },
    { id: 'saisons', t: 'Les fleurs et les feuilles', retenir: 'Au printemps, les fleurs poussent. En automne, les feuilles tombent. En hiver, il neige.', questions: [
      q('Où sont les fleurs ?', ['saison', 'printemps'], ['saison', 'hiver'], 'Au printemps, les fleurs poussent dans l’herbe.'),
      q('Où sont les feuilles qui tombent ?', ['saison', 'automne'], ['saison', 'ete'], 'En automne, les feuilles sont orange et elles tombent.'),
      q('Où peut-on faire un bonhomme de neige ?', ['saison', 'hiver'], ['saison', 'printemps'], 'Il faut beaucoup de neige : c’est l’hiver.'),
      q('Où l’arbre est-il orange ?', ['saison', 'automne'], ['saison', 'hiver'], 'En automne, l’arbre devient orange.')] },
    { id: 'gateau', t: 'Le gâteau d’anniversaire', retenir: 'Une bougie pour un an, deux bougies pour deux ans, trois bougies pour trois ans !', questions: [
      q('Timi a un an. Où est le gâteau avec une bougie ?', ['gateau', 1], ['gateau', 3], 'Une bougie, toute seule sur le gâteau.'),
      q('Timi a deux ans. Où est le gâteau avec deux bougies ?', ['gateau', 2], ['gateau', 5], 'Compte avec moi : un, deux.'),
      q('Timi a trois ans. Où est le gâteau avec trois bougies ?', ['gateau', 3], ['gateau', 1], 'Compte avec moi : un, deux, trois.'),
      q('Où y a-t-il beaucoup de bougies ?', ['gateau', 6], ['gateau', 1], 'Une bougie, ce n’est pas beaucoup. Cherche l’autre gâteau !')] }
  ]
};
if (typeof module !== 'undefined' && module.exports) module.exports = P; else racine.Petits = P;
})(typeof window !== 'undefined' ? window : this);
