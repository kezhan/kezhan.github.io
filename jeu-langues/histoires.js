// De petites histoires à écouter, puis des questions. Elles n'emploient que des phrases déjà enregistrées :
// en luxembourgeois, les vraies phrases de lod.lu (vraies.js) ; en allemand, anglais et chinois, les phrases du cours (donnees.js).
// Une histoire : son nom, son image, ses phrases dans l'ordre (avec leur image en luxembourgeois), ses questions : la bonne réponse est la première.
(function (r) {
  'use strict';
  var D = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : r.Cours;
  var COURS = [
    { id: 'zoo', nom: 'Au zoo', e: '🦁', ph: ['p5', 'p20', 'p49', 'p32', 'p11', 'p22'], q: [
      ['Où est assis le singe ?', '🐘 Sur l’éléphant', '🪑 Sur une chaise', '🌳 Dans un arbre'], ['Que mange le singe ?', '🍌 Des bananes', '🥕 Des carottes', '🍞 Du pain'], ['Quel animal est long ?', '🐍 Le serpent', '🦁 Le lion', '🐘 L’éléphant'], ['Que fait le lion ?', '📣 Il rugit', '😴 Il dort', '🏊 Il nage']] },
    { id: 'chat', nom: 'Le chat et la souris', e: '🐱', ph: ['p21', 'p9', 'p40', 'p42'], q: [
      ['Que boit le chat ?', '🥛 Du lait', '💧 De l’eau', '🧃 Du jus'], ['Où dort le chat ?', '🛏️ Sur le lit', '🪑 Sur la chaise', '🌳 Dans l’arbre'], ['Où est la souris, à la fin ?', '🛏️ Sous le lit', '📦 Dans une boîte', '🏠 Sur la maison']] },
    { id: 'ferme', nom: 'Une drôle de ferme', e: '🐔', ph: ['p10', 'p48', 'p31', 'p13', 'p58'], q: [
      ['Que mange la vache ?', '🌱 De l’herbe', '🥕 Des carottes', '🍞 Du pain'], ['Qui est tout sale ?', '🐷 Le cochon', '🐮 La vache', '🐴 Le cheval'], ['Où est assise la poule ?', '🚗 Sur la voiture', '🌳 Dans l’arbre', '🛏️ Sur le lit'], ['Qui est à côté de la vache ?', '🐴 Le cheval', '🐷 Le cochon', '🐶 Le chien']] },
    { id: 'etang', nom: 'Au bord de l’étang', e: '🐸', ph: ['p45', 'p44', 'p43', 'p37', 'p46'], q: [
      ['Qui nage sur l’étang ?', '🦆 Le canard', '🐰 Le lapin', '🐦 L’oiseau'], ['Où est l’oiseau ?', '🌳 Dans l’arbre', '🌊 Dans l’eau', '🏠 Sur la maison'], ['De quelle couleur est la grenouille ?', '🟢 Verte', '🔴 Rouge', '🔵 Bleue'], ['Où saute la grenouille ?', '🌊 Dans l’eau', '📦 Dans une boîte', '🌳 Dans l’arbre']] },
    { id: 'jardin', nom: 'Le lapin du jardin', e: '🐰', ph: ['p25', 'p57', 'p12', 'p53'], q: [
      ['Sur quoi est posé le papillon ?', '🌸 Sur la fleur', '🌳 Sur l’arbre', '🐰 Sur le lapin'], ['Que mange le lapin ?', '🥕 Des carottes', '🌱 De l’herbe', '🍌 Des bananes'], ['Où est le lapin, à la fin ?', '☂️ Sous le parapluie', '🛏️ Sous le lit', '📦 Dans une boîte'], ['De quelle couleur est la fleur ?', '🌸 Rose', '🔵 Bleue', '🟢 Verte']] },
    { id: 'plage', nom: 'À la mer', e: '🏖️', ph: ['p27', 'p17', 'p55', 'p16', 'p28'], q: [
      ['Où nageons-nous ?', '🌊 Dans la mer', '🛁 Dans la baignoire', '🏊 À la piscine'], ['Comment est le soleil ?', '🔥 Chaud', '❄️ Froid', '🌙 Caché'], ['Qu’est-ce que j’adore ?', '🍦 La glace', '🍰 Le gâteau', '🍞 Le pain'], ['Comment est la glace ?', '❄️ Froide', '🔥 Chaude', '🟢 Verte']] },
    { id: 'ballon', nom: 'Le ballon rouge', e: '🔴', ph: ['p39', 'p14', 'p47', 'p0', 'p60'], q: [
      ['De quelle couleur est le ballon ?', '🔴 Rouge', '🔵 Bleu', '🟡 Jaune'], ['Que fait le chien ?', '🏃 Il court', '😴 Il dort', '🍽️ Il mange'], ['Où est le ballon, à la fin ?', '🐶🐱 Entre le chien et le chat', '📦 Dans la boîte', '🌳 Dans l’arbre'], ['À quoi jouons-nous ?', '⚽ Au ballon', '🎲 Aux dés', '🎹 Au piano']] },
    { id: 'maison', nom: 'La maison rigolote', e: '🏠', ph: ['p51', 'p52', 'p41', 'p56', 'p59'], q: [
      ['Où est le chien ?', '🪑 Sous la chaise', '🛏️ Sur le lit', '🚗 Dans la voiture'], ['Qui est dans la baignoire ?', '🐙 La pieuvre', '🐶 Le chien', '🐟 Le poisson'], ['Où est la voiture ?', '🏠 Devant la maison', '🌳 Sous l’arbre', '🌊 Dans l’eau'], ['Qu’y a-t-il sur l’assiette ?', '🍰 Un gâteau', '🍎 Une pomme', '🍞 Du pain']] }
  ];
  var LUX = [
    { id: 'bebe', nom: 'Le bébé', e: '👶', ph: ['v-baby 👶 😢', 'v-milk 👩 🍼', 'v-brother 👦 👶', 'v-sleep 😴 🌙'], q: [
      ['Que fait le bébé, au début ?', '😢 Il pleure', '😴 Il dort', '😂 Il rit'], ['Qu’est-ce que maman réchauffe ?', '🍼 Du lait', '🍞 Du pain', '💧 De l’eau'], ['Qui fait attention à son petit frère ?', '👦 Le garçon', '👴 Le papi', '🐶 Le chien']] },
    { id: 'gateau', nom: 'Le gâteau de maman', e: '🍰', ph: ['v-cake 👩 🍰', 'v-strawberry 🍰 🍓', 'v-chocolate 🍬 🍫', 'v-ice-cream 🍨'], q: [
      ['Quel jour maman fait-elle un gâteau ?', '📅 Le samedi', '📅 Le lundi', '📅 Le mercredi'], ['Avec quoi le gâteau est-il décoré ?', '🍓 Une fraise', '🍒 Une cerise', '🍌 Une banane'], ['Qu’y avait-il au dessert ?', '🍨 Une glace', '🍐 Une poire', '🧀 Du fromage']] },
    { id: 'temps', nom: 'Quel temps !', e: '🌧️', ph: ['v-wind 🌬️ 🥶', 'v-coat 🧥 💨', 'v-umbrella 🌧️ ☂️', 'v-rainbow 👧 🌈'], q: [
      ['Que faut-il mettre quand il y a du vent ?', '🧥 Un manteau', '🩳 Un short', '🕶️ Des lunettes'], ['Que faut-il prendre quand il pleut ?', '☂️ Un parapluie', '⚽ Un ballon', '📖 Un livre'], ['Qu’est-ce que les enfants ont admiré ?', '🌈 L’arc-en-ciel', '⭐ Les étoiles', '⛄ Le bonhomme de neige']] },
    { id: 'nuit', nom: 'La nuit à la ferme', e: '🦊', ph: ['v-dog 🐶 🌙', 'v-chicken 🦊 🐔', 'v-cow 🐮 💨', 'v-horse 🐴 🌿'], q: [
      ['Qui a aboyé toute la nuit ?', '🐶 Les chiens', '🐱 Les chats', '🐴 Les chevaux'], ['Qui a pris une poule ?', '🦊 Le renard', '🐺 Le loup', '🐻 L’ours'], ['Quel animal s’est échappé ?', '🐮 Une vache', '🐷 Un cochon', '🐑 Un mouton'], ['Que font les chevaux dans le pré ?', '🏃 Ils galopent', '😴 Ils dorment', '🥕 Ils mangent']] },
    { id: 'dehors', nom: 'Au jardin', e: '🦋', ph: ['v-bird 🐦 🎶', 'v-butterfly 🦋 🌻', 'v-frog 🐸 🐸', 'v-snake 🐍 ☀️'], q: [
      ['Quand entend-on de nouveau les oiseaux ?', '🌷 Au printemps', '🍂 En automne', '❄️ En hiver'], ['De quoi le jardin est-il plein, en été ?', '🦋 De papillons', '🐍 De serpents', '🐭 De souris'], ['Où vivent les grenouilles ?', '💧 Dans l’étang', '🌳 Dans l’arbre', '🏠 Dans la maison'], ['Sur quoi le serpent prend-il le soleil ?', '🪨 Une pierre', '🪑 Une chaise', '🚗 Une voiture']] },
    { id: 'ecole', nom: 'Une journée d’école', e: '🏫', ph: ['v-school 🏫 🕗', 'v-write ✏️ ❓', 'v-teacher 👩‍🏫 📚', 'v-school2 🎒 🏠'], q: [
      ['À quelle heure commence l’école ?', '🕗 À huit heures', '🕘 À neuf heures', '🕙 À dix heures'], ['Qu’est-ce que la maîtresse n’a pas donné ?', '📚 Des devoirs', '🍎 Des pommes', '🖍️ Des crayons'], ['Où vont les enfants, à la fin ?', '🏠 À la maison', '🌊 À la mer', '🎪 Au cirque']] },
    { id: 'repas', nom: 'On prépare à manger', e: '🥕', ph: ['v-potato 👴 🥔', 'v-carrot 👨‍🍳 🥕', 'v-noodles 🍝 🍅', 'v-cheese 🧀 🌙'], q: [
      ['Que fait papi ?', '🥔 Il épluche des pommes de terre', '🍰 Il fait un gâteau', '🍞 Il coupe du pain'], ['Qu’est-ce que le cuisinier coupe en rondelles ?', '🥕 Des carottes', '🍌 Des bananes', '🍅 Des tomates'], ['Qu’y a-t-il avec les nouilles ?', '🍅 De la sauce tomate', '🧀 Du fromage', '🥛 Du lait'], ['Qu’est-ce que j’ai apporté pour ce soir ?', '🧀 Du fromage', '🍨 Une glace', '🍇 Du raisin']] },
    { id: 'voyage', nom: 'Les grandes vacances', e: '✈️', ph: ['v-friday ✈️ 📅', 'v-purple 🧳 🟣', 'v-lion 🦁 🦁', 'v-fish 🤿 🐟'], q: [
      ['Comment partons-nous en vacances ?', '✈️ En avion', '🚂 En train', '🚲 À vélo'], ['Quel jour partons-nous ?', '📅 Vendredi', '📅 Lundi', '📅 Dimanche'], ['De quelle couleur est mon pyjama ?', '🟣 Violet', '🔴 Rouge', '🟢 Vert'], ['Quels animaux avons-nous vus pendant le safari ?', '🦁 Des lions', '🐘 Des éléphants', '🦒 Des girafes']] }
  ];
  D.HISTOIRES = { lb: LUX, de: COURS, en: COURS, zh: COURS };
})(typeof window !== 'undefined' ? window : globalThis);
