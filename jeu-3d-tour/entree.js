/* La porte du jeu : la tour (sans rien dans l'adresse) ou La Défense (?lieu=defense). Chaque lieu a ses textes (secrets…js) et ses gestes. */
const defense = new URLSearchParams(location.search).get('lieu') === 'defense', $ = id => document.getElementById(id);
if (defense) {
  document.title = 'La Défense · Les secrets de la tour'; $('retour').href = './'; $('retour').textContent = '← La tour'; $('accueil').querySelector('h1').textContent = 'La Défense, en vrai'; $('voyage').href = './'; $('voyage').textContent = 'Aller à la tour Eiffel'; $('entrer').textContent = 'Les tours se montent…';
  $('intro').textContent = 'Te voici à La Défense, à côté de Paris. Les tours sont à leur vraie place. Entre sous la Grande Arche, monte sur son toit, et trouve quatre choses étranges.'; $('toile').setAttribute('aria-label', 'L’esplanade de La Défense et la Grande Arche. Touche le sol pour marcher, glisse pour regarder autour.'); $('sortir').setAttribute('aria-label', 'Revenir à la promenade');
  await new Promise((oui, non) => { const s = document.createElement('script'); s.src = 'secrets-defense.js?v=1'; s.onload = oui; s.onerror = non; document.head.append(s); }); await import('./defense.js?v=1');
} else await import('./jeu.js?v=12');
