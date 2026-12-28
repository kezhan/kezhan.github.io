/* Académia : parler au chef avant de le combattre. Un seul moment, chez le Dragon du Temps, à partir de 6 ans et
   jusqu'à son premier badge : un bouton de plus derrière sa porte, « Lui parler » ; Entrer reste le premier et va
   aussi vite. Il garde un compagnon enfermé : l'enfant parie pourquoi, regarde sa salle, demande, se met à sa place,
   puis décide. Comprendre n'est pas tout accepter : le compagnon doit sortir quand même. Mais le Dragon compris se
   bat moins fort : une bonne réponse de moins au premier combat (js/combat.js), et une autre phrase à la porte.
   Rien n'est perdu à se tromper : on voit ce que cela donne, puis on choisit encore. Gardé dans P().compris. */
const CHEF_A_ECOUTER = "germania";
const chefCompris = id => !!(P() && P().compris && P().compris[id]);
const encoreGardien = id => id === CHEF_A_ECOUTER && P().age > 5 && !(regionEtat(id).badges > 0);
const peutParlerAuChef = id => encoreGardien(id) && !chefCompris(id);
// the fight that follows: the chief who was listened to starts one right answer lower, until he is beaten once
const chefAdouci = id => encoreGardien(id) && chefCompris(id);

function parlerAuChef(regionId, entrer){
  const r = regionDe(regionId), boss = CLES_BOSS[regionId], opts = {quitter: true};
  const dit = (lignes, choix) => dialogue(`${r.icone} ${r.boss}`, boss, lignes, choix, opts);
  const choix = l => l.map(([texte, action]) => ({texte, classe: "gris", dit: texte.replace(/([^.!?])$/, "$1."), action}));
  const suite = (texte, action) => [{texte, action}];
  const PARIS = ["Tu avais parié sur la méchanceté. Écoute bien.", "Tu avais parié sur la solitude. Bien vu !", "Tu avais parié sur l'oubli. Mais il le regarde tout le temps."];
  const debut = () => dit(["Le Dragon garde un compagnon dans une bulle d'ombre. Pourtant, il lui a mis un coussin, et du feu pour avoir chaud.", "À ton avis, pourquoi ?"],
    choix([["Il est méchant", () => regarder(0)], ["Il a peur d'être seul", () => regarder(1)], ["Il l'a oublié là", () => regarder(2)]]));
  const regarder = pari => dit(["Regarde sa salle. Deux bols sur la table. Un seul a servi.", "Et cent traits sur le mur : il compte les jours. Que lui dire ?"],
    choix([["Pourquoi le gardes-tu ?", () => reponse(pari)], ["Rends-le tout de suite !", () => ferme(pari)]]));
  const ferme = pari => dit(["Le Dragon souffle de la fumée et se tourne vers le mur. On ne sait toujours pas pourquoi."], suite("Demander autrement", () => regarder(pari)));
  const reponse = pari => dit([`${PARIS[pari]} « Le soir, tout le monde rentre. Moi, je reste seul. Lui, au moins, il est là. »`,
    "Mets-toi à sa place : une grande salle, le tic-tac, et personne."], suite("Et le compagnon ?", decider));
  const decider = () => dit(["Mets-toi aussi à la place du compagnon : il tape contre la bulle. Il veut sortir. Que décides-tu ?"],
    choix([["Le lui laisser", laisser], ["Lui dire qu'il est bête", vexer], ["Dire non, et promettre de revenir", promettre]]));
  const laisser = () => dit(["Le Dragon est content. Mais le compagnon tape encore. Comprendre le Dragon, d'accord. Lui laisser un prisonnier, non !"], suite("Essayer autrement", decider));
  const vexer = () => dit(["Le Dragon serre la bulle plus fort. Il est toujours seul, et le compagnon aussi."], suite("Essayer autrement", decider));
  const promettre = () => {
    const p = P(); p.compris = p.compris || {}; p.compris[regionId] = 1; sauver();
    dit(["« Non, il doit sortir. Mais je reviendrai te voir. » Le Dragon baisse un peu ses griffes. « Tu reviendras vraiment ? »",
      "Il a encore du mal à lâcher la bulle. Mais il se battra moins fort !"],
      [{texte: "⚔️ Entrer", dit: "Touche Entrer pour libérer le compagnon,", action: entrer}, {texte: "↩️ Pas maintenant", dit: "ou Pas maintenant.", action: () => {}}]);
  };
  debut();
}
