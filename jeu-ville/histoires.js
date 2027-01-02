/* The small stories that passers-by give in the street (missions.js plays them). Six stories of three to five steps, in real places of Paris and Luxembourg ; the people are invented, the places and what is said of them are true (outils-jeux/sources.md, « les histoires des passants »).
 * GENS: who they are and how they look (enfant.js). HISTOIRES[id]: v the city, qui the giver, ou [x, z] on the map of the game (metres, x east, z south ; snapped to the nearest pavement), lieu the real name of the place,
 *   appel: what the giver says first, merci: at the end, revu: when one comes back later (they remember), message: what arrives on the phone afterwards, suite: the story they point to,
 *   etapes: { t: 'q' a question | 'aller' walk somewhere | 'trouver' look for something | 'photo' | 'ordre' put in order | 'compter' count aloud }. n0, n1, n2: what changes for the youngest (nothing to read, everything is said), the middle ones, the older ones. */
export const GENS = {
  plume: { nom: 'Madame Plume', taille: 1.68, t: { peau: 2, poil: 0, coupe: 'long', haut: ['pull', '#2f8f5b'], bas: ['jupe', '#5a4636'], pieds: ['bottes', '#3a2a22'], tete: ['beret', '#b8432a'] } },
  atlas: { nom: 'Monsieur Atlas', taille: 1.78, t: { peau: 1, poil: 1, coupe: 'court', haut: ['chemise', '#e8e2d2'], bas: ['pantalon', '#33456e'], pieds: ['baskets', '#5a4636'], tete: ['chapeau', '#8a6a3c'] } },
  leo: { nom: 'Léo', taille: 1.22, t: { peau: 3, poil: 0, coupe: 'boucles', haut: ['tshirt', '#f0b429'], bas: ['short', '#3f78cf'], pieds: ['baskets', '#f4f2ea'] } },
  temoin: { nom: 'La fleuriste', taille: 1.7, t: { peau: 0, poil: 4, coupe: 'frange', haut: ['pull', '#c9497a'], bas: ['pantalon', '#2b2f3c'], pieds: ['baskets', '#f4f2ea'] } },
  rose: { nom: 'Mamie Rose', taille: 1.58, t: { peau: 1, poil: 3, coupe: 'court', haut: ['pull', '#c9497a'], bas: ['jupe', '#4b3f6b'], pieds: ['bottes', '#5a4636'], tete: ['chapeau', '#7a5cc4'] } },
  thill: { nom: 'Madame Thill', taille: 1.7, t: { peau: 0, poil: 2, coupe: 'couettes', haut: ['chemise', '#58a65c'], bas: ['pantalon', '#6b4630'], pieds: ['bottes', '#2f5a3a'], tete: ['casquette', '#f0b429'] } },
  marco: { nom: 'Marco', taille: 1.8, t: { peau: 2, poil: 0, coupe: 'court', haut: ['marin', '#3f78cf'], bas: ['short', '#c9b38a'], pieds: ['baskets', '#f4f2ea'], dos: ['sac', '#e2543b'] } },
  mia: { nom: 'Mia', taille: 1.3, t: { peau: 4, poil: 0, coupe: 'afro', haut: ['tshirt', '#7a5cc4'], bas: ['short', '#2f8f83'], pieds: ['baskets', '#f4f2ea'], tete: ['casque', '#e2543b'] } },
  reparateur: { nom: 'Le réparateur', taille: 1.76, t: { peau: 1, poil: 1, coupe: 'court', haut: ['chemise', '#33456e'], bas: ['pantalon', '#2b2f3c'], pieds: ['bottes', '#2a211d'] } }
};
export const HISTOIRES = {
  // ---------- Paris
  colis: { v: 'paris', qui: 'plume', ou: [385, 8], lieu: 'quai de la Mégisserie', titre: 'Le colis de la bouquiniste', suite: 'chat',
    appel: 'Bonjour ! Je vends de vieux livres au bord de la Seine. Un monsieur m’a acheté un atlas, et il l’a oublié ! Il m’attend sur le Pont Neuf. Tu le lui portes ?',
    fin: 'atlas', merci: 'Un atlas bien livré ! Je le dirai à Madame Plume. Merci, facteur.', revu: 'Ah, mon facteur préféré ! Grâce à toi, un atlas a retrouvé son lecteur.',
    message: 'Merci pour l’atlas ! Au fait : place Dauphine, tout près du Pont Neuf, un petit garçon cherche son chat.',
    etapes: [
      { t: 'q', n0: { q: 'Le Pont Neuf est tout au bout du quai. Des flèches vont s’allumer par terre. Qu’est-ce que tu suis ?', c: ['Les flèches', 'Les pigeons'], im: ['fleche', 'pigeon'], ok: 0, r: 'Oui ! Les flèches montrent le chemin. Tiens, voilà le colis.' },
        n1: { t: 'tourner', vers: 'O', q: 'Le Pont Neuf est à l’ouest. Sur la petite carte ronde, la lettre N montre le nord. Tourne-toi vers l’ouest, puis appuie sur « C’est par là ».', va: 'Je me tourne', non: { N: 'Là, tu regardes vers le nord : le N de la carte est devant toi. Quand on regarde le nord, l’ouest est à gauche.', E: 'Là, tu regardes vers l’est. L’ouest est juste derrière toi.', S: 'Là, tu regardes vers le sud. Mets le N de la carte à ta droite : tu regarderas l’ouest.', O: '' }, r: 'Oui, l’ouest est par là ! Nord devant, est à droite, sud derrière, ouest à gauche. Tiens, voilà le colis.' },      // GR74: answered by turning oneself, not by tapping
        n2: { t: 'arpenter', m: 400, tol: 45, sens: [-1, 0], par: 'atlas', porte: 'colis', nom: 'Tes pas', q: 'Sur mon plan, un centimètre vaut cent mètres. Le Pont Neuf est à quatre centimètres, vers l’ouest, le long du quai. Tiens, voilà le colis. Je compte tes pas : quand tu penses y être, appuie sur « J’y suis ».', va: 'Je pars', compte: 'Nombre de pas depuis l’étal :', court: 'Ce n’est pas encore là. Sur le plan : 4 centimètres, et 1 centimètre vaut 100 mètres.', long: 'Tu es allé trop loin. Sur le plan : 4 centimètres, et 1 centimètre vaut 100 mètres.', envers: 'Le Pont Neuf est vers l’ouest : longe le quai dans l’autre sens.', r: '400 pas : quatre fois cent, c’est l’échelle du plan. Te voilà au Pont Neuf ! Monsieur Atlas est tout près.' } },      // GR74: the scale of the plan is walked: 4 cm, 400 steps (the bridge is 425 m away on the game's map)
      { t: 'aller', ou: [-40, 10], nom: 'le Pont Neuf', porte: 'colis', qui: 'atlas', arrive: 'Mon atlas ! Je le croyais perdu. Je vous dois combien, déjà ?' },
      { t: 'q', qui: 'atlas', n0: { q: 'Le livre coûte deux pièces. Je te donne trois pièces. Combien m’en rends-tu ?', c: ['Une pièce', 'Deux pièces', 'Trois pièces'], im: ['p1', 'p2', 'p3'], ok: 0, r: 'Une pièce ! Trois, moins deux, il en reste une.' },
        n1: { q: 'L’atlas coûte 7 curios. Je te donne un billet de 10. Combien me rends-tu ?', c: ['2 curios', '3 curios', '17 curios'], ok: 1, r: '3 curios : de 7 pour aller à 10, il en faut 3. On compte en montant, comme les marchands.' },
        n2: { q: 'L’atlas coûte 12,50 curios. Je te donne un billet de 20. Combien me rends-tu ?', c: ['7,50 curios', '8,50 curios', '6,50 curios'], ok: 0, r: '7,50 curios. De 12,50 à 13 : 0,50. De 13 à 20 : 7. On compte en montant, comme les marchands.' } },
      { t: 'q', qui: 'atlas', n0: { q: 'Ce pont s’appelle le Pont Neuf. Pourtant, il est très, très vieux ! Neuf, ça veut dire…', c: ['Tout nouveau', 'Tout cassé'], im: ['neuf', 'casse'], ok: 0, r: 'Tout nouveau ! Il était neuf il y a très longtemps. Le nom est resté.' },
        n1: { q: 'Ce pont est le plus vieux de Paris encore debout. Il était neuf en 1607. C’était il y a…', c: ['Plus de 400 ans', 'Environ 40 ans', 'Plus de 4 000 ans'], ok: 0, r: 'Plus de 400 ans. Le nom, lui, n’a pas vieilli.' },
        n2: { q: 'Ce pont était neuf en 1607. En 2027, depuis combien d’années porte-t-il son nom ?', c: ['320 années', '420 années', '520 années'], ok: 1, r: '420 ans : de 1607 à 2007, cela fait 400, et encore 20. C’est le plus vieux pont de Paris encore debout.' } }] },
  chat: { v: 'paris', qui: 'leo', ou: [47, 85], lieu: 'place Dauphine', titre: 'Le chat de la place Dauphine', suite: 'photo',
    appel: 'Mon chat Réglisse est parti ! Il est tout noir, avec les pattes blanches. Tu m’aides à le chercher ?',
    merci: 'Réglisse ! Tu es revenu ! Merci, merci, merci.', revu: 'Réglisse te reconnaît : il ronronne dès que tu arrives !',
    message: 'Réglisse dort sur mon lit. Ma mamie est assise place du Petit Pont. Elle voudrait une photo. Tu sais prendre des photos ?',
    etapes: [
      { t: 'aller', ou: [72, 112], nom: 'la fleuriste', qui: 'temoin', n0: { arrive: 'Un chat noir ? Oui ! Il est parti par là, vers l’eau. Suis les flèches !' }, n1: { arrive: 'Un chat noir ? Je l’ai vu filer vers le nord, du côté du quai de l’Horloge.' }, n2: { arrive: 'Un chat noir ? Il a filé vers le nord, du côté du quai de l’Horloge. Sur la petite carte, cherche le N.' } },
      { t: 'q', qui: 'temoin', n0: { q: 'Comment est Réglisse, déjà ?', c: ['Noir, les pattes blanches', 'Tout roux'], im: ['chatnoir', 'chatroux'], ok: 0, r: 'Noir, avec les pattes blanches. Regarde bien les pattes !' },
        n1: { q: 'Tu es sur la place et tu regardes vers le sud. Le nord est…', c: ['Derrière toi', 'À ta droite', 'Devant toi'], ok: 0, r: 'Derrière toi : le nord et le sud se tournent le dos. Va voir du côté du quai !' },
        n2: { t: 'tourner', vers: 'ombre', midi: true, q: 'Midi sonne. À midi, le soleil est au sud : ton ombre montre le nord. Le chat a filé vers le nord. Mets-toi au soleil et tourne-toi comme ton ombre !', va: 'Je me tourne',
          non: { A: 'Ici, tu es à l’ombre d’une maison : tu n’as pas d’ombre à toi. Avance jusqu’au soleil.', S: 'Tu as le soleil en face : là, c’est le sud. Ton ombre est dans ton dos.', E: 'Ton ombre part vers ta gauche. Tourne-toi encore vers elle.', O: 'Ton ombre part vers ta droite. Tourne-toi encore vers elle.' }, r: 'Ton ombre est devant toi, le soleil dans ton dos : tu regardes le nord. Une boussole sans boussole ! Le quai est par là.' } },
      { t: 'trouver', ou: [91, 44], nom: 'le quai de l’Horloge', dit: 'Deux chats ! Lequel est Réglisse ? Approche-toi et regarde bien.', choses: [{ k: 'chat', c: ['#e08a3c', '#e08a3c'], d: [-3, 1], non: 'Ce chat-là est tout roux. Réglisse est noir, avec les pattes blanches.' }, { k: 'chat', c: ['#26222a', '#fffaf0'], d: [3, -1], ok: 1, oui: 'Noir, les pattes blanches : c’est Réglisse ! Il se frotte contre ta jambe.' }] },
      { t: 'aller', ou: [47, 85], nom: 'Léo, place Dauphine', avec: 'chat', retour: 1 },
      { t: 'q', n0: { q: 'Réglisse a quatre pattes. Toi, tu as combien de jambes ?', c: ['Deux', 'Quatre'], im: ['p2', 'p4'], ok: 0, r: 'Deux ! Et lui, quatre. Ma place s’appelle Dauphine, comme un petit prince d’autrefois.' },
        n1: { q: 'Ma place s’appelle Dauphine. Le dauphin, autrefois, c’était…', c: ['Le fils aîné du roi', 'Le poisson du roi'], ok: 0, r: 'Le fils aîné du roi ! Celui de cette place est né en 1601. Il est devenu le roi Louis XIII.' },
        n2: { q: 'Le dauphin de cette place est né en 1601. Le pont d’à côté a été fini en 1607. Quel âge avait le petit prince ?', c: ['6 ans', '16 ans', '60 ans'], ok: 0, r: '6 ans : 1607 moins 1601. Son père, le roi Henri IV, a choisi le nom de la place.' } }] },
  photo: { v: 'paris', qui: 'rose', ou: [352, 464], lieu: 'place du Petit Pont', titre: 'La photo pour Mamie Rose',
    appel: 'Mes jambes ne veulent plus marcher loin. Notre-Dame est juste là-bas, et je ne l’ai pas revue depuis qu’elle a rouvert. Tu me la prends en photo ?',
    merci: 'Qu’elle est belle ! Je la mets sur ma cheminée. Merci, mon grand reporter.', revu: 'Mon reporter ! Ta photo est sur ma cheminée. Tout le monde me demande qui l’a prise.',
    message: 'Ta photo est sur ma cheminée. Elle est aussi dans ton téléphone : regarde dans « Photos ».',
    etapes: [
      { t: 'q', n0: { q: 'Je voudrais la photo de…', c: ['La grande église', 'Un bateau', 'Un chat'], im: ['eglise', 'bateau', 'chatroux'], ok: 0, r: 'La grande église : Notre-Dame. Suis les flèches jusqu’à la grande place.' },
        n1: { q: 'Notre-Dame est à l’est d’ici. Sur la petite carte ronde, la lettre N montre le nord. Quand on regarde vers le nord, où est l’est ?', c: ['À droite', 'À gauche', 'Derrière'], ok: 0, r: 'À droite ! Nord devant, est à droite. Suis la Seine, la cathédrale est au bout.' },
        n2: { q: 'Notre-Dame est à 150 mètres à l’est. Tu fais un pas de 75 centimètres. Combien de pas, à peu près ?', c: ['20 pas', '200 pas', '2 000 pas'], ok: 1, r: '200 pas : deux pas font 1,50 mètre, il en faut cent fois plus pour 150 mètres.' } },
      { t: 'photo', ou: [452, 418], vers: [540, 459], leve: .22, titre: 'Notre-Dame de Paris', nom: 'le parvis de Notre-Dame', dit: 'Tourne-toi vers la cathédrale, puis appuie sur le bouton.' },
      { t: 'aller', ou: [352, 464], nom: 'Mamie Rose', retour: 1 },
      { t: 'q', n0: { q: 'Oh, la belle photo ! L’église a été fermée longtemps, et maintenant elle est…', c: ['Ouverte', 'Cachée'], im: ['ouvert', 'casse'], ok: 0, r: 'Ouverte ! On l’a réparée après un grand feu.' },
        n1: { q: 'Un incendie a abîmé Notre-Dame en 2019. Elle a rouvert en décembre 2024. Combien d’années de travaux, à peu près ?', c: ['5 années', '15 années', '50 années'], ok: 0, r: '5 ans : de 2019 à 2024. Au Moyen Âge, il avait fallu presque deux siècles pour la bâtir.' },
        n2: { q: 'La première pierre de Notre-Dame a été posée en 1163. Elle a rouvert en 2024. Combien d’années entre les deux ?', c: ['761 années', '861 années', '961 années'], ok: 1, r: '861 ans : de 1163 à 2163, mille ans ; on en retire 139. Ceux qui ont posé la première pierre n’ont jamais vu la fin.' } }] },
  // ---------- Luxembourg
  marche: { v: 'luxembourg', qui: 'thill', ou: [11, 0], lieu: 'place Guillaume II', titre: 'Le marché du Knuedler', suite: 'visite',
    appel: 'Moi, je vends mes légumes sur cette place. Mais ce matin, je suis toute seule pour monter mon étal ! Tu me donnes un coup de main ?',
    merci: 'Mon étal est prêt, et la première cliente est servie. Merci ! Tiens, une pomme.', revu: 'Voilà mon aide de marché ! Depuis l’autre jour, mes pommes sont bien rangées.',
    message: 'Merci pour l’étal ! Place d’Armes, un visiteur tourne en rond avec son plan. Il cherche le palais.',
    note: 'Ce marché-ci est inventé. La place, elle, est vraie.',
    etapes: [
      { t: 'aller', ou: [46, 14], nom: 'les caisses', chose: 'caisses', n0: { arrive: 'Une caisse de pommes ! Prends-la, et rapporte-la à l’étal.' }, n1: { arrive: 'Une caisse de pommes ! Prends-la, et rapporte-la à l’étal.' }, n2: { arrive: 'Une caisse de pommes : elle pèse six kilos. Rapporte-la à l’étal.' }, seul: 1 },
      { t: 'aller', ou: [11, 0], nom: 'l’étal de Madame Thill', porte: 'caisse', retour: 1 },
      { t: 'q', n0: { q: 'Où vont les pommes ?', c: ['Avec les fruits', 'Avec les chaussures'], im: ['pomme', 'chaussure'], ok: 0, r: 'Avec les fruits ! Les pommes, les poires, les cerises.' },
        n1: { q: 'Un kilo de pommes coûte 3 curios. Une dame en veut 2 kilos. Qu’est-ce que j’écris sur l’ardoise ?', c: ['5 curios', '6 curios', '32 curios'], ok: 1, r: '6 curios : deux fois trois.' },
        n2: { q: 'La caisse pèse 6 kilos et je l’ai payée 12 curios. Je vends le kilo 3 curios. Combien me reste-t-il, la caisse vendue ?', c: ['6 curios', '18 curios', '3 curios'], ok: 0, r: '6 curios : je vends 6 fois 3, cela fait 18, et j’en ai dépensé 12. C’est cela, gagner sa vie.' } },
      { t: 'q', n0: { q: 'La dame veut trois pommes. Je lui en donne…', c: ['Trois', 'Une'], im: ['p3', 'p1'], ok: 0, r: 'Trois ! Une, deux, trois.' },
        n1: { q: 'La dame doit 6 curios. Elle me donne un billet de 10. Je lui rends…', c: ['4 curios', '6 curios', '16 curios'], ok: 0, r: '4 curios : de 6 pour aller à 10.' },
        n2: { q: 'La dame prend 2,5 kilos à 3 curios le kilo. Elle donne un billet de 10. Je lui rends…', c: ['2,50 curios', '3,50 curios', '7,50 curios'], ok: 0, r: '2,50 curios : 2,5 fois 3 font 7,50 ; de 7,50 à 10, il reste 2,50.' } },
      { t: 'q', ecrit: 'Moien !', n0: { q: 'Les gens d’ici appellent cette place d’un drôle de nom, qui vient d’un nœud. Un nœud, on en fait avec…', c: ['Une corde', 'Une pomme'], im: ['corde', 'pomme'], ok: 0, r: 'Une corde ! Des moines habitaient ici. Ils portaient une corde à nœuds comme ceinture.' },
        n1: { q: 'La dame m’a dit le mot écrit sur l’ardoise, en luxembourgeois. Il veut dire…', c: ['Bonjour', 'Au revoir', 'Merci'], ok: 0, r: 'Bonjour ! Le mot vient du matin, mais on le dit toute la journée.' },
        n2: { q: 'La dame m’a dit le mot de l’ardoise : « bonjour », en luxembourgeois. Et cette place, les gens d’ici l’appellent d’un nom qui vient d’un nœud. Le nœud de quoi ?', c: ['De la corde des moines', 'D’une cravate', 'D’un bateau'], ok: 0, r: 'De la corde que les moines franciscains portaient à la ceinture. Leur couvent était ici.' } }] },
  visite: { v: 'luxembourg', qui: 'marco', ou: [-99, -64], lieu: 'place d’Armes', titre: 'Le visiteur perdu', suite: 'velo',
    appel: 'Buongiorno ! Je viens d’Italie. Je cherche le palais du grand-duc, et je tourne mon plan dans tous les sens. Tu m’y emmènes ?',
    merci: 'Le palais ! Sans toi, je tournerais encore. Grazie !', revu: 'Buongiorno ! J’ai montré la photo du palais à toute ma famille. Et j’ai dit : un guide d’ici m’a aidé.',
    message: 'Grazie ! Place de la Constitution, sous la dame dorée, une petite fille pousse son vélo. Elle a l’air embêtée.',
    etapes: [
      { t: 'q', n0: { q: 'Je te suis ! On traverse la rue où il y a…', c: ['Des bandes blanches', 'Des voitures qui roulent'], im: ['zebre', 'auto'], ok: 0, r: 'Les bandes blanches : le passage piéton. Je te suis !' },
        n1: { q: 'Sur mon plan, le palais est à droite de la place d’Armes. Le haut du plan, c’est le nord. Le palais est donc…', c: ['À l’est', 'À l’ouest', 'Au sud'], ok: 0, r: 'À l’est ! Sur un plan, le nord est en haut, l’est à droite. Je te suis.' },
        n2: { q: 'Sur mon plan, le palais est à 3 centimètres à droite. Un centimètre vaut 100 mètres. Où allons-nous ?', c: ['300 mètres à l’est', '300 mètres à l’ouest', '30 mètres au nord'], ok: 0, r: '300 mètres à l’est : la droite du plan, c’est l’est. Je te suis.' } },
      { t: 'aller', ou: [196, -30], nom: 'le palais grand-ducal', avec: 'marco' },
      { t: 'q', n0: { q: 'Grazie ! Chez moi, en Italie, cela veut dire…', c: ['Merci', 'Au secours'], im: ['coeur', 'casse'], ok: 0, r: 'Merci ! C’est un mot que l’on dit avec un sourire.', dit: ['Grazie!', 'it-IT'] },
        n1: { q: 'Grazie ! Chez moi, en Italie, cela veut dire…', c: ['Merci', 'Bonjour', 'Pardon'], ok: 0, r: 'Merci ! Dans toutes les langues, c’est un des premiers mots que l’on apprend.', dit: ['Grazie!', 'it-IT'] },
        n2: { q: 'Grazie ! Je te le dis dans ma langue. Chez moi, en Italie, cela veut dire…', c: ['Merci', 'Bonjour', 'Pardon'], ok: 0, r: 'Merci ! Tu viens de guider quelqu’un dans une ville, avec un plan et une boussole : tu peux le refaire partout.', dit: ['Grazie!', 'it-IT'] } },
      { t: 'q', n0: { q: 'Un grand-duc habite ici. Sa maison s’appelle…', c: ['Un palais', 'Un garage'], im: ['palais', 'auto'], ok: 0, r: 'Un palais ! Avant, c’était la mairie de la ville.' },
        n1: { q: 'Mon guide dit : ce palais a été bâti vers 1573. D’abord, c’était…', c: ['La mairie', 'Une gare', 'Un stade'], ok: 0, r: 'La mairie ! La famille du grand-duc y habite depuis 1890.' },
        n2: { q: 'Mon guide dit : bâti vers 1573, c’était d’abord la mairie. La famille du grand-duc y habite depuis 1890. En 2027, cela fait combien d’années ?', c: ['137 années', '237 années', '37 années'], ok: 0, r: '137 ans : de 1890 à 1990, cent ans, et encore 37.' } }] },
  velo: { v: 'luxembourg', qui: 'mia', ou: [-71, 145], lieu: 'place de la Constitution', titre: 'Le vélo de Mia',
    appel: 'Mon vélo ne roule plus. Le pneu est tout plat ! Tu m’aides à le réparer ?',
    merci: 'Il roule ! Je remets mon casque, et je file. Merci !', revu: 'Regarde, mon pneu tient toujours ! Maintenant, c’est moi qui répare les vélos des copains.',
    message: 'Mon vélo roule comme un neuf ! J’ai dit à tout le monde que tu sais réparer.',
    etapes: [
      { t: 'q', n0: { q: 'Regarde bien mon vélo. Qu’est-ce qui est tout plat ?', c: ['La roue', 'La selle'], im: ['roue', 'selle'], ok: 0, r: 'La roue ! Il n’y a plus d’air dedans.' },
        n1: { q: 'Le pneu est plat. Qu’est-ce qui est sorti par le trou ?', c: ['L’air', 'L’eau', 'La lumière'], ok: 0, r: 'L’air ! On ne le voit pas, mais il tient tout le vélo.' },
        n2: { q: 'Le pneu est plat : l’air est sorti par un trou. Pour trouver un trou minuscule, le réparateur plonge la chambre à air dans l’eau. Que voit-il ?', c: ['Des bulles', 'De la fumée', 'Rien du tout'], ok: 0, r: 'Des bulles : l’air s’échappe par le trou et remonte dans l’eau.' } },
      { t: 'aller', ou: [-56, 82], nom: 'le réparateur, rue Notre-Dame', qui: 'reparateur', n0: { arrive: 'Un pneu plat ? Tiens, une rustine et ma pompe. Rapporte-les-moi après !' }, n1: { arrive: 'Un pneu plat ? Tiens, une rustine et ma pompe. Rapporte-les-moi après !' }, n2: { arrive: 'Un pneu plat ? Tiens, une rustine et ma pompe. Et regarde la boussole : tu es venu par le nord, tu repars vers le sud.' } },
      { t: 'aller', ou: [-71, 145], nom: 'Mia, place de la Constitution', porte: 'pompe', retour: 1 },
      { t: 'ordre', n0: { q: 'Dans quel ordre ? Touche ce qu’on fait en premier, puis la suite.', c: ['Coller la rustine', 'Gonfler'], im: ['rustine', 'pompe'] }, n1: { q: 'Dans quel ordre ? Touche ce qu’on fait en premier, puis la suite.', c: ['Trouver le trou', 'Coller la rustine', 'Gonfler'] }, n2: { q: 'Dans quel ordre ? Touche ce qu’on fait en premier, puis la suite.', c: ['Démonter le pneu', 'Trouver le trou', 'Coller la rustine', 'Gonfler'] }, r: 'C’est l’ordre ! Gonfler d’abord ne servirait à rien : l’air ressortirait par le trou.' },
      { t: 'compter', n0: { n: 5, q: 'Maintenant, on gonfle ! Cinq coups de pompe. Compte avec moi.' }, n1: { n: 8, q: 'Maintenant, on gonfle ! Huit coups de pompe. Compte avec moi.' }, n2: { n: 12, q: 'Maintenant, on gonfle ! Douze coups de pompe : une douzaine.' }, mot: 'Un coup de pompe', r: 'Le pneu est dur ! Au-dessus de nous, la dame dorée nous regarde : les gens d’ici l’appellent « la dame en or ».' }] }
};
// when the three stories of a city are done: everybody meets again
export const FETES = { paris: { ou: [40, 92], lieu: 'place Dauphine', qui: ['plume', 'leo', 'rose'], message: 'Surprise ! Viens place Dauphine : on t’attend tous les trois, avec un goûter.', dit: 'Le facteur, le détective et le reporter : c’est toi, les trois ! Paris te dit merci. Un goûter, une photo, et tu es des nôtres.' },
  luxembourg: { ou: [-96, -60], lieu: 'place d’Armes', qui: ['thill', 'marco', 'mia'], message: 'Surprise ! Viens place d’Armes : on t’attend tous les trois, avec un goûter.', dit: 'L’aide de marché, le guide et le réparateur : c’est toi, les trois ! Luxembourg te dit merci. Un goûter, une photo, et tu es des nôtres.' } };
// the eight directions, for the line that says where one is going
export const ROSE = ['au nord', 'au nord-est', 'à l’est', 'au sud-est', 'au sud', 'au sud-ouest', 'à l’ouest', 'au nord-ouest'];
