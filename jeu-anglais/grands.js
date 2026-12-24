// Hello ! Le voyage en ballon, la grande ville : huit escales de 9 à 12 ans (CM1 à 6e). De vraies phrases, de plus en plus difficiles.
// Ici le contenu seulement (jeu.js le joue, verifier.js le contrôle). Anglais britannique.
// Dans un texte français, [ces crochets] entourent de l'anglais : il s'écrit en gras et se dit avec la voix anglaise.
//   trous     : [phrase avec ___, bonne réponse, [[faux, pourquoi], [faux, pourquoi]], traduction]
//   ordres    : [phrase, traduction, mot en trop, pourquoi il est en trop]
//   reponses  : [ce que dit Kiko, bonne réponse, [[faux, pourquoi], [faux, pourquoi]], traduction du tout]
//   questions : [la réponse de Kiko, la question qui va avec, [[faux, pourquoi], [faux, pourquoi]], traduction de la réponse]
//   ecoutes   : [texte à écouter, question, bonne réponse, [[faux, pourquoi], [faux, pourquoi]], ce qui le prouve]
(function (racine) {
  'use strict';
  function nb(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }

  var ESCALES = [
    { id: 'gare', nom: 'la gare', sujet: 'se présenter', age: 8.8, ciel: '#cfe9fb', sol: '#c9c2d6', regle: 'Le verbe change avec la personne : [I am], [he is], [they are].',
      lecon: [['I am Lily.', 'Je suis Lily.'], ['You are my friend.', 'Tu es mon amie.'], ['He is my brother.', 'C’est mon frère.'], ['She is ten.', 'Elle a dix ans.'], ['It is a train.', 'C’est un train.'], ['We are happy.', 'Nous sommes contents.'], ['They are not here.', 'Ils ne sont pas ici.']],
      plan: [['trous', 5], ['reponses', 2], ['ordres', 2], ['ecoutes', 1]],
      trous: [
        ['Hello! I ___ Lily.', 'am', [['is', '[is] va avec [he], [she] ou [it].'], ['are', '[are] va avec [you], [we] ou [they].']], 'Bonjour ! Je suis Lily.'],
        ['Tom ___ my brother.', 'is', [['am', '[am] ne va qu’avec [I].'], ['are', '[are] va avec plusieurs personnes, ou avec [you]. Tom est tout seul.']], 'Tom est mon frère.'],
        ['My sister and I ___ at the station.', 'are', [['is', 'Ma sœur et moi, cela fait deux personnes : c’est [we].'], ['am', '[am] va avec [I] tout seul. Ici, ils sont deux : c’est [we].']], 'Ma sœur et moi sommes à la gare.'],
        ['The trains ___ red.', 'are', [['is', '[trains] a un [s] : il y en a plusieurs.'], ['am', '[am] ne va qu’avec [I].']], 'Les trains sont rouges.'],
        ['This girl is my friend. ___ is ten.', 'She', [['He', '[He] remplace un garçon.'], ['They', '[They] remplace plusieurs personnes.']], 'Cette fille est mon amie. Elle a dix ans.'],
        ['I ___ nine years old.', 'am', [['have', 'En anglais, on n’« a » pas neuf ans, on « est » neuf ans.'], ['is', '[is] va avec [he], [she] ou [it].']], 'J’ai neuf ans.'],
        ['This boy is Ben. ___ bag is blue.', 'His', [['Her', '[Her] veut dire « à elle ». Ben est un garçon.'], ['He', '[He] veut dire « il ». On cherche « son ».']], 'Ce garçon, c’est Ben. Son sac est bleu.'],
        ['This girl is Lily. ___ hat is red.', 'Her', [['His', '[His] veut dire « à lui ». Lily est une fille.'], ['She', '[She] veut dire « elle ». On cherche « son ».']], 'Cette fille, c’est Lily. Son chapeau est rouge.'],
        ['Tom and Ben ___ not at home.', 'are', [['is', 'Tom et Ben, cela fait deux personnes : c’est [they].'], ['am', '[am] ne va qu’avec [I].']], 'Tom et Ben ne sont pas à la maison.']],
      ordres: [
        ['We are at the station.', 'Nous sommes à la gare.', 'is', '[is] ne va pas avec [we].'],
        ['She is not my sister.', 'Elle n’est pas ma sœur.', 'are', '[are] ne va pas avec [she].'],
        ['Are you from London?', 'Viens-tu de Londres ?', 'Is', '[Is] ne va pas avec [you].'],
        ['Where is your brother?', 'Où est ton frère ?', 'are', 'Ton frère est tout seul : [are] ne va pas.'],
        ['They are my friends.', 'Ce sont mes amis.', 'is', '[is] ne va pas avec [they].']],
      reponses: [
        ['Where are you from?', 'I am from France.', [['I am fine, thank you.', 'Cela veut dire « Je vais bien, merci ».'], ['I am at the station.', 'Cela dit où tu es, pas d’où tu viens.']], 'D’où viens-tu ? — Je viens de France.'],
        ['How old is your sister?', 'She is six.', [['He is six.', '[He] parle d’un garçon.'], ['She is my friend.', 'Cela veut dire « C’est mon amie ».']], 'Quel âge a ta sœur ? — Elle a six ans.'],
        ['Is this your bag?', 'Yes, it is.', [['Yes, I am.', 'Cela veut dire « Oui, je le suis » : on te parle du sac.'], ['It is sunny.', 'Cela veut dire « Il y a du soleil ».']], 'Est-ce ton sac ? — Oui.'],
        ['Are you Tom?', 'No, I am Ben.', [['No, he is Ben.', '[he] parle d’un autre garçon, pas de toi.'], ['Yes, it is.', '[it] parle d’une chose. Pour toi, on dit [Yes, I am].']], 'Es-tu Tom ? — Non, je suis Ben.']],
      ecoutes: [
        ['Hello! My name is Sam. I am eleven. My sister is eight. My brother is nine.', 'Quel âge a la sœur de Sam ?', '8 ans', [['11 ans', 'C’est l’âge de Sam : [I am eleven].'], ['9 ans', 'C’est l’âge de son frère : [My brother is nine].']], '[My sister is eight.]'],
        ['The red bag is my bag. The blue bag is Tom’s bag. The green bag is Anna’s bag.', 'De quelle couleur est le sac de Tom ?', 'bleu', [['rouge', 'Le rouge est à celui qui parle : [my bag].'], ['vert', 'Le vert est à Anna : [Anna’s bag].']], '[Tom’s bag], c’est « le sac de Tom ».'],
        ['This is my friend Anna. She is not from London. She is from Dublin. Her dog is black.', 'D’où vient Anna ?', 'de Dublin', [['de Londres', 'Attention au petit mot [not] : elle ne vient pas de Londres.'], ['on ne le dit pas', 'Si ! Écoute après [She is from].']], '[She is from Dublin.]']] },

    { id: 'cafe', nom: 'le café', sujet: 'commander poliment', age: 9.2, ciel: '#ffe6cf', sol: '#d9b98f', regle: '[a] ou [an] pour une seule chose ; [some] quand il y en a plusieurs, ou quand cela ne se compte pas.',
      lecon: [['Can I have a cake, please?', 'Je peux avoir un gâteau, s’il vous plaît ?'], ['I would like an apple.', 'Je voudrais une pomme.'], ['There is some milk.', 'Il y a du lait.'], ['How much is it?', 'Combien ça coûte ?'], ['How many eggs?', 'Combien d’œufs ?'], ['I haven’t got any bread.', 'Je n’ai pas de pain.']],
      plan: [['trous', 4], ['reponses', 2], ['ordres', 3], ['ecoutes', 2]],
      trous: [
        ['I would like ___ orange, please.', 'an', [['a', '[orange] commence par le son d’une voyelle.'], ['two', '[two] veut dire « deux » : il faudrait [oranges].']], 'Je voudrais une orange, s’il vous plaît.'],
        ['Can I have ___ bread, please?', 'some', [['a', 'Le pain ne se compte pas : [a] ne va pas.'], ['an', '[an] va devant une voyelle, pour une seule chose.']], 'Je peux avoir du pain, s’il vous plaît ?'],
        ['There are ___ eggs in the box.', 'some', [['an', '[an], c’est un seul. Ici, [eggs] a un [s].'], ['a', '[a], c’est un seul. Ici, [eggs] a un [s].']], 'Il y a des œufs dans la boîte.'],
        ['How ___ is the cake? — It is two pounds.', 'much', [['many', '[How many] compte des objets. Ici, on demande un prix.'], ['old', '[How old] demande un âge.']], 'Combien coûte le gâteau ? — Deux livres.'],
        ['How ___ apples would you like? — Three, please.', 'many', [['much', '[How much] va avec un prix, ou ce qui ne se compte pas. Les pommes se comptent.'], ['old', '[How old] demande un âge.']], 'Combien de pommes voulez-vous ? — Trois, s’il vous plaît.'],
        ['I ___ like a lemon cake, please.', 'would', [['does', '[does] ne va jamais avec [I].'], ['has', '[has] veut dire « il a » ou « elle a ».']], 'Je voudrais un gâteau au citron, s’il vous plaît.'],
        ['She ___ got two cakes.', 'has', [['have', 'Avec [she], [have] devient [has].'], ['is', '[is] veut dire « est ». Pour « elle a » : [she has got].']], 'Elle a deux gâteaux.'],
        ['I ___ got any milk.', 'haven’t', [['hasn’t', '[hasn’t] va avec [he], [she] ou [it].'], ['isn’t', '[isn’t] veut dire « n’est pas ».']], 'Je n’ai pas de lait.']],
      ordres: [
        ['Can I have some bread, please?', 'Je peux avoir du pain, s’il vous plaît ?', 'a', 'Le pain ne se compte pas : [a] ne va pas.'],
        ['I would like a cup of tea.', 'Je voudrais une tasse de thé.', 'an', '[an] ne va que devant une voyelle.'],
        ['How much is the cake?', 'Combien coûte le gâteau ?', 'many', '[many] compte des objets, pas un prix.'],
        ['We have got three apples.', 'Nous avons trois pommes.', 'has', '[has] va avec [he], [she] ou [it].'],
        ['There is some milk.', 'Il y a du lait.', 'are', '[are] va avec plusieurs choses. Le lait ne se compte pas.']],
      reponses: [
        ['Hello! What would you like?', 'A lemon cake, please.', [['Yes, I like it.', 'Cela veut dire « Oui, j’aime ça ».'], ['I am at the café.', 'Cela dit où tu es. Kiko demande ce que tu veux.']], 'Bonjour ! Que voulez-vous ? — Un gâteau au citron, s’il vous plaît.'],
        ['Here is your tea.', 'Thank you very much!', [['You are welcome!', 'Cela veut dire « De rien » : on le dit après un merci.'], ['Good night!', 'Cela veut dire « Bonne nuit ».']], 'Voici votre thé. — Merci beaucoup !'],
        ['How much is it?', 'It is three pounds.', [['There are three cakes.', 'Cela répond à [How many cakes?]'], ['It is three o’clock.', 'Cela veut dire « Il est trois heures ».']], 'Combien ça coûte ? — Trois livres.'],
        ['Would you like some cheese?', 'No, thank you. I don’t like cheese.', [['Yes, I am.', 'Il faudrait [Yes, please].'], ['It is a mouse.', 'Cela veut dire « C’est une souris ».']], 'Voulez-vous du fromage ? — Non merci, je n’aime pas le fromage.']],
      ecoutes: [
        ['I would like two apples and a banana, please. I don’t like oranges.', 'Que faut-il mettre dans le sac ?', 'deux pommes et une banane', [['deux bananes et une pomme', '[two] est devant [apples] : ce sont deux pommes.'], ['deux pommes et une orange', '[I don’t like oranges] : pas d’orange !']], '[two apples and a banana]'],
        ['A cake is two pounds. A cup of tea is one pound. I would like one cake and two cups of tea, please.', 'Combien faut-il payer ?', '4 livres', [['3 livres', 'Il y a deux tasses de thé : [two cups of tea].'], ['5 livres', 'Il n’y a qu’un gâteau : [one cake].']], 'Un gâteau à 2 livres et deux thés à 1 livre : 2 + 1 + 1 = 4.'],
        ['There is some cheese and there are some eggs, but there isn’t any bread.', 'Que faut-il acheter ?', 'du pain', [['du fromage', '[There is some cheese] : il y en a déjà.'], ['des œufs', '[there are some eggs] : il y en a déjà.']], '[there isn’t any bread] : il n’y a pas de pain.']] },

    { id: 'college', nom: 'le collège', sujet: 'raconter sa journée', age: 9.6, ciel: '#d9ecd2', sol: '#c7b98a', regle: 'Avec [he], [she] ou [it], le verbe prend un [s] ; mais avec [does], le [s] est déjà dans [does].',
      lecon: [['I play tennis.', 'Je joue au tennis.'], ['He plays tennis every day.', 'Il joue au tennis tous les jours.'], ['She goes to school by bus.', 'Elle va à l’école en bus.'], ['Do you like music?', 'Aimes-tu la musique ?'], ['Does he like music?', 'Aime-t-il la musique ?'], ['She doesn’t like milk.', 'Elle n’aime pas le lait.']],
      plan: [['trous', 5], ['reponses', 2], ['ordres', 3], ['ecoutes', 1]],
      trous: [
        ['Tom ___ football every day.', 'plays', [['play', 'Tom, c’est [he] : le verbe prend un [s].'], ['playing', '[playing] a besoin de [is] devant lui.']], 'Tom joue au football tous les jours.'],
        ['My friends ___ to school by bus.', 'go', [['goes', '[goes] va avec une seule personne. [My friends], c’est [they].'], ['going', '[going] a besoin de [are] devant lui.']], 'Mes amis vont à l’école en bus.'],
        ['Anna ___ her homework at five o’clock.', 'does', [['do', 'Anna, c’est [she] : [do] devient [does].'], ['doing', '[doing] a besoin de [is] devant lui.']], 'Anna fait ses devoirs à cinq heures.'],
        ['___ you like music?', 'Do', [['Does', '[Does] va avec [he], [she] ou [it].'], ['Is', '[Is] va avec [he], [she] ou [it], et veut dire « est ».']], 'Aimes-tu la musique ?'],
        ['___ your sister play the piano?', 'Does', [['Do', 'Ta sœur, c’est [she] : [Do] devient [Does].'], ['Is', 'Avec [Is], il faudrait [playing].']], 'Ta sœur joue-t-elle du piano ?'],
        ['He ___ like fish.', 'doesn’t', [['don’t', 'Avec [he], [don’t] devient [doesn’t].'], ['hasn’t', '[hasn’t] veut dire « n’a pas ».']], 'Il n’aime pas le poisson.'],
        ['Does she ___ English?', 'speak', [['speaks', 'Le [s] est déjà dans [Does] : un seul suffit.'], ['speaking', '[speaking] irait avec [Is she].']], 'Parle-t-elle anglais ?'],
        ['Lily ___ TV in the evening.', 'watches', [['watch', 'Lily, c’est [she] : le verbe prend une terminaison.'], ['watchs', 'Après [ch], on ajoute [es], pas seulement [s].']], 'Lily regarde la télé le soir.'],
        ['We ___ breakfast at eight o’clock.', 'have', [['has', '[has] va avec [he], [she] ou [it].'], ['having', '[having] a besoin de [are] devant lui.']], 'Nous prenons le petit déjeuner à huit heures.']],
      ordres: [
        ['Does Tom play football every day?', 'Tom joue-t-il au football tous les jours ?', 'plays', 'Le [s] est déjà dans [Does].'],
        ['Do you like English?', 'Aimes-tu l’anglais ?', 'Does', '[Does] ne va pas avec [you].'],
        ['She does not like milk.', 'Elle n’aime pas le lait.', 'likes', 'Le [s] est déjà dans [does].'],
        ['My brother goes to school.', 'Mon frère va à l’école.', 'go', 'Mon frère, c’est [he] : il faut [goes].'],
        ['I get up at eight o’clock.', 'Je me lève à huit heures.', 'gets', '[gets] ne va pas avec [I].']],
      reponses: [
        ['Do you like music?', 'Yes, I do.', [['Yes, I am.', 'La question commence par [Do] : la réponse reprend [do].'], ['Yes, he does.', '[he] parle d’un autre. Kiko te parle à toi.']], 'Aimes-tu la musique ? — Oui.'],
        ['Does your brother play tennis?', 'No, he doesn’t.', [['No, I don’t.', '[I], c’est toi. Kiko parle de ton frère.'], ['No, she doesn’t.', '[she] parle d’une fille. Ton frère, c’est [he].']], 'Ton frère joue-t-il au tennis ? — Non.'],
        ['What do you do in the evening?', 'I read a book.', [['It is evening.', 'Cela veut dire « C’est le soir ».'], ['He reads a book.', '[He] parle d’un autre. Kiko te parle à toi.']], 'Que fais-tu le soir ? — Je lis un livre.'],
        ['What time does Lily get up?', 'At eight o’clock.', [['In her bedroom.', 'Cela dit où, dans sa chambre. Kiko demande l’heure.'], ['On Monday.', 'Lundi, c’est un jour. Kiko demande l’heure.']], 'À quelle heure Lily se lève-t-elle ? — À huit heures.']],
      ecoutes: [
        ['Tom gets up at eight. Then he goes to school by bike. His sister goes to school by bus.', 'Comment Tom va-t-il à l’école ?', 'à vélo', [['en bus', 'C’est sa sœur qui prend le bus : [His sister].'], ['à pied', 'Personne ne marche ici. Écoute après [by].']], '[he goes to school by bike]'],
        ['On Monday, Lily plays tennis. On Tuesday, she goes to the library. On Wednesday, she plays tennis again.', 'Combien de fois Lily joue-t-elle au tennis ?', 'deux fois', [['une fois', '[again] veut dire « encore » : elle rejoue mercredi.'], ['trois fois', 'Mardi, elle va à la bibliothèque : [the library].']], 'Lundi et mercredi : [Monday] et [Wednesday].'],
        ['My cat doesn’t like milk. He doesn’t like bread. But he likes fish!', 'Que faut-il donner au chat ?', 'du poisson', [['du lait', '[He doesn’t like] : il n’aime pas le lait.'], ['du pain', '[He doesn’t like bread] : il n’aime pas le pain.']], '[he likes fish]']] },

    { id: 'biblio', nom: 'la bibliothèque', sujet: 'poser des questions', age: 10, ciel: '#e3def7', sol: '#b9a58c', regle: 'La réponse te dit le mot à choisir : un lieu, [Where] ; un moment, [When] ; une raison, [Why].',
      lecon: [['Who is it?', 'Qui est-ce ?'], ['What is it?', 'Qu’est-ce que c’est ?'], ['Where is it?', 'Où est-ce ?'], ['When is it?', 'Quand est-ce ?'], ['Why?', 'Pourquoi ?'], ['Because it is late.', 'Parce qu’il est tard.'], ['How?', 'Comment ?'], ['Whose book is it?', 'À qui est ce livre ?']],
      plan: [['trous', 4], ['questions', 3], ['ordres', 3], ['ecoutes', 1]],
      trous: [
        ['___ is my book? — It is on the table.', 'Where', [['When', '[When] demande un moment. Ici, la réponse est un lieu.'], ['Who', '[Who] demande une personne. Ici, la réponse est un lieu.']], 'Où est mon livre ? — Il est sur la table.'],
        ['___ is that boy? — He is my brother.', 'Who', [['Where', '[Where] demande un lieu. Ici, la réponse est une personne.'], ['When', '[When] demande un moment.']], 'Qui est ce garçon ? — C’est mon frère.'],
        ['___ is your birthday? — It is in June.', 'When', [['Where', '[Where] demande un lieu. [June], juin, est un mois.'], ['Who', '[Who] demande une personne.']], 'Quand est ton anniversaire ? — En juin.'],
        ['___ are you happy? — Because it is my birthday.', 'Why', [['Where', '[Where] demande un lieu. [Because] donne une raison.'], ['Who', '[Who] demande une personne. [Because] donne une raison.']], 'Pourquoi es-tu content ? — Parce que c’est mon anniversaire.'],
        ['___ do you go to school? — By bus.', 'How', [['Why', '[Why] demande une raison : on répondrait [Because].'], ['When', '[When] demande un moment.']], 'Comment vas-tu à l’école ? — En bus.'],
        ['___ is in the box? — A hat.', 'What', [['Who', '[Who] demande une personne. Un chapeau est une chose.'], ['Where', '[Where] demande un lieu.']], 'Qu’y a-t-il dans la boîte ? — Un chapeau.'],
        ['___ book is this? — It is Anna’s book.', 'Whose', [['Who', '[Who] veut dire « qui ». On cherche « à qui ».'], ['Why', '[Why] demande une raison.']], 'À qui est ce livre ? — C’est le livre d’Anna.'],
        ['How ___ books have you got? — Twenty.', 'many', [['much', 'Les livres se comptent un par un : [many].'], ['old', '[How old] demande un âge.']], 'Combien de livres as-tu ? — Vingt.']],
      questions: [
        ['It is under the chair.', 'Where is my hat?', [['When is the party?', '[When] demande un moment.'], ['Who is that girl?', '[Who] demande une personne.']], 'Il est sous la chaise.'],
        ['Because I am tired.', 'Why are you in bed?', [['Where is your bed?', '[Where] demande un lieu. [Because] donne une raison.'], ['When do you go to bed?', '[When] demande un moment. [Because] donne une raison.']], 'Parce que je suis fatigué.'],
        ['At half past eight.', 'When does school start?', [['Where is the school?', '[Where] demande un lieu. Ici, c’est une heure.'], ['Who is at school?', '[Who] demande une personne. Ici, c’est une heure.']], 'À huit heures et demie.'],
        ['She is my teacher.', 'Who is that woman?', [['Where is your teacher?', '[Where] demande un lieu.'], ['How old is your teacher?', '[How old] demande un âge.']], 'C’est ma professeure.'],
        ['He is fine, thank you.', 'How is your brother?', [['Who is your brother?', '[Who] demande qui c’est.'], ['How old is your brother?', '[How old] demande son âge.']], 'Il va bien, merci.']],
      ordres: [
        ['Where do you live?', 'Où habites-tu ?', 'does', '[does] ne va pas avec [you].'],
        ['Why is Lily sad?', 'Pourquoi Lily est-elle triste ?', 'are', 'Lily est toute seule : il faut [is].'],
        ['What time is it?', 'Quelle heure est-il ?', 'he', 'Pour l’heure, on dit [it], jamais [he].'],
        ['When is your birthday?', 'Quand est ton anniversaire ?', 'are', 'Un seul anniversaire : il faut [is].'],
        ['How many books have you got?', 'Combien de livres as-tu ?', 'much', 'Les livres se comptent : [many].']],
      ecoutes: [
        ['Where is the red book? It is not on the table. It is not under the chair. It is in Anna’s bag.', 'Où est le livre rouge ?', 'dans le sac d’Anna', [['sur la table', '[It is not on the table] : pas là.'], ['sous la chaise', '[It is not under the chair] : pas là.']], '[It is in Anna’s bag.]'],
        ['The library opens at nine o’clock. It closes at five o’clock. But on Saturday, it closes at twelve o’clock.', 'À quelle heure ferme-t-elle le samedi ?', 'à midi', [['à cinq heures', 'C’est l’heure des autres jours. Écoute après [But].'], ['à neuf heures', 'C’est l’heure où elle ouvre : [opens].']], '[on Saturday, it closes at twelve]'],
        ['Tom is at the library, but he is not reading. He is looking for his sister, because it is late.', 'Pourquoi Tom est-il à la bibliothèque ?', 'pour chercher sa sœur', [['pour lire un livre', '[he is not reading] : il ne lit pas.'], ['parce qu’il pleut', 'On ne parle pas de la pluie. [late] veut dire « tard ».']], '[He is looking for his sister.]']] },

    { id: 'musee', nom: 'le musée', sujet: 'décrire une image', age: 10.5, ciel: '#f6e4ef', sol: '#cbbfae', regle: 'Pour ce qui se passe en ce moment : [is] ou [are], puis le verbe en [ing].',
      lecon: [['in the box', 'dans la boîte'], ['on the table', 'sur la table'], ['under the table', 'sous la table'], ['behind the box', 'derrière la boîte'], ['next to the box', 'à côté de la boîte'], ['between the boxes', 'entre les boîtes'], ['The cat is sleeping.', 'Le chat est en train de dormir.']],
      plan: [['scenes', 4], ['trous', 3], ['rangs', 2], ['ordres', 2], ['ecoutes', 1]],
      trous: [
        ['Look! The cat is ___.', 'sleeping', [['sleeps', 'Après [is], le verbe finit par [ing].'], ['sleep', 'Après [is], le verbe finit par [ing].']], 'Regarde ! Le chat est en train de dormir.'],
        ['In this picture, two girls ___ dancing.', 'are', [['is', '[two girls], c’est [they] : il faut [are].'], ['do', '[do] ne va pas avec un verbe en [ing].']], 'Sur cette image, deux filles dansent.'],
        ['The king is ___ a red hat.', 'wearing', [['wears', 'Après [is], le verbe finit par [ing].'], ['wear', 'Après [is], le verbe finit par [ing].']], 'Le roi porte un chapeau rouge.'],
        ['There are two trees, and a house ___ the trees.', 'between', [['in', '[in] veut dire « dans ».'], ['on', '[on] veut dire « sur ».']], 'Il y a deux arbres, et une maison entre les arbres.'],
        ['I can’t see the dog: it is ___ the door!', 'behind', [['next', 'Il faudrait [next to] : « à côté de ».'], ['on', '[on] veut dire « sur ». Il serait bien visible !']], 'Je ne vois pas le chien : il est derrière la porte !'],
        ['What ___ the man doing? — He is reading.', 'is', [['are', '[the man], c’est [he] : il faut [is].'], ['does', 'Avec [doing], il faut [is].']], 'Que fait l’homme ? — Il lit.']],
      ordres: [
        ['The dog is behind the door.', 'Le chien est derrière la porte.', 'in', '[in] veut dire « dans ».'],
        ['The boy is sitting on a horse.', 'Le garçon est assis sur un cheval.', 'under', '[under] veut dire « sous ».'],
        ['There are two birds in the picture.', 'Il y a deux oiseaux sur l’image.', 'on', 'En anglais, on est « dans » l’image : [in the picture].'],
        ['She is not looking at the lion.', 'Elle ne regarde pas le lion.', 'looks', 'Après [is not], le verbe finit par [ing].'],
        ['What is the queen doing?', 'Que fait la reine ?', 'are', 'La reine est toute seule : il faut [is].']],
      ecoutes: [
        ['In this picture, a girl is sitting under a tree. She is reading a book. A cat is sleeping next to her.', 'Que fait la fille ?', 'elle lit sous un arbre', [['elle dort sous un arbre', 'C’est le chat qui dort : [A cat is sleeping].'], ['elle lit dans un arbre', '[under a tree] veut dire « sous un arbre ».']], '[a girl is sitting under a tree]'],
        ['Go into the museum. The dinosaurs are not on the left. They are on the right, next to the big door.', 'Où sont les dinosaures ?', 'à droite, à côté de la porte', [['à gauche, à côté de la porte', '[not on the left] : pas à gauche.'], ['à droite, derrière la porte', '[next to] veut dire « à côté de ».']], '[on the right, next to the big door]'],
        ['There are three people in the picture. The king is eating, the queen is dancing and the little boy is crying.', 'Qui danse ?', 'la reine', [['le roi', '[The king is eating] : le roi mange.'], ['le petit garçon', '[crying] veut dire « pleurer ».']], '[the queen is dancing]']] },

    { id: 'stade', nom: 'le stade', sujet: 'comparer, dire ce qu’on sait faire', age: 11, ciel: '#cdeaff', sol: '#8fce7a', regle: 'Pour comparer deux choses : [er] et [than] ; pour la première de toutes : [the], et le mot en [est].',
      lecon: [['I can swim.', 'Je sais nager.'], ['She can’t ski.', 'Elle ne sait pas skier.'], ['Tom is taller than Ben.', 'Tom est plus grand que Ben.'], ['Lily is the fastest.', 'Lily est la plus rapide.'], ['This game is better.', 'Ce jeu est meilleur.'], ['It is more difficult.', 'C’est plus difficile.']],
      plan: [['trous', 5], ['reponses', 2], ['ordres', 2], ['ecoutes', 3]],
      trous: [
        ['Fish can ___, but they can’t walk.', 'swim', [['swims', 'Après [can], le verbe ne change jamais.'], ['swimming', 'Après [can], pas de [ing].']], 'Les poissons savent nager, mais ils ne savent pas marcher.'],
        ['Penguins are birds, but they ___ fly.', 'can’t', [['can', 'Après [but], « mais », c’est le contraire : ils ne volent pas.'], ['aren’t', '[aren’t] veut dire « ne sont pas ».']], 'Les manchots sont des oiseaux, mais ils ne savent pas voler.'],
        ['A horse is ___ than a dog.', 'bigger', [['big', 'Devant [than], on compare : il faut la fin [er].'], ['biggest', '[biggest] veut dire « le plus grand de tous ».']], 'Un cheval est plus grand qu’un chien.'],
        ['Ben runs in 15 seconds, Tom in 18 seconds. Ben is ___ than Tom.', 'faster', [['slower', 'Ben met moins de temps : il n’est pas plus lent.'], ['fast', 'Devant [than], on compare : il faut la fin [er].']], 'Ben court en 15 secondes, Tom en 18. Ben est plus rapide que Tom.'],
        ['The elephant is the ___ of all.', 'biggest', [['bigger', '[bigger] va avec [than], pour comparer deux animaux.'], ['big', '[of all], « de tous » : il faut la fin [est].']], 'L’éléphant est le plus grand de tous.'],
        ['This book is ___ interesting than that book.', 'more', [['most', '[most] veut dire « le plus ». Ici, on compare avec [than].'], ['many', '[many] veut dire « beaucoup de ».']], 'Ce livre-ci est plus intéressant que ce livre-là.'],
        ['I have got 10 points, you have got 8 points. My score is ___.', 'better', [['worse', '[worse] veut dire « moins bon ». 10, c’est plus que 8.'], ['gooder', '[good] est irrégulier : il devient [better].']], 'J’ai 10 points, tu en as 8. Mon score est meilleur.'],
        ['___ your brother ride a bike? — Yes, he can.', 'Can', [['Does', 'La réponse reprend le mot de la question : [he can].'], ['Is', 'La réponse reprend le mot de la question : [he can].']], 'Ton frère sait-il faire du vélo ? — Oui.']],
      ordres: [
        ['Can your brother ride a bike?', 'Ton frère sait-il faire du vélo ?', 'rides', 'Après [Can], le verbe ne prend pas de [s].'],
        ['I can swim but I can’t ski.', 'Je sais nager mais je ne sais pas skier.', 'swimming', 'Après [can], pas de [ing].'],
        ['Tennis is more difficult than football.', 'Le tennis est plus difficile que le football.', 'most', '[most] veut dire « le plus ».'],
        ['Anna is the tallest girl.', 'Anna est la fille la plus grande.', 'taller', '[taller] va avec [than].'],
        ['My dog is faster than your cat.', 'Mon chien est plus rapide que ton chat.', 'fastest', '[fastest] veut dire « le plus rapide de tous ».']],
      reponses: [
        ['Can you ride a horse?', 'No, I can’t.', [['No, I’m not.', 'La question commence par [Can] : la réponse reprend [can’t].'], ['No, he can’t.', '[he] parle d’un autre. Kiko te parle à toi.']], 'Sais-tu monter à cheval ? — Non.'],
        ['Who is taller, you or your sister?', 'I am taller than my sister.', [['My sister is ten.', 'Cela dit son âge, pas sa taille.'], ['Yes, I am.', 'Avec « qui », on ne répond pas « oui ».']], 'Qui est plus grand, toi ou ta sœur ? — Je suis plus grand que ma sœur.'],
        ['What is your favourite sport?', 'I like tennis best.', [['Yes, I like it.', 'Avec « quel », on ne répond pas « oui ».'], ['My favourite animal is the lion.', '[animal] : Kiko te demande un sport.']], 'Quel est ton sport préféré ? — C’est le tennis.'],
        ['Is tennis easier than football?', 'No, it is more difficult.', [['No, it is easier.', '[easier] veut dire « plus facile » : cela va avec « oui ».'], ['Yes, it is a ball.', 'Cela veut dire « Oui, c’est une balle ».']], 'Le tennis est-il plus facile que le football ? — Non, il est plus difficile.']],
      ecoutes: [
        ['Tom is taller than Ben. Ben is taller than Lily.', 'Qui est le plus petit des trois ?', 'Lily', [['Ben', 'Ben est plus grand que Lily.'], ['Tom', 'Tom est plus grand que Ben : c’est le plus grand.']], 'Du plus grand au plus petit : Tom, Ben, Lily.'],
        ['Ben is faster than Anna, but Lily is faster than Ben.', 'Qui gagne la course ?', 'Lily', [['Ben', '[Lily is faster than Ben] : Lily va plus vite que lui.'], ['Anna', '[Ben is faster than Anna] : Ben va plus vite qu’elle.']], 'De la plus rapide à la moins rapide : Lily, Ben, Anna.'],
        ['Anna is older than Sam. Tom is younger than Sam.', 'Qui est le plus âgé des trois ?', 'Anna', [['Sam', '[Anna is older than Sam] : Anna est plus âgée que lui.'], ['Tom', '[younger] veut dire « plus jeune ».']], 'De la plus âgée au plus jeune : Anna, Sam, Tom.'],
        ['Sam can swim and ski. Anna can ski, but she can’t swim. Ben can swim, but he can’t ski.', 'Qui sait nager et skier ?', 'Sam', [['Anna', '[she can’t swim] : Anna ne sait pas nager.'], ['Ben', '[he can’t ski] : Ben ne sait pas skier.']], '[Sam can swim and ski.]']] },

    { id: 'port', nom: 'le port', sujet: 'l’heure et les grands nombres', age: 11.5, ciel: '#c6ecf5', sol: '#e3d3a4', regle: 'Avant la demie, on compte depuis l’heure passée, avec [past] ; après, on va vers l’heure suivante, avec [to].',
      lecon: [['It is three o’clock.', 'Il est trois heures.'], ['It is quarter past three.', 'Il est trois heures et quart.'], ['It is half past three.', 'Il est trois heures et demie.'], ['It is quarter to four.', 'Il est quatre heures moins le quart.'], ['thirteen, thirty', 'treize, trente'], ['forty-two', 'quarante-deux'], ['one hundred', 'cent']],
      plan: [['horloges', 4], ['nombres', 3], ['trous', 2], ['ordres', 1], ['ecoutes', 2]],
      trous: [
        ['4:30 — It is half ___ four.', 'past', [['to', '[to] sert après la demie, pour l’heure qui vient.'], ['at', '[at] veut dire « à ». Quatre heures sont passées : [past].']], 'Il est quatre heures et demie.'],
        ['4:45 — It is quarter to ___.', 'five', [['four', 'Quatre heures sont déjà passées. [to] va vers l’heure qui vient.'], ['three', '[to] va vers l’heure qui vient, après quatre heures.']], 'Il est cinq heures moins le quart.'],
        ['4:15 — It is ___ past four.', 'quarter', [['half', '[half past] serait 4:30.'], ['fifty', '[fifty], c’est cinquante.']], 'Il est quatre heures et quart.'],
        ['Ten, twenty, thirty, ___, fifty.', 'forty', [['fourteen', '[fourteen], c’est quatorze.'], ['four', '[four], c’est quatre. On compte de dix en dix.']], 'Dix, vingt, trente, quarante, cinquante.'],
        ['There are sixty minutes in an ___.', 'hour', [['day', 'Un jour, c’est bien plus long. Et on dirait [a day].'], ['clock', '[clock], c’est l’horloge. Et on dirait [a clock].']], 'Il y a soixante minutes dans une heure.']],
      ordres: [
        ['The boat leaves at half past six.', 'Le bateau part à six heures et demie.', 'to', 'La demie se dit toujours avec [past].'],
        ['What time does the film start?', 'À quelle heure le film commence-t-il ?', 'do', '[the film], c’est [it] : il faut [does].'],
        ['It is quarter to nine.', 'Il est neuf heures moins le quart.', 'past', '[past], ce serait neuf heures et quart.'],
        ['There are forty children on the boat.', 'Il y a quarante enfants sur le bateau.', 'fourteen', '[fourteen], c’est quatorze.']],
      ecoutes: [
        ['The boat leaves at quarter past ten. Now it is ten o’clock.', 'Dans combien de temps part le bateau ?', 'dans un quart d’heure', [['dans une demi-heure', '[quarter] veut dire « quart », pas « demie ».'], ['il est déjà parti', '[quarter past ten], c’est après dix heures.']], 'De 10 h à 10 h 15, il y a un quart d’heure.'],
        ['The film starts at half past two. It is one hour long.', 'À quelle heure finit le film ?', 'à 3 h 30', [['à 2 h 30', 'C’est l’heure où il commence : [starts].'], ['à 1 h 30', 'Le film dure une heure : il faut avancer.']], '2 h 30 et une heure de plus : 3 h 30.'],
        ['It is quarter to eight. School starts at eight o’clock, and Tom needs thirty minutes to get there.', 'Tom arrivera-t-il à l’heure ?', 'non, il sera en retard', [['oui, juste à l’heure', 'Il reste 15 minutes, et il lui en faut 30.'], ['oui, en avance', '[quarter to eight] : il ne reste que 15 minutes.']], '7 h 45 et 30 minutes : 8 h 15.'],
        ['There are fifty children on the boat. Twenty children get off. Then ten children get on.', 'Combien d’enfants y a-t-il sur le bateau ?', '40', [['30', '[get on] veut dire « monter » : dix enfants reviennent.'], ['20', 'Vingt descendent, mais dix montent : [get on].']], '50 − 20 + 10 = 40.']] },

    { id: 'chateau', nom: 'le château', sujet: 'raconter au passé', age: 12, ciel: '#d5d3f3', sol: '#a9c98a', regle: 'Au passé, beaucoup de verbes finissent par [ed] ; d’autres changent tout entiers, comme [go], [went]. Avec [did], le verbe redevient simple.',
      lecon: [['I was at the castle.', 'J’étais au château.'], ['They were tired.', 'Ils étaient fatigués.'], ['She played football.', 'Elle a joué au football.'], ['He went to London.', 'Il est allé à Londres.'], ['I saw a dragon.', 'J’ai vu un dragon.'], ['Did you see it?', 'L’as-tu vu ?'], ['I didn’t see it.', 'Je ne l’ai pas vu.']],
      plan: [['trous', 5], ['reponses', 2], ['ordres', 3], ['ecoutes', 2]],
      trous: [
        ['Yesterday, I ___ at the castle.', 'was', [['were', '[were] va avec [you], [we] ou [they].'], ['am', '[am], c’est maintenant. [Yesterday] veut dire « hier ».']], 'Hier, j’étais au château.'],
        ['Last night, the knights ___ very tired.', 'were', [['was', '[knights] a un [s] : ils sont plusieurs.'], ['are', '[are], c’est maintenant. [Last night] : hier soir.']], 'Hier soir, les chevaliers étaient très fatigués.'],
        ['Last week, we ___ football.', 'played', [['play', '[Last week], la semaine dernière : c’est fini, il faut [ed].'], ['playing', '[playing] a besoin d’un mot devant lui : [we were playing].']], 'La semaine dernière, nous avons joué au football.'],
        ['The princess ___ a dragon yesterday.', 'saw', [['sees', '[sees], c’est maintenant. [yesterday] veut dire « hier ».'], ['seed', '[see] est irrégulier, et [seed] est une graine !']], 'La princesse a vu un dragon hier.'],
        ['Did you ___ the king?', 'see', [['saw', 'Le passé est déjà dans [Did] : le verbe reste simple.'], ['sees', 'Après [Did], le verbe ne prend pas de [s].']], 'As-tu vu le roi ?'],
        ['We ___ to the castle last Monday.', 'went', [['goed', '[go] est irrégulier : pas de [ed].'], ['go', '[last Monday], lundi dernier : c’est du passé.']], 'Nous sommes allés au château lundi dernier.'],
        ['I ___ see the dragon. It was too dark.', 'didn’t', [['wasn’t', '[wasn’t] veut dire « n’étais pas ».'], ['don’t', '[It was too dark] : l’histoire est au passé.']], 'Je n’ai pas vu le dragon. Il faisait trop sombre.'],
        ['Once upon a time, there ___ a king.', 'was', [['were', 'Un seul roi : il faut [was].'], ['is', '[Once upon a time] : « il était une fois », c’est du passé.']], 'Il était une fois un roi.'],
        ['He ___ a big cake yesterday.', 'had', [['has', '[has], c’est maintenant. [yesterday] veut dire « hier ».'], ['haved', '[have] est irrégulier : pas de [ed].']], 'Il a eu un gros gâteau hier.']],
      ordres: [
        ['Did you see the dragon?', 'As-tu vu le dragon ?', 'saw', 'Le passé est déjà dans [Did].'],
        ['The king lived in a castle.', 'Le roi vivait dans un château.', 'on', '[on] veut dire « sur ».'],
        ['She did not go to school yesterday.', 'Elle n’est pas allée à l’école hier.', 'went', 'Le passé est déjà dans [did].'],
        ['There was a ghost in the tower.', 'Il y avait un fantôme dans la tour.', 'were', 'Un seul fantôme : il faut [was].'],
        ['Where were you yesterday?', 'Où étais-tu hier ?', 'was', '[was] ne va pas avec [you].']],
      reponses: [
        ['What did you do yesterday?', 'I visited a castle.', [['I visit castles every day.', 'C’est une habitude. Kiko demande hier : il faut [ed].'], ['I am visiting a castle.', 'C’est en ce moment. Kiko demande hier.']], 'Qu’as-tu fait hier ? — J’ai visité un château.'],
        ['Did you like the castle?', 'Yes, I did.', [['Yes, I do.', '[Yes, I do] répond à [Do you].'], ['Yes, I was.', '[Yes, I was] répond à [Were you].']], 'As-tu aimé le château ? — Oui.'],
        ['Where was the cat?', 'It was in the kitchen.', [['It was hungry.', 'Cela veut dire « Il avait faim ». Kiko demande où.'], ['It is black.', 'Cela dit sa couleur. Kiko demande où.']], 'Où était le chat ? — Il était dans la cuisine.'],
        ['Why were you late?', 'Because I missed the bus.', [['At nine o’clock.', 'C’est une heure. Kiko demande une raison.'], ['Because I am ten.', 'Avoir dix ans n’explique pas un retard.']], 'Pourquoi étais-tu en retard ? — Parce que j’ai raté le bus.']],
      ecoutes: [
        ['Once upon a time, a king had three horses: a white horse, a black horse and a brown horse. One night, the white horse ran away.', 'Combien de chevaux reste-t-il au roi ?', 'deux', [['trois', '[ran away] veut dire « s’est enfui » : il en manque un.'], ['un', 'Un seul s’est enfui : le blanc.']], '3 − 1 = 2 : le noir et le brun.'],
        ['First, Lily went to the museum. Then she had lunch. After lunch, she saw her grandmother.', 'Qu’a fait Lily en dernier ?', 'elle a vu sa grand-mère', [['elle a déjeuné', '[After lunch] : elle a fait autre chose après.'], ['elle est allée au musée', '[First] veut dire « d’abord ».']], '[After lunch, she saw her grandmother.]'],
        ['Yesterday it was rainy, so Ben didn’t play tennis. He stayed at home and he played chess.', 'Pourquoi Ben n’a-t-il pas joué au tennis ?', 'parce qu’il pleuvait', [['parce qu’il était fatigué', 'On ne dit pas [tired]. Écoute le début.'], ['parce qu’il jouait aux échecs', 'Il a joué aux échecs à cause de la pluie : écoute avant [so].']], '[it was rainy, so] : « il pleuvait, alors ».'],
        ['The knight did not kill the dragon. The dragon was not dangerous: it was hungry! The knight gave it some cakes.', 'Qu’a fait le chevalier ?', 'il a nourri le dragon', [['il a tué le dragon', '[did not kill] : il ne l’a pas tué.'], ['il s’est enfui', 'Il est resté : [gave it some cakes], il lui a donné des gâteaux.']], '[The knight gave it some cakes.]']] }
  ];
  var LISTES = ['trous', 'ordres', 'reponses', 'questions', 'ecoutes'];

  // ----- les nombres jusqu'à cent, et l'heure -----
  var UN = 'one two three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen sixteen seventeen eighteen nineteen'.split(' '), DIX = 'twenty thirty forty fifty sixty seventy eighty ninety'.split(' ');
  var FR = 'une deux trois quatre cinq six sept huit neuf dix onze douze'.split(' ');
  function enNombre(n) { return n === 100 ? 'one hundred' : n < 20 ? UN[n - 1] : DIX[Math.floor(n / 10) - 2] + (n % 10 ? '-' + UN[n % 10 - 1] : ''); }
  function suivante(h) { return h % 12 + 1; }
  function enHeure(h, m) { return m === 0 ? UN[h - 1] + ' o’clock' : m === 15 ? 'quarter past ' + UN[h - 1] : m === 30 ? 'half past ' + UN[h - 1] : 'quarter to ' + UN[suivante(h) - 1]; }
  function frHeure(h, m) { var x = m === 45 ? suivante(h) : h; return FR[x - 1] + (x === 1 ? ' heure' : ' heures') + (m === 15 ? ' et quart' : m === 30 ? ' et demie' : m === 45 ? ' moins le quart' : ''); }

  // une heure, et trois autres qu'on confond avec elle : [h, m, pourquoi]
  function horloge(h, m) {
    var avant = (h + 10) % 12 + 1, apres = suivante(h);
    return m === 0 ? [[apres, 0], [h, 30], [avant, 30]] : m === 15 ? [[avant, 45], [h, 30], [apres, 15]] : m === 30 ? [[avant, 30], [apres, 30], [h, 15]] : [[h, 15], [apres, 45], [apres, 15]];
  }
  // un nombre, et deux autres qu'on confond avec lui : treize et trente, 42 et 24
  function voisins(n) {
    var d = Math.floor(n / 10), u = n % 10;
    if (d === 1) return [u * 10, u === 9 ? 18 : n + 1];
    if (!u) return [10 + d, d === 9 ? 80 : n + 10];
    return [u * 10 + d, u === 9 ? n - 1 : n + 1];
  }
  // les nombres à écouter : 13 à 19, 30 à 90, puis ceux dont on peut échanger les chiffres
  var NOMBRES = []; (function () { var n; for (n = 13; n < 20; n++) NOMBRES.push(n, (n - 10) * 10); for (n = 21; n < 99; n++) if (n % 10 > 1 && n % 10 !== Math.floor(n / 10)) NOMBRES.push(n); })();

  // ----- les scènes du musée : un animal et un endroit -----
  var BETES = { cat: ['cat', 'le chat', 83], dog: ['dog', 'le chien', 81], mouse: ['mouse', 'la souris', 84], rabbit: ['rabbit', 'le lapin', 86] };
  var OU = { dans: ['in the box', 'dans la boîte'], sur: ['on the table', 'sur la table'], sous: ['under the table', 'sous la table'], derriere: ['behind the box', 'derrière la boîte'], cote: ['next to the box', 'à côté de la boîte'], entre: ['between the boxes', 'entre les boîtes'] };
  // les trois images qui trompent : deux autres endroits, et le bon endroit avec un autre animal. « Entre » et « à côté » ne se croisent jamais : les deux seraient vrais.
  var PROCHES = { dans: ['derriere', 'cote'], sur: ['sous', 'dans'], sous: ['sur', 'derriere'], derriere: ['dans', 'cote'], cote: ['derriere', 'dans'], entre: ['derriere', 'dans'] };
  function scenes(bete, ou, autre) { return [[bete, ou], [bete, PROCHES[ou][0]], [bete, PROCHES[ou][1]], [autre, ou]]; }

  // ----- les dessins : mêmes traits que mots.js -----
  var K = '#3a2f52', NS = ' stroke="none"';
  function c(x, y, r, f, a) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + f + '"' + (a || '') + '/>'; }
  function p(d, f, a) { return '<path d="' + d + '" fill="' + (f || 'none') + '"' + (a || '') + '/>'; }
  function r(x, y, w, h, rx, f, a) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + rx + '" fill="' + f + '"' + (a || '') + '/>'; }
  function svg(d) { return '<svg class="img" viewBox="0 0 100 100" aria-hidden="true"><g stroke="' + K + '" stroke-width="2.500" stroke-linejoin="round" stroke-linecap="round">' + d + '</g></svg>'; }
  function dessinHorloge(h, m) {
    var s = c(50, 50, 44, '#fffdf6') + c(50, 50, 44, 'none', ' stroke-width="5"'), i, a, H = (h % 12 + m / 60) * Math.PI / 6, T = m * Math.PI / 30;
    for (i = 1; i <= 12; i++) { a = i * Math.PI / 6; s += '<text x="' + (50 + 34 * Math.sin(a)).toFixed(1) + '" y="' + (50 - 34 * Math.cos(a) + 4.2).toFixed(1) + '" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="700" font-size="12" fill="' + K + '" stroke="none">' + i + '</text>'; }
    return svg(s + '<path d="M50 50L' + (50 + 18 * Math.sin(H)).toFixed(1) + ' ' + (50 - 18 * Math.cos(H)).toFixed(1) + '" stroke="#e8423c" stroke-width="6.500"/><path d="M50 50L' + (50 + 28 * Math.sin(T)).toFixed(1) + ' ' + (50 - 28 * Math.cos(T)).toFixed(1) + '" stroke="#2b3a8c" stroke-width="3.600"/>' + c(50, 50, 3.4, K, NS));
  }
  function boite(x, y, l, h, ouverte) { return (ouverte ? p('M' + x + ' ' + y + 'l-7-7h8l5 7zM' + (x + l) + ' ' + y + 'l7-7h-8l-5 7z', '#e9c08a') : '') + r(x, y, l, h, 2, '#d9a866') + (ouverte ? '' : r(x + l / 2 - 4, y, 8, h, 0, '#f3dcae', ' stroke-width="1.500"')) ; }
  // image : le dessin d'un animal (mots.js) ; y : là où il pose les pattes
  function dessinScene(image, bas, ou) {
    function bete(x, y, t) { return image.replace(/^<svg class="[^"]*"/, '<svg x="' + x + '" y="' + (y - t * bas / 100).toFixed(1) + '" width="' + t + '" height="' + t + '"'); }
    var sol = p('M4 90h92', 'none', ' stroke-width="2"'), table = r(18, 46, 64, 7, 2, '#b5733c') + r(23, 53, 6, 37, 1, '#b5733c') + r(71, 53, 6, 37, 1, '#b5733c');
    return svg(sol + (ou === 'dans' ? bete(28, 74, 44) + boite(26, 58, 48, 32, true) : ou === 'sur' ? table + bete(28, 46, 44) : ou === 'sous' ? table + bete(32, 90, 36) :
      ou === 'derriere' ? bete(46, 70, 46) + boite(16, 48, 48, 42) : ou === 'cote' ? boite(6, 54, 40, 36) + bete(52, 90, 44) : boite(2, 62, 25, 28) + boite(73, 62, 25, 28) + bete(29, 90, 42)));
  }

  // ----- les huit lieux de la grande ville (case de 160 sur 130, posés sur le sol en y = 124) -----
  var L = {
    gare: r(14, 58, 92, 50, 3, '#f0c9a0') + p('M8 60L60 30l52 30z', '#7a5fb0') + c(60, 48, 9, '#fff') + p('M60 48v-5M60 48l4 2', 'none', ' stroke-width="2"') + p('M24 108V86a9 9 0 0 1 18 0v22zM51 108V86a9 9 0 0 1 18 0v22zM78 108V86a9 9 0 0 1 18 0v22z', '#8ec5ff') +
      r(84, 84, 66, 32, 8, '#e8423c') + r(92, 90, 14, 11, 2, '#dff1ff') + r(111, 90, 14, 11, 2, '#dff1ff') + r(130, 90, 14, 11, 2, '#dff1ff') + c(98, 118, 6, '#5a5468') + c(117, 118, 6, '#5a5468') + c(136, 118, 6, '#5a5468') + p('M6 124h148', 'none', ' stroke-width="4"'),
    cafe: r(24, 40, 112, 84, 4, '#fff3d6') + r(24, 40, 112, 18, 4, '#7a4a2a') + '<text x="80" y="54" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="15" fill="#fff" stroke="none" letter-spacing="3">CAFÉ</text>' +
      p('M18 78L28 60H132L142 78q-7.800 8-15.500 0q-7.800 8-15.500 0q-7.800 8-15.500 0q-7.800 8-15.500 0q-7.800 8-15.500 0q-7.800 8-15.500 0q-7.800 8-15.500 0q-7.800 8-15.500 0z', '#2f9e6e') + r(34, 88, 44, 24, 3, '#8ec5ff') + r(94, 86, 26, 38, 3, '#7a4a2a') + c(114, 106, 2, '#ffd23f', NS) +
      p('M44 40V28H70V32a7 7 0 0 1 0 8z', '#fff') + p('M52 22q-3-4 0-8M61 22q-3-4 0-8', 'none', ' stroke-width="2"'),
    college: r(12, 62, 136, 62, 3, '#d98a5f') + r(56, 40, 48, 84, 3, '#e9a27a') + p('M50 42L80 20l30 22z', '#4a5cc0') + c(80, 54, 8, '#fff') + p('M80 54v-5M80 54l4 2', 'none', ' stroke-width="2"') + p('M70 124V94h20v30zM80 94v30', '#4a5cc0') + r(20, 72, 14, 16, 2, '#dff1ff') + r(38, 72, 14, 16, 2, '#dff1ff') + r(108, 72, 14, 16, 2, '#dff1ff') + r(126, 72, 14, 16, 2, '#dff1ff') +
      r(20, 98, 14, 16, 2, '#dff1ff') + r(38, 98, 14, 16, 2, '#dff1ff') + r(108, 98, 14, 16, 2, '#dff1ff') + r(126, 98, 14, 16, 2, '#dff1ff') + r(68, 70, 24, 14, 2, '#dff1ff'),
    biblio: r(20, 50, 120, 74, 3, '#e9dcc3') + r(14, 42, 132, 12, 3, '#8a5a3c') + r(32, 62, 40, 50, 2, '#6b4428') + r(88, 62, 40, 50, 2, '#6b4428') + p('M32 87h40M88 87h40', 'none', ' stroke-width="2"') +
      ['#e8423c', '#ffd23f', '#3f8fe0', '#4fb04a', '#8a4fd0'].map(function (f, i) { return r(35 + i * 7, 67, 6, 20, 1, f, ' stroke-width="1.500"') + r(35 + i * 7, 92, 6, 20, 1, f, ' stroke-width="1.500"') + r(91 + i * 7, 67, 6, 20, 1, f, ' stroke-width="1.500"') + r(91 + i * 7, 92, 6, 20, 1, f, ' stroke-width="1.500"'); }).join('') + p('M80 38C70 28 54 28 48 32V12C54 8 70 8 80 18C90 8 106 8 112 12V32C106 28 90 28 80 38zM80 18v20', '#fff'),
    musee: r(18, 106, 124, 9, 1, '#d8d2e0') + r(10, 115, 140, 9, 1, '#c6bed2') + r(24, 58, 112, 48, 0, '#8f86a3') + [28, 52, 96, 120].map(function (x) { return r(x, 58, 12, 48, 2, '#f4f0fa'); }).join('') + r(70, 74, 20, 32, 2, '#5a3a68') + p('M14 58L80 20l66 38z', '#f4f0fa') + c(80, 44, 8, '#ffd23f'),
    stade: p('M8 70C8 44 152 44 152 70V108C152 128 8 128 8 108z', '#e6e1ef') + p('M8 70C8 96 152 96 152 70C152 44 8 44 8 70z', '#8a7fb0') + p('M26 72C26 90 134 90 134 72C134 56 26 56 26 72z', '#5fbf5a') + p('M80 60v25', 'none', ' stroke="#fff" stroke-width="2"') + p('M24 104V92M52 111V99M80 113v-12M108 111V99M136 104V92', 'none', ' stroke-width="5" stroke="#8a7fb0"') + p('M24 50V18M136 50V18', 'none') + p('M24 18h18l-5 6 5 6H24z', '#e8423c') + p('M136 18h-18l5 6-5 6h18z', '#ffd23f'),
    port: p('M4 124V110h152v14z', '#7fc3e8') + p('M104 110L110 40h22l6 70z', '#fff') + p('M106.500 84L108.500 62h25l2 22z', '#e8423c') + r(108, 26, 26, 14, 2, '#ffe27a') + p('M104 27L121 12l17 15z', '#e8423c') + p('M8 98H92L80 118H22z', '#2b3a8c') + r(28, 80, 42, 18, 2, '#fff') + c(38, 89, 3.6, '#8ec5ff') + c(49, 89, 3.6, '#8ec5ff') + c(60, 89, 3.6, '#8ec5ff') + r(44, 60, 13, 20, 1, '#e8423c') + c(54, 50, 6, '#fff', ' opacity=".8"' + NS) + c(63, 42, 8, '#fff', ' opacity=".7"' + NS),
    chateau: r(34, 66, 92, 58, 0, '#c3bccf') + p('M34 66v-9h11v9h12v-9h12v9h22v-9h12v9h12v-9h11v9', '#c3bccf') + r(16, 46, 28, 78, 0, '#d6d0e0') + r(116, 46, 28, 78, 0, '#d6d0e0') + p('M12 46L30 16l18 30zM112 46l18-30 18 30z', '#7a5fb0') + p('M30 16V4h12l-4 4 4 4H30M130 16V4h12l-4 4 4 4h-12', '#ffd23f') + p('M66 124V100a14 14 0 0 1 28 0v24z', '#6b4428') + r(26, 62, 8, 13, 4, '#4a4066') + r(126, 62, 8, 13, 4, '#4a4066') + r(76, 72, 8, 12, 4, '#4a4066')
  };
  function lieu(id) { return '<g stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round">' + L[id] + '</g>'; }

  // chaque question des listes a son nom, pour revenir plus souvent quand elle a été ratée : « gare.trous.0 »
  var IDS = {}; ESCALES.forEach(function (x) { LISTES.forEach(function (l) { (x[l] || []).forEach(function (q, i) { IDS[x.id + '.' + l + '.' + i] = q; }); }); });

  var G = { ESCALES: ESCALES, LISTES: LISTES, IDS: IDS, AGES: ESCALES.map(function (x) { return x.age; }), nb: nb, enNombre: enNombre, enHeure: enHeure, frHeure: frHeure, horloge: horloge, voisins: voisins, NOMBRES: NOMBRES,
    BETES: BETES, OU: OU, PROCHES: PROCHES, scenes: scenes, dessinHorloge: dessinHorloge, dessinScene: dessinScene, lieu: lieu };
  if (typeof module !== 'undefined' && module.exports) module.exports = G; else racine.AnglaisGrands = G;
})(typeof window !== 'undefined' ? window : this);
