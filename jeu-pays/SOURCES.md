# Drapeaux jumeaux : d'où vient chaque fait

Tickets V1 et V3, décembre 2026. **Aucune page n'a pu être ouverte en entier** : le réseau de la séance refusait ces sites (sauf Wikimedia Commons, par moments). Tout a été lu **par extraits de recherche**, sur deux sources quand il y en avait deux ; ce qui n'en a qu'une est signalé par *(une seule source)*. Un fait non trouvé n'est pas entré dans le jeu. **V3 devait relire ces pages en entier : elles sont restées hors d'atteinte** (Wikipédia, sites officiels, presse) ; la relecture entière reste à faire, sur un réseau qui les laisse passer.

## Les cartes, les tailles et les points
- Contours, rivières, voisins : [Natural Earth](https://www.naturalearthdata.com/), domaine public, comme le reste du dépôt ; préparés par `outils/terres.py`. Aucun nom ni tracé n'est donné pour une frontière contestée.
- Combien de fois un pays tient dans l'autre : calculé sur les surfaces écrites plus bas (terres seules pour les Pays-Bas). Un point sur la carte vaut 100 000 habitants ; les points sont semés au hasard dans le pays, presque aucun dans le Sahara : c’est une image du nombre, pas une carte des villes.
- Étendue de l'Indonésie (plus de 5 000 km) : mesurée sur la carte, 5 067 km.

| Pays | Habitants | Surface | Source |
|---|---|---|---|
| Pays-Bas | 18 130 208 au 1er janvier 2026 | 33 893 km² de terres | [CBS](https://www.cbs.nl/en-gb/figures/detail/85510eng) |
| Luxembourg | 690 959 au 1er janvier 2026 | 2 586 km² | [STATEC](https://statistiques.public.lu/), [Chronicle.lu](https://chronicle.lu/category/surveys-reports/61042-luxembourgs-population-reaches-690-959-fertility-rate) |
| Indonésie | 284,4 millions en 2025 | 1 904 569 km² | [BPS](https://www.bps.go.id/en/publication/2026/06/30/bdc814f38edf0a941f4f9d34), CIA World Factbook |
| Monaco | 38 857 en 2025 | 2,02 à 2,08 km² | IMSEE, [ambassade de Monaco](https://embassy-to-uk.gouv.mc/en/destination-monaco/facts-and-figures) |
| Norvège | 5 627 400 au 1er janvier 2026 | 323 802 km² | [SSB](https://www.ssb.no/en/befolkning/), CIA World Factbook |
| Islande | 394 324 au 1er janvier 2026 | 103 000 km² | [Statice](https://old.statice.is/publications/news-archive/inhabitants/population-1-january-2026/) |
| Australie | 27,6 millions au 30 juin 2025 | 7,69 millions de km² | [ABS, par population.gov.au](https://population.gov.au/) |
| Nouvelle-Zélande | 5 357 300 au 30 juin 2026 | 268 838 km² | Stats NZ |
| Tchad | 20,3 millions en 2024 | 1 284 000 km² | [ONU, World Population Prospects 2024](https://population.un.org/wpp/), CIA World Factbook |
| Roumanie | 19,07 millions en 2024 | 238 391 km² | Eurostat, INS |
| Irlande | 5 525 600 en avril 2026 | 70 273 km² | [CSO](https://www.cso.ie/) ; surface recoupée sur Natural Earth |
| Côte d'Ivoire | 31,9 millions en 2024, 32,2 retenus (croissance d'une année au plus) | 322 460 km² | [Trésor français](https://www.tresor.economie.gouv.fr/) |
| Danemark | 6 044 001 en 2026 | 42 952 km², sans le Groenland ni les Féroé | [ministère danois](https://um.dk/) |
| Suisse | 9 127 100 fin 2025 | 41 285 km² | [aboutswitzerland](https://www.aboutswitzerland.eda.admin.ch/), swissinfo |
| Colombie | 53,4 millions en 2025 | 1 141 748 km² | DANE ; surface recoupée sur Natural Earth |
| Équateur | 18 135 478 en 2024 | 256 370 km², Galápagos comprises | INEC ; surface recoupée sur Natural Earth |
| Sénégal | 18,5 millions en 2024 | 196 722 km² | ONU 2024 |
| Mali | 24,5 millions en 2024 | 1 240 192 km² | ONU 2024 |

## Les drapeaux
Dessins : [country-flags](https://github.com/hampusborgos/country-flags), repris de Wikimedia Commons, domaine public, aux teintes officielles ; préparés par `outils/drapeaux.py`, qui garde la proportion de chaque pays (Pays-Bas 2:3, Luxembourg 3:5, Indonésie 2:3, Monaco 4:5, Pologne 5:8…). Le drapeau de l'Éthiopie en 1896 est montré en simples bandes : la forme exacte portée à Adoua n'est pas établie. L'emblème roumain de 1989 et le « kanaga » de 1960 sont redessinés simplement.

## Pays-Bas et Luxembourg
- Orange, blanc, bleu des hommes de Guillaume d'Orange (1572), l'orange devient peu à peu rouge au XVIIe siècle (vers 1650) : [maison royale](https://www.royal-house.nl/topics/monarchy/flags/flag-of-the-netherlands), [Prince's Flag](https://en.wikipedia.org/wiki/Prince%27s_Flag). Décret de 1937.
- Loi luxembourgeoise de 1972, teinte précisée en 1993 : [Legilux](https://data.legilux.public.lu/file/eli-etat-leg-memorial-1993-73-fr-pdf.pdf). Trois bandes vers 1845-1848 ; lion rouge sur bandes blanches et bleues au XIIIe siècle : [Roude Léiw](https://en.wikipedia.org/wiki/Roude_L%C3%A9iw). **L'origine des couleurs luxembourgeoises n'est pas tranchée** ([Institut Delors](https://institutdelors.eu/)) : le jeu montre le blason et ne dit pas « donc ».
- Même souverain de 1815 à 1890 ; mort de Guillaume III, Wilhelmine (dix ans) aux Pays-Bas, Adolphe au Luxembourg : [Chambre des députés](https://www.chd.lu/sites/default/files/2025-06/01_cdd_panneau-nassau_fr.pdf), [Monarchy of Luxembourg](https://en.wikipedia.org/wiki/Monarchy_of_Luxembourg).
- Un quart du pays environ sous le niveau de la mer (26 %) : [Geography of the Netherlands](https://en.wikipedia.org/wiki/Geography_of_the_Netherlands), [Université du Wisconsin](https://geography.wisc.edu/cartography/projects/G370/2012SP/Spring2012KruegerSteven.pdf).
- Plus de vélos que d'habitants : [Cycling in the Netherlands](https://en.wikipedia.org/wiki/Cycling_in_the_Netherlands). Rotterdam, premier port d'Europe : [S&P Global](https://www.spglobal.com/).
- Transports gratuits depuis le 1er mars 2020 : [transports.public.lu](https://transports.public.lu/). Trois langues à l'école : [guichet.lu](https://guichet.public.lu/).
- Sigefroid, vers 963, le rocher du Bock, « Lucilinburhuc » : [Ville de Luxembourg](https://www.vdl.lu/en/node/2666), [luxembourg.public.lu](https://luxembourg.public.lu/en/visit/regions/capital). Il est comte, et ce n'est pas encore un pays.
- Amsterdam, barrage sur l'Amstel, pilotis, environ 165 canaux : [UNESCO](https://whc.unesco.org/en/urban-heritage-atlas/amsterdam/), [History of Amsterdam](https://en.wikipedia.org/wiki/History_of_Amsterdam).
- Wilhelmus, quinze strophes, acrostiche : [maison royale](https://www.royal-house.nl/topics/national-anthem/music-lyrics-and-customs), [DutchNews](https://www.dutchnews.nl/features/2017/08/decoding-the-history-and-mysteries-of-the-dutch-national-anthem/).
- Ons Heemecht, 1864 : [luxembourg.public.lu](https://luxembourg.public.lu/en/society-and-culture/political-system/national-anthem-2021.html). L'Alzette et la Sûre au début du chant *(une seule source)*.

## Indonésie et Monaco
- Monaco, 4 avril 1881, Charles III ; couleurs des Grimaldi depuis 1339 : [gouv.mc](https://en.gouv.mc/Government-Institutions/History-and-Heritage/Symbols/Monegasque-flag), [CIA](https://www.cia.gov/the-world-factbook/about/archives/2021/countries/monaco/flag).
- Surabaya, 19 septembre 1945, bande bleue arrachée à l'hôtel Yamato ; indépendance déclarée le 17 août 1945 : [Hotel Yamato incident](https://en.wikipedia.org/wiki/Hotel_Yamato_Incident), [SCMP](https://www.scmp.com/lifestyle/travel-leisure/article/3199231/). Royaume de Majapahit, rouge et blanc : [emblèmes de Majapahit](https://en.wikipedia.org/wiki/Flags_and_emblems_of_Majapahit) ; le lien avec le drapeau actuel est en partie discuté.
- Mareterra, six hectares, 3 % du pays, ouvert en décembre 2024 : [La Libre](https://www.lalibre.be/international/europe/2024/12/04/), [Dezeen](https://www.dezeen.com/2024/12/05/mareterra-monaco-land-extension/).
- Jakarta et ses banlieues, 42 millions, devant Dacca et Tokyo (2025) : [ONU, World Urbanization Prospects 2025](https://desapublications.un.org/un-desa-voice/feature/december-2025/). La ville s'enfonce : [NPR](https://www.npr.org/transcripts/nx-s1-5764823).
- Nusantara : chantier commencé en 2022, retardé, avenir discuté, capitale toujours Jakarta fin 2026 : [SCMP](https://www.scmp.com/week-asia/politics/article/3376028/), [Dezeen](https://www.dezeen.com/2025/12/12/nusantara-political-capital-construction-indonesia/). **À relire chaque année.**
- Grand Prix dans les rues ; le pays se traverse à pied en une heure environ : [Circuit de Monaco](https://en.wikipedia.org/wiki/Circuit_de_Monaco), [Wikivoyage](https://en.wikivoyage.org/wiki/Monaco). Dragon de Komodo : [National Geographic](https://www.nationalgeographic.com/travel/article/where-to-see-komodo-dragons), [PBS](https://www.pbs.org/wnet/nature/blog/komodo-dragon-fact-sheet). Volcans : [Volcanism of Indonesia](https://en.wikipedia.org/wiki/Volcanism_of_Indonesia).
- Indonesia Raya jouée au violon par Supratman en 1928 : [Indonesia Investments](https://www.indonesia-investments.com/culture/culture-columns/), [Wikipedia](https://en.wikipedia.org/wiki/Indonesia_Raya). Hymne monégasque, le drapeau rouge et blanc dans la strophe : [Université Laval](https://www.axl.cefan.ulaval.ca/europe/monaco_hymne_national.htm), [gouv.mc](https://en.gouv.mc/Government-Institutions/History-and-Heritage/Symbols/National-anthem-of-Monaco).

## Norvège et Islande
- Fredrik Meltzer, 1821, croix bleue dans le drapeau danois : [Storting](https://www.stortinget.no/en/In-English/About-the-Storting/the-norwegian-flag/), [SNL](https://snl.no/Norges_flagg). Islande : bleu et blanc, puis du rouge en 1915 ; république en 1944 : [government.is](https://www.government.is/topics/governance-and-national-symbols/icelandic-national-flag/history). La raison (« trop semblable à d'autres ») est celle que l'on donne le plus souvent.
- Dannebrog, légende de 1219, que les historiens ne croient pas : [denmark.dk](https://denmark.dk/people-and-culture/dannebrog-800-years), [Dannebrog](https://en.wikipedia.org/wiki/Dannebrog).
- La Terre s'ouvre d'environ deux centimètres par an : [USGS](https://pubs.usgs.gov/gip/dynamic/Thingvellir.html), [Thingvellir](https://www.thingvellir.is/en/education/nature/tectonic-movements/). Neuf logements sur dix chauffés par la terre : [Orkustofnun](https://orkustofnun.is/en/natural_resources/district_heating). Pas de train public : [Transport in Iceland](https://en.wikipedia.org/wiki/Transport_in_Iceland).
- Ingólfur, 874, « baie des fumées » : [visitreykjavik.is](https://visitreykjavik.is/), [Ingólfr Arnarson](https://en.wikipedia.org/wiki/Ing%C3%B3lfr_Arnarson) ; la date est celle de la tradition. Prénoms : [Icelandic name](https://en.wikipedia.org/wiki/Icelandic_name).
- 95,9 % de voitures neuves électriques en Norvège en 2025 : [Electrek](https://electrek.co/2026/01/02/norway-reaches-97-ev-sales-as-evs-now-outnumber-diesels-on-its-roads/), OFV. Opéra d'Oslo, 2008, toit où l'on marche : [Snøhetta](https://www.snohetta.com/projects/norwegian-national-opera-and-ballet), [Visit Norway](https://www.visitnorway.com/places-to-go/eastern-norway/oslo/oslo-opera-house).
- 17 mai, défilé des enfants depuis 1870 environ : [maison royale](https://www.royalcourt.no/nyhet.html?tid=78630), [Visit Norway](https://www.visitnorway.com/typically-norwegian/norways-national-day). Lofsöngur, 1874, mille ans du peuplement, difficile à chanter : [government.is](https://www.stjornarradid.is/page/f85e5e6d-c7d2-4ab8-86b1-d6556a585cb4).

## Australie et Nouvelle-Zélande
- Concours de 1901, 32 823 dessins ; drapeau néo-zélandais 1902 ; vote de 2016, 57 % gardent le drapeau : [flagspot](https://www.crwflags.com/fotw/flags/au'.html), [Bibliothèque du Congrès](https://blogs.loc.gov/law/2016/03/falqs-new-zealands-flag-referendums/).
- La Croix du Sud ne se lève jamais à Paris (elle se voit depuis La Réunion) : [Crux](https://en.wikipedia.org/wiki/Crux), [British Astronomical Association](https://britastro.org/).
- 87 % des Australiens à moins de 50 km de la côte (2019) : ABS, par [Urbanization in Australia](https://en.wikipedia.org/wiki/Urbanization_in_Australia). Kosciuszko 2 228 m, Aoraki 3 724 m. Kiwi : [Te Ara](https://teara.govt.nz/en/kiwi). Grande Barrière, 2 300 km : [UNESCO](https://whc.unesco.org/en/list/154).
- Canberra, choisie en 1908 (la dispute commence avec la fédération de 1901, préparée vers 1900) : [NCA](https://www.nca.gov.au/education/canberras-history/siting-and-naming-canberra). Wellington, capitale en 1865 : [Te Ara](https://teara.govt.nz/en/capital-city).
- Māori arrivés vers 1250 à 1300 : [Te Ara](https://teara.govt.nz/en/history/page-1), [JCU](https://www.jcu.edu.au/news/releases/2022/november/new-dates-for-mori-settlement-of-aotearoa-new-zealand). Aborigènes, au moins 50 000 ans : [Commission australienne des droits humains](https://humanrights.gov.au/).
- « Vers 1850 » : période où les deux pays sont des colonies britanniques sous la reine Victoria.
- « One and free » depuis le 1er janvier 2021. God Defend New Zealand en māori puis en anglais depuis la fin des années 1990 : [ministère de la Culture](https://www.mch.govt.nz/), [NZ History](https://nzhistory.govt.nz/node/4646).

## Tchad et Roumanie
- Tchad, 1959, du bleu à la place du vert : [thèse HAL](https://hal.univ-lorraine.fr/hal-02778524/document), [Flag of Chad](https://en.wikipedia.org/wiki/Flag_of_Chad). Roumanie : 1848, drapeau en 1867, emblème découpé en décembre 1989 : [flags of Romania](https://en.wikipedia.org/wiki/History_of_the_flags_of_Romania), [Google Arts & Culture](https://artsandculture.google.com/asset/flag-with-the-communist-insignia-cut/yAFuKPlSMhxFLQ).
- Population au sud, Sahara au nord ; arabe et français, plus de cent langues : [CIA](https://www.cia.gov/the-world-factbook/), [Université Laval](https://www.axl.cefan.ulaval.ca/afrique/tchad-lois-div.htm). Dromadaires par millions : [AGRIS](https://agris.fao.org/). Toumaï, sept millions d'années, trouvé en 2001 : [Smithsonian](https://www.si.edu/object/3d/sahelanthropus-tchadensis-cranium:9730a62f-a649-44fb-8494-aa7c9b6eb1f8), [Harvard](https://news.harvard.edu/gazette/story/2005/04/human-skull-is-7-million-years-old).
- N'Djamena, confluent du Chari et du Logone, « le lieu où l'on se repose » : [N'Djamena](https://en.wikipedia.org/wiki/N%27Djamena), [SNL](https://snl.no/Ndjamena).
- Palais du Parlement, bâtiment le plus lourd : [Guinness](https://www.guinnessworldrecords.com/world-records/heaviest-building/). Ours : estimation jusqu'à 13 000 (2025), discutée ; le jeu dit « des milliers ».
- « Soare », du latin « sol » : [Wiktionary](https://en.wiktionary.org/wiki/soare), [IE-CoR](https://iecor.clld.org/values/59-164-1). Deșteaptă-te, române : chant de 1848, hymne en 1990, interdit pendant une partie du régime communiste : [Wikipedia](https://en.wikipedia.org/wiki/De%C8%99teapt%C4%83-te,_rom%C3%A2ne!), [Lex.dk](https://lex.dk/Rum%C3%A6niens_nationalsang).
- La Tchadienne, 1960, « debout et à l'ouvrage » : [La Tchadienne](https://en.wikipedia.org/wiki/La_Tchadienne) *(une seule source)*.

## Sénégal et Mali
- Fédération du Mali indépendante le 20 juin 1960, rupture le 20 août 1960 ; kanaga, puis étoile : [Mali Federation](https://en.wikipedia.org/wiki/Mali_Federation), [Le Petit Journal](https://lepetitjournal.com/dakar/comprendre-senegal/signification-drapeau-senegalais-337313).
- Ghana 1957, Éthiopie et Adoua 1896 : [Pan-African colours](https://en.wikipedia.org/wiki/Pan-African_colors), [allAfrica](https://fr.allafrica.com/stories/202603020229.html). « Le premier de la région » : premier pays d'Afrique au sud du Sahara à sortir d'une colonie européenne dans ces années-là.
- Empire du Mali, Soundiata Keïta, XIIIe siècle : [World History Encyclopedia](https://www.worldhistory.org/trans/fr/1-16433/empire-du-mali/), [Hérodote](https://www.herodote.net/Un_empire_fonde_sur_le_commerce_de_l_or-synthese-3285-411.php).
- Dakar, pointe des Almadies : [Pointe des Almadies](https://en.wikipedia.org/wiki/Pointe_des_Almadies), [Atlas Obscura](https://www.atlasobscura.com/places/pointe-de-almadies). Bamako, « rivière du crocodile » : d'autres lectures existent, le jeu dit « dit-on le plus souvent ». Neuf Maliens sur dix au sud : [CIA](https://www.cia.gov/the-world-factbook/).
- Le Niger, troisième fleuve d'Afrique, environ 4 200 km : [UNESCO](https://unesdoc.unesco.org/ark:/48223/pf0000215565), [Universalis](https://www.universalis.fr/encyclopedie/niger-fleuve/).
- Kora de 21 cordes, griots des deux pays : [Kora](https://en.wikipedia.org/wiki/Kora_(instrument)), [Met](https://www.metmuseum.org/art/collection/search/748140). Pirogues peintes : [CS Monitor](https://www.csmonitor.com/World/2026/1207/senegal-dakar-pirogues-race), [IRD](https://books.openedition.org/irdeditions/43862). Manuscrits de Tombouctou : [Cambridge](https://www.cambridge.org/).
- « Pincez tous vos koras, frappez les balafons », Senghor : [académie de Normandie](https://prim27.ac-normandie.fr/IMG/pdf/1._hymne_senegal.pdf). « Pour l'Afrique et pour toi, Mali » : [Le Mali](https://en.wikipedia.org/wiki/Le_Mali) *(une seule source)*.

## La carte des familles
Une famille est une histoire commune, pas une couleur commune. Les listes ne sont pas complètes (l'Iran a des couleurs proches sans être de la famille, la Pologne est slave sans ces couleurs) et le jeu ne dit jamais qu'elles le sont.
- **La grande croix** : le Danemark, peint dans un armorial du XIVe siècle (Gelre) ; Norvège et Islande, voir plus bas. Finlande, 1918 : [ministère finlandais](https://um.fi/current-affairs/-/asset_publisher/gc654PySnjTX/content/90-vuotias-suomen-lippu), [histoire](https://stm.fi/en/web/intermin/flag-and-arms/about-the-flag/history-of-the-flag).
- **Trois bandes debout** : France, 15 février 1794. Aucune date n'est donnée pour l'Italie, la Belgique : non confirmées. La Belgique a un roi : le jeu nomme donc l'Italie et l'Irlande quand il dit « c'est le peuple qui décide ».
- **Vert, jaune, rouge** : voir Sénégal et Mali.
- **Le croissant** : emblème de Byzance bien avant l'islam, puis drapeau ottoman au XVIIIe siècle : [Star and crescent](https://en.wikipedia.org/wiki/Star_and_crescent), [Stripes](https://www.stripes.com/). Comment il est passé de l'un à l'autre est discuté.
- **Blanc, bleu, rouge** : congrès de Prague, 1848 : [Pan-Slavic colors](https://en.wikipedia.org/wiki/Pan-Slavic_colors) ; la Serbie avait déjà ces couleurs en 1835, le jeu ne dit pas que chaque drapeau date de Prague. « Voda » : [Wiktionnaire](https://en.wiktionary.org/wiki/voda). Pierre le Grand, 1693, et les tissus commandés dès 1667 : [Flag of Russia](https://en.wikipedia.org/wiki/Flag_of_Russia), [FOTW](https://www.crwflags.com/fotw/flags/ru~old.html) ; le jeu dit « on n'est pas sûr ».
- **Le petit coin** : Canada, 15 février 1965 : [canada.ca](https://www.canada.ca/), [Encyclopédie canadienne](https://www.thecanadianencyclopedia.ca/).
- **Jaune, bleu, rouge** : voir Colombie et Équateur. Aucun lien trouvé avec la Roumanie ni le Tchad.

## Irlande et Côte d'Ivoire
- Meagher, 1848 ; vert, orange et la paix entre eux : [gouvernement irlandais](https://www.gov.ie/en/publication/adc448-the-national-flag), [History Ireland](https://historyireland.com/). L'origine du tout premier exemplaire est contestée : le jeu le dit. L'orange, c'est Guillaume III d'Orange, roi en Irlande de 1689 à 1702, arrière-petit-fils de Guillaume le Taciturne.
- Loi ivoirienne du 3 décembre 1959, sens des couleurs : [Abidjan.net](https://news.abidjan.net/). Aucune source ne parle d'une copie de l'un sur l'autre.
- Murielle Ahouré, 2 mars 2018, 60 mètres en salle, Birmingham, drapeau emprunté : [World Athletics](https://worldathletics.org/), [Irish Post](https://www.irishpost.com/).
- Cacao, environ 40 % du monde ; une soixantaine de langues (76 selon Ethnologue) : [Université Laval](https://www.axl.cefan.ulaval.ca/afrique/cotiv.htm). Attiéké : [UNESCO, 2024](https://ich.unesco.org/fr/RL/02086). Pas de serpents : [National Geographic](https://www.nationalgeographic.com/).
- Dublin, « Dubh Linn », Vikings vers 841 : [Visit Dublin](https://www.visitdublin.com/).
- Yamoussoukro, capitale en 1983, village natal d'Houphouët-Boigny. Basilique consacrée en 1990, plus grande église selon [Guinness](https://guinnessworldrecords.com/world-records/69145-largest-church) ; prix très discuté : [Basilica of Our Lady of Peace](https://en.wikipedia.org/wiki/Basilica_of_Our_Lady_of_Peace).
- Hymne irlandais retenu le 12 juillet 1926, traduit en 1923 par Liam Ó Rinn, surtout chanté en irlandais à partir des années 1930 : [gov.ie](https://www.gov.ie/en/department-of-the-taoiseach/publications/the-national-anthem/), [Irish News](https://www.irishnews.com/opinion/). « Traduit dans les années 1920 » dans le jeu. L'Abidjanaise, 1960, « terre d'espérance, pays de l'hospitalité » : [Fratmat](https://www.fratmat.info/).

## Danemark et Suisse
- Croix cousue sur l'habit, Laupen, 1339 ; drapeau fédéral, 1848 : [Département des affaires étrangères](https://www.aboutswitzerland.eda.admin.ch/). Aucun lien trouvé entre les deux croix : « aucun lien prouvé ».
- 1864, emblème de la Croix-Rouge, couleurs du drapeau suisse échangées : [CICR](https://www.icrc.org/). L'emblème est protégé : il n'est dessiné que dans cette scène, pour raconter son histoire, et le jeu dit ce qu'il protège.
- Møllehøj, 170,86 m : [Visit Denmark](https://www.visitdenmark.com/). Pointe Dufour, 4 634 m ; quatre langues nationales. Drapeaux d'anniversaire : [denmark.dk](https://denmark.dk/people-and-culture/dannebrog-800-years). Vélos et autos au centre de Copenhague, 2016 : [Forum économique mondial](https://www.weforum.org/). Couronne danoise : [Commission européenne](https://economy-finance.ec.europa.eu/euro/eu-countries-and-euro/denmark-and-euro_en).
- København, « port des marchands » : [université de Copenhague](https://names.ku.dk/). Berne, boucle de l'Aar, 1191 selon la tradition, l'ours est une légende ; « ville fédérale ».
- Deux hymnes danois : [National anthems of Denmark](https://en.wikipedia.org/wiki/National_anthems_of_Denmark). Cantique suisse, 1841, officiel en 1981 : [admin.ch](https://www.admin.ch/), [Dictionnaire historique de la Suisse](https://hls-dhs-dss.ch/).

## Colombie et Équateur
- Miranda, 12 mars 1806, à Jacmel (Haïti), sur le Leander : [FOTW](https://www.crwflags.com/fotw/flags/ve-m.html). Pourquoi ces couleurs : récits nombreux, aucun sûr.
- Grande Colombie, 1819 à 1831, déjà défaite en 1830 (nom donné plus tard par les historiens) ; « vers 1820 » dans le jeu. Drapeau équatorien de 1860, écu de 1900 : [El Universo](https://www.eluniverso.com/), [El Comercio](https://www.elcomercio.com/) ; colombien de 1861. Vapeur Guayas, 1841.
- Oiseaux : [Guinness](https://www.guinnessworldrecords.com/). Tortues des Galápagos : [National Geographic](https://www.nationalgeographic.com/). Bananes, et dollar depuis 2000 : [trade.gov](https://www.trade.gov/). Volcan Chiles sur la frontière : [colombia.travel](https://colombia.travel/).
- Quito, 2 850 m, la capitale la plus proche de l'équateur ; monument à 240 m de la vraie ligne : [Quito](https://en.wikipedia.org/wiki/Quito).
- Ciclovía, depuis 1974, plus de 120 km : [WRI](https://www.wri.org/).
- Hymne colombien, 1887, à la radio à 6 h et 18 h, loi 198 de 1995. Hymne équatorien, paroles de 1865 (Mera), le mot « Ecuador » absent : [Primicias](https://www.primicias.ec/) *(une seule source)*.

## Le tableau « Côte à côte »
Habitants et surfaces : ceux d'en haut, arrondis par le programme ; « pareil » veut dire moins de 20 % d'écart, et `verifier.js` le recalcule. Les deux cartes des pays lointains sont à la même échelle. Ce qui suit a été lu en extraits, le 28 décembre 2026.
- Arts, listes de l'UNESCO : [Echternach](https://ich.unesco.org/en/RL/dancing-procession-of-echternach-00392), [wayang](https://ich.unesco.org/en/RL/wayang-puppet-theatre-00063), [harpe irlandaise](https://ich.unesco.org/en/RL/irish-harping-01461), [zaouli](https://ich.unesco.org/en/RL/zaouli-popular-music-and-dance-of-the-guro-communities-of-cote-divoire-01255), [chapeau de paille toquilla](https://ich.unesco.org/en/RL/traditional-weaving-of-the-ecuadorian-toquilla-straw-hat-00729), [Djenné](https://whc.unesco.org/fr/activites/1294), [Ennedi](https://whc.unesco.org/en/list/1475), [églises de Moldavie](https://whc.unesco.org/en/list/598).
- La Ronde de nuit : [Rijksmuseum](https://www.rijksmuseum.nl/en/collection/SK-C-5). Ballets de Monte-Carlo : [gouv.mc](https://en.gouv.mc/Policy-Practice/Culture/The-dissemination-of-culture/Compagnie-des-Ballets). Le Cri : [Nasjonalmuseet](https://www.nasjonalmuseet.no/en/collection/object/NG.M.00939). Sagas, écrites surtout aux XIIIe et XIVe siècles : [Sagas of Icelanders](https://en.wikipedia.org/wiki/Sagas_of_Icelanders). Peinture de points, Papunya : [National Museum of Australia](https://www.nma.gov.au/defining-moments/resources/papunya-tula). Haka, pas seulement une danse de guerre : [Te Ara](https://teara.govt.nz/en/kapa-haka), [newzealand.com](https://www.newzealand.com/int/haka/). Peinture sous verre : [au-senegal.com](https://www.au-senegal.com/les-peintures-sous-verre-art-populaire-du-senegal,066). Heidi : [Projet Gutenberg](https://www.gutenberg.org/ebooks/46409). Chapeau vueltiao : [Sombrero vueltiao](https://en.wikipedia.org/wiki/Sombrero_vueltiao).
- Langues : au Mali, treize langues nationales sont officielles depuis 2023 et le français est langue de travail ; au Sénégal, le français est officiel et le wolof le plus parlé : [Université Laval, Mali](https://axl.cefan.ulaval.ca/afrique/mali-const-2023.htm), [Sénégal](https://axl.cefan.ulaval.ca/afrique/senegal.htm). Norvégien et islandais, venus du vieux norrois : [Old Norse](https://en.wikipedia.org/wiki/Old_Norse).
- À la tête des pays, fin 2026 : une présidente en Irlande ([gov.ie](https://www.gov.ie/en/department-of-the-taoiseach/)), un nouveau président en Colombie depuis août 2026 ([Congrès américain](https://www.congress.gov/crs-product/IN12689)). Une présidente en Islande et le président du Mali (le jeu ne parle pas d'élection pour lui) : connus, non relus cette fois. **À relire chaque année.**
- Sydney à Auckland, environ trois heures d'avion : [Qantas](https://www.qantas.com/).

## Les voyages écartés
Chine et Vietnam (deux étoiles, une histoire politique qu'un enfant de six ans ne peut pas dénouer), France et Pays-Bas (déjà dit dans Pays-Bas et Luxembourg et dans la carte), Belgique et Allemagne (couleurs proches, rien à raconter de plus), Turquie et Tunisie (une seule surprise, le croissant, qui est dans la carte).

## Les musiques
- **Luxembourg** : enregistrement de l'orchestre de la marine des États-Unis, domaine public (notice lue sur [Commons](https://commons.wikimedia.org/wiki/Category:Audio_files_of_national_anthems_performed_by_the_United_States_Navy_Band)), coupé.
- **Pays-Bas, Indonésie, Monaco, Norvège, Islande, Australie, Nouvelle-Zélande, Roumanie, Irlande, Danemark, Colombie, Équateur** : rejoués par notre petit orchestre calculé (`outils/rejouer.py`), d'après les partitions MIDI de [Maicarons, openttd-national-anthem](https://github.com/Maicarons/openttd-national-anthem-1), CC BY 4.0. Les compositeurs sont morts depuis plus de soixante-dix ans.
- **Suisse** : pas de partition sûre sous licence libre trouvée ; le jeu décrit le chant sans le jouer.
- **Tchad, Sénégal, Mali, Côte d'Ivoire** : musiques encore protégées. Le jeu ne les joue pas, et pose une question sur leurs paroles (une très courte citation).

## Les photos
- Amsterdam : [Houses and canals in Amsterdam](https://commons.wikimedia.org/wiki/File:Houses_and_canals_in_Amsterdam_(26277425215).jpg), Tobias Niepel, CC BY 2.0 (notice lue), réduite.
- Luxembourg : `luxembourg.jpg`, [Alzette river and historic houses in Grund](https://commons.wikimedia.org/wiki/File:Alzette_river_and_historic_houses_in_Grund_Luxembourg_City.jpg), Cro-Cop, CC BY 4.0 (notice lue), réduite.
