# Real places instead of invented ones

29 December 2026. The author's wish: always real places, so that the child recognises them, and the same for all historic monuments; 3D models exist already. Ticket [D17](../../outils-jeux/tickets/D17.md).

**In short.** Yes, and more easily than expected. Three free sources can really be used from our sessions: the scans of the Smithsonian (one true *inside*, the Apollo 11 cabin), the State's 3D buildings of Luxembourg, and the outlines of OpenStreetMap, where volunteers have drawn the Parthenon column by column. First three to build: [Apollo 11](../../outils-jeux/tickets/FAIT.md), [Echternach](../../outils-jeux/tickets/D20.md), [the Parthenon](../../outils-jeux/tickets/D21.md).

![The renders](vrais-lieux.jpg)

*Raw test renders, with nothing retouched. Outlines: © OpenStreetMap contributors. Luxembourg: Administration du cadastre et de la topographie, CC0. Apollo, Discovery and the Flyer: Smithsonian, CC0.*

## 1. The invented 3D scenes of the site

| Scene | Real place that could stand there | Advice |
|---|---|---|
| `jeu-3d-chateau`, a castle of no name | Beaufort (ruin and its later castle side by side) or Clervaux | **Keep the model**: every part of a castle is there to be named. Add at the end « et en vrai ? », with a door to Vianden, which exists |
| `jeu-3d-egypte`, the Nile and a pyramid | Giza: Khufu's pyramid is already named. Khafre's has an inside we can draw | Give the site its true plan (our map data has Giza) |
| `jeu-3d-volcan`, an island volcano | Stromboli or Etna, to be chosen with a relief we may use | Keep the cut-open model (it explains one idea); the island around it could be true |
| `jeu-3d-dinos`, a museum | The Natural History Museum of Luxembourg, in the Grund (its building is in our data) | Real outside; the rooms stay ours, and we say so |
| `jeu-3d-fusee`, station and Moon | The real Apollo 11 cabin | **Done**, [D19](../../outils-jeux/tickets/FAIT.md): `jeu-3d-fusee/cabine.html` |
| `jeu-3d-ocean`, a slice of sea | None | Stays: from the reef to the abyss in one view exists nowhere |
| `jeu-3d-safari`, four countries on one ring | Four named parks, one per country | Stays one ring; name each stop once its animals are checked there |
| `jeu-3d-abeilles`, meadow and hive | None | Stays: seen at the size of a bee |
| `jeu-3d-corps`, `jeu-3d-cubes`, `jeu-3d-sentier` | None | Stay: a body, a building table, a path of sums. No place is meant |
| `jeu-3d-chantier`, a school being built | The Kinneksbond school ([D15](../../outils-jeux/tickets/D15.md)) | Later: the same outline, once D15 is done |
| `ile-des-jeux`, the island and its village | See below | The island is a map of the games and stays invented; its places can be real |
| `jeu-village`, `jeu-metro`, `jeu-pompiers`, `jeu-ferme`, `jeu-foret` (drawings) | None yet | Stay: rules, plans and gestures, not places |
| Académia, the Advent calendars | None | Stay: tales, and children know it |

Already real: `jeu-3d-luxembourg`, `jeu-3d-tour`, `jeu-3d-globe`. Read for this table: the titles, descriptions and first lines of each game, not all their code.

### The other places of the island ([D14](../../outils-jeux/tickets/D14.md), step 3)

| Place of the plan | Real place | What we have |
|---|---|---|
| The arts square | **Place d'Armes, Luxembourg**: its bandstand and the Cercle; near by, the Capucins theatre, the Cinémathèque, the National Museum of History and Art | All five in the State's data, tried: the best fit of all. Shop names are in the data: do not show them |
| The mill | The Muerbelsmillen (mustard mill), Luxembourg | In the data |
| The forest | The Mullerthal | Already a place of `jeu-3d-luxembourg`: link to it |
| The path of time | Giza, then Vianden, then the National Museum | Outlines, and one place already built |
| The mountain | The Puy de Dôme and its volcanoes | A relief exists, but CC BY-SA: refused here; find another |
| The harbour | A quay on the Moselle | No lighthouse in Luxembourg: the lighthouse has to come from elsewhere. Not looked for |
| The stadium, the farm | None found | Keep them simple |

## 2. The models that can really be downloaded from here

Each one below was downloaded, opened and looked at in Blender. Licences: read in the file's own record on the server.

### Smithsonian (open server on Amazon S3)
2,349 different scans, mostly bones, tools and works of art. Places and large machines:

| Model | Licence, credit | Size, triangles | Beautiful enough? |
|---|---|---|---|
| Apollo 11 cabin, **inside** | CC0, National Air and Space Museum | 3.5 MB, 76,758 (light); 40 MB, 481,457 | **Yes, the best of all**: belts, switches, worn cloth. Needs a lamp |
| Apollo 11 cabin, outside | CC0, same | 14.6 MB, 241,166 | Yes: the burnt shield is true |
| Space Shuttle Discovery | CC0, same | 14.6 MB, 150,000 | Yes, outside only |
| Wright Flyer, 1903 | CC0, same | 58 MB, 296,689 | Yes, but pale |
| Carnegie Mansion, New York, room by room | **Not clear**: CC0 is written for the text of the record, not found for the model | 10.7 MB, 84,153 (main floor); 13.3 MB, 118,933 (second floor) | The wood rooms yes, the white ones empty. **Do not use before the licence is found** |

The scene file beside each model says « All rights reserved », even when the museum's record says CC0 for the model: we follow the record, and keep its address. The Liang Bua cave (Flores) has a CC0 record, but its model is not on this server.

### Luxembourg, the State's 3D buildings (CC0, `outils-jeux/lieux/luxembourg3d.py`)
All 100 or so towns are there. Tried:

| Place | Result | Beautiful enough? |
|---|---|---|
| Echternach | 887 buildings, 26 photos, 13 MB | **Yes**: abbey, four towers, courtyards |
| Clervaux | 11,224 triangles around the castle | **Yes**: the white castle is recognisable at once |
| Luxembourg, old town | 755 buildings, 224 photos, 34 MB; the archive is large, the tool takes several minutes | **Yes**: palace, Place d'Armes |
| Vianden | 388 buildings | Yes as shapes; the castle has no name in the map data, so no photo |
| Larochette | 428 buildings | The town yes; the castle ruin is hardly there |
| Beaufort | 354 buildings | Shapes yes; the photos show trees painted on the walls: redraw |
| Belval, blast furnaces | 466 buildings, 256 MB with photos | **No**: pipes and towers became boxes. To be modelled by hand |
| Bourscheid | The castle is not in the area tried | No |

### World monuments, OpenStreetMap outlines (ODbL, `outils-jeux/lieux/extraire.py`)
Show « © OpenStreetMap contributors ». These are plain volumes: stone, windows and roofs are for us to make.

| Place | Known heights | Beautiful enough? |
|---|---|---|
| **Parthenon** | 306 pieces | **Yes**: fluted columns, broken walls. 45,964 triangles |
| **Colosseum** | 61 of 184 | Yes for the inside: the corridors under the arena are drawn. The outer wall has no arches |
| Notre-Dame, Paris | 176 of 571 | Good base; roofs are flat, some holes |
| Neuschwanstein | 44 of 51 | Good base |
| Carcassonne | 74 of 1,168 | A beautiful plan: two walls, every tower named. Heights to find |
| Mont-Saint-Michel | 19 of 136 | No: the rock is missing, the abbey is a block |
| Giza | 13 of 1,462 | Plan only |
| Stonehenge | none | No: the stones are not there |

### Wikimedia Commons (STL)
9,411 file names were read. The server makes us wait before sending files: the monuments found are still being downloaded, and nothing is said of them until they have been opened.

### Refused from here
Sketchfab, Thingiverse, MyMiniFactory, the Smithsonian's own site, NIH 3D, Three D Scans, Hugging Face, Internet Archive, Zenodo, Poly Haven, Poly Pizza, Open Heritage 3D, 3D BAG (Netherlands), data.public.lu (its files are read from Amazon): the network of our sessions does not allow them. Museum pages and Wikipedia neither: see « Sources ». GitHub was not searched: this session may only read this site's own repository.

## 3. The first ten, by what a child discovers inside

Facts marked ● were read in full in the museum's own notes. Those marked ○ come from **search extracts only**: read the source before writing a line of a game.

**1. The Apollo 11 cabin** (ticket [D19](../../outils-jeux/tickets/FAIT.md)), age 6 to 12
- First question: « Trois personnes vont vivre ici huit jours. Où dormir, où manger, où se tenir debout ? »
- Secrets: ● about 6 m³ free for three, and a middle seat that comes out to make room to stand; ● a small calendar drawn on the wall by Michael Collins, every day crossed out except the last; ○ a computer with no letters, which takes orders by numbers: a verb, a noun.
- For real: mark the cabin on the floor with string, sit three in it.
- Links: `jeu-3d-fusee`, `jeu-calendrier`, `jeu-planetes`, `jeu-mesures`.

**2. Echternach, the abbey** ([D20](../../outils-jeux/tickets/D20.md)), age 5 to 12
- First question: « Il n’y a pas d’imprimerie. Il faut un livre. Comment fait-on ? »
- Secrets: ○ a book of 136 leaves written all in gold; ○ a basilica blown up on 26 December 1944 and consecrated again in 1953; ○ some 8,000 people who hop through the town, five in a row, on Whit Tuesday.
- For real: write four lines with a feather; hop five in a row; go there.
- Links: `jeu-ecriture`, `jeu-origines`, `jeu-couleurs`, `jeu-rythmes`, `jeu-danse`.

**3. The Parthenon** ([D21](../../outils-jeux/tickets/D21.md)), age 6 to 12. **Made**: `jeu-3d-parthenon`, eight secrets of three steps, ten small finds
- First question: « Ce temple a l’air tout droit. Et si presque rien n’était droit ? »
- Secrets: ○ a floor that swells and columns that lean, and nobody agrees why; ○ traces of blue that only a special light shows; ○ temple, church, mosque, then a powder store that blew up in 1687.
- For real: paper columns that carry books.
- Links: `jeu-musee`, `jeu-mythes`, `jeu-histoire`, `jeu-lumiere`, `jeu-tables`.

**4. The Colosseum, under the arena**, age 7 to 12
- First question: « Des milliers de personnes arrivent en même temps. Comment chacun trouve-t-il sa place ? »
- Secrets: ○ 80 arches, 76 of them with a number, as on a ticket today; ○ lifts under the floor, worked by hand (how many: sources say 24 to 28, or 80); ○ a cloth roof held by masts, handled by sailors.
- For real: a lift for a toy, with a string and a reel; number the chairs of the room and hand out tickets.
- Links: `jeu-engrenages`, `jeu-coulisses`, `jeu-histoire`, `jeu-3d-chantier`. Careful: people and animals died there; said simply, never played.

**5. The pyramid of Kukulcán, Chichén Itzá**, age 6 to 12
- First question: « Et si cette pyramide en cachait une autre ? »
- Secrets: ○ a pyramid in a pyramid in a pyramid (10 m, 20 m, 30 m); ○ four stairs of 91 steps and one more: 365 (some sources count differently, and the steps are worn); ○ around the equinox, a snake of shadow comes down the stair (made on purpose? not certain).
- For real: three boxes one inside the other; a lamp and a paper stair to find the snake.
- Links: `jeu-calendrier`, `jeu-lumiere`, `jeu-tables`, `jeu-mythes`.

**6. The pyramid of Khafre, Giza**, age 6 to 12
- First question: « Laquelle est la plus haute ? Tu en es sûr ? »
- Secrets: ○ it looks taller than its neighbour because its rock is 10 m higher; ○ the smooth stones are still there, but only at the top; ○ two entrances, and in 1818 an empty stone coffin.
- For real: two towers of bricks, the smaller one on a book: who sees the trick?
- Links: a new part of `jeu-3d-egypte`, not a new game; `jeu-mesures`, `jeu-briques`.

**7. Clervaux castle**, age 5 to 12
- First question: « Si tu devais montrer tous les gens de la Terre, quelles photos choisirais-tu ? »
- Secrets: ○ 503 photos from 68 countries live inside; ○ the castle burned in December 1944 and was built again; ○ it also holds small models of the country's castles: a castle full of castles.
- For real: five photos of one's own people, put in an order that tells something. The photos of the exhibition are not free: draw, do not copy.
- Links: `jeu-emotions`, `jeu-regards`, `jeu-3d-chateau`, `jeu-sorties`.

**8. Luxembourg, the old town: the palace and the Place d'Armes**, age 5 to 12
- First question: « Ce palais n’était pas un palais. Qu’est-ce que c’était ? »
- Secrets: ○ the town hall, until it became the palace for good in 1890; ○ in 1554 lightning set off the gunpowder kept in an attic; ○ the town waited 18 years before building again.
- For real: a walk from the bandstand to the palace with the plan in hand; look for lightning rods.
- Links: `jeu-village`, `jeu-instruments`, `jeu-sorties`; also the arts square of the island.

**9. Carcassonne**, age 6 to 12
- First question: « Pourquoi deux murs, et pas un seul plus gros ? »
- Secrets: ○ two walls, 3 km in all, 48 towers and 4 gates; ○ the lady and the pig thrown over the wall: a legend, told as a legend, made up to explain the name; ○ pointed slate roofs from the 19th century, about which people argued.
- For real: a sand castle with one wall, then with two, and a bucket of water.
- Links: `jeu-3d-chateau`, `jeu-briques`, `jeu-origines`.

**10. Belval, the blast furnace**, age 8 to 12
- First question: « Comment sort-on du fer d’une pierre ? »
- Secrets: ○ stone, coke and hot air go in; iron sinks and the waste floats; ○ the bowl at the bottom is 8 m wide; ○ about 180 steps lead to a platform at 40 m, and it can be climbed today.
- For real: oil and water in a glass: which one floats, and why? Then the visit.
- Links: `jeu-matiere`, `jeu-chimie`, `jeu-metiers`. Last because the model has to be made by hand.

Left out, though famous: Mont-Saint-Michel and Stonehenge (no usable model), Neuschwanstein (good base, fewer secrets checked), the Eiffel Tower and La Défense (D16). Notre-Dame is **made** since: `jeu-3d-notredame` ([D22](../../outils-jeux/tickets/FAIT.md)).

## Sources
- Read in full: the notes of the Apollo 11 scan (« crew compartment », « three couches », « marking the days », « the best ship » and eight others), the records of the models on the Smithsonian server and on Wikimedia Commons.
- Search extracts only (the pages do not open from our sessions). 2: Wikipedia, facsimiles.com, basilika.lu, mullerthal.lu, UNESCO file 00392. 3: arXiv 2510.16831, Smithsonian Magazine, Archaeology Magazine 2024, History Today, PBS Nova. 4: Encyclopaedia Romana (Chicago), World History Encyclopedia, Smithsonian Magazine. 5: Exploratorium, CBS News, Discovery, Wikipedia. 6: Wikipedia, The Collector. 7: cna.public.lu, visitluxembourg.com, wunnen-mag.lu. 8: visitluxembourg.com, vdl.lu, paperjam.lu. 9: Centre des monuments nationaux (press file 2024), Wikipedia. 10: visitluxembourg.com, paperjam.lu, lesfrontaliers.lu, chemguide.co.uk. The verb and noun of Apollo: NASA, « Computers in Spaceflight ».

Models are not in git: too heavy. The commands and addresses above bring them back in minutes.
