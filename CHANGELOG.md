# Revision history for armchar-swish

## 0.2.0.0 -- YYYY-mm-dd

Tentative summary of the unreleased work.  Notable changes to input
formats and the advancement pipeline are listed below.

### Demo saga

* The saga file and the covenant file of the demo showcase every
  field the parsers accept, including the state fields of the
  covenant and the custom data block.  The covenant gains a record
  of its pre-saga history, whose story shows in the annals, a
  guest laboratory that counts in the yearly expenditure, and
  Tessa as a member from the start;  Eogan mac Eogan joins at the
  game start, together with the three magi, and leaves in
  Winter 1221, taking the Jewelled Longsword with him.
* The boons and hooks of the covenant follow the rules:  hooks
  taken for their stories, a balanced budget of boons paid for by
  hooks, and an in-game pair gained with the story of the beast.
  The names and point values are those of the rules:  Aura, 
  Edifice, Prestige, and Important Building among the boons;
  Castle, Hermetic Politics, Protector, and Monster among the
  hooks.
* Odyssevs of Tremere joins the saga.  The character of the
  Novgorod saga is retimed to the demo years, born in 1185 and
  gauntleted the year before the saga starts, and takes his place
  at Elk's Run as the third young magus of the saga description,
  joining in Spring 1220:  he installs his laboratory, whose aura
  the covenant's Aura boons explain, reads the Mentem summa of
  the library, attends a tribunal meeting, and grows older with
  the rest.
* Eogan mac Eogan is retimed from the winter-first years of his
  own saga to the same seasons as the others, so that all five
  characters advance side by side through 1220 and 1221;  his
  sheets are generated and tracked by the golden tests, as are
  those of Odyssevs.
* The birth years match the ages of the characters.  Every
  character joins the saga in Spring 1220, and the year of birth
  added to the age of the game start now gives 1220 for each of
  them:  Cieran is born in 1195 and Tessa in 1183, and Eogan and
  Odyssevs were right all along.
* Hieronymus gains the fifteen post-gauntlet years his age calls
  for.  Born in 1180, he is forty at the game start, an
  established magus of Cambridge and the court of the bishop, as
  his concept and his parting-gift longevity ritual say:  the
  years bring him 450 xp of study and scheming, and the ritual
  caps every aging roll before the age limit, leaving no mark
  but three years of apparent youth and the warping the ritual
  itself gives, one point a year.  Past the age limit, in 1221,
  his roll of twelve stands uncapped and takes its aging point
  where he chooses it, on Stamina, his first point of
  Decrepitude.  His keener Teaching raises the source quality of
  the season Tessa spends studying with him, and she now spends
  what it gives.  His game start and Winter 1220 sheets join the
  golden set, tracked like those of the other characters.

### Narrative and comment

* The free-text fields are handled consistently across types.
  Stories, the free-text entries of covenant advancements, are now
  written with the same keys as they are read, so covenant history
  and plans round-trip through YAML; the keys are season, title,
  narrative, comment, and SQ.
* The narrative and comment of the saga file and of the covenant
  concept accept a single string as well as a list, like every
  other free-text field.
* The character concept carries its own narrative and comment, read
  and written under the same keys as the covenant concept, and the
  sheet shows them as italic and plain paragraphs under the title,
  like the covenant page; the fields are omitted entirely when
  empty, so sheets of characters without free text are unchanged.
* Explicit changes written by the player come first, and inferred
  changes are appended after them, for characters and covenants
  alike; for optional fields, the value given by the player takes
  precedence over an inferred one.
* The saga file uses the description key for its narrative and the
  comment key for its comment, like the covenant concept and
  possessions.  This is a breaking change for saga files written
  with the old keys, where description held the comment and
  narrative the narrative.
* Spell traits carry their own narrative and comment, read and
  written under the usual keys, and rendered on the character
  sheet.  The free text of a spell change is added to the
  character's spell, in the standard order, while the spell record
  from the central database is only ever replaced wholesale.
* The narrative of a book, parsed but never shown, is rendered on
  the library page and wherever books are listed.
* The Age trait carries its comment, and the sheet shows it under
  the age line; advancing an existing Age adds the comment of the
  new aging change instead of dropping it.
* Advancing a lab adds the description and comment of the change to
  the free text the lab already has, as possessions are advanced;
  the name and the state of the new lab still replace the old.
* The merge of the free text on advancement is defined in one
  place.  The addNarrative and addComment methods of the
  StoryObject class gained list-level counterparts, and the
  advancement rules use them throughout.  Possessions, spells,
  labs, and the age append the text of the change before the old
  text;  abilities and virtues keep the text they were created
  with, for a change applies to the trait of the character being
  advanced only;  and the spell record from the central database
  is replaced wholesale, never merged.
* The free text is rendered in one visual style everywhere:  the
  narrative in italics and the comment in roman type, one
  paragraph to a line or a bullet, in the concept headers, in
  traits, possessions, spells, and advancements, in the annals,
  and on the covenant page alike.  The Background, Comment, and
  Description headers are gone, for the typeface alone tells the
  two apart;  each paragraph of a multi-paragraph entry stands at
  the same level, where the first used to hide beneath the
  header.  The age line lost the stray second bullet it carried
  on the sheets of characters with an age comment.

### Advancement pipeline

* Every advancement step receives the same context, giving access to
  the season, the saga state, and the states of all completed
  seasons.  Steps can read other characters and covenants; the
  character database is dissolved into plain queries on the saga.
* The Boons and Hooks budget of a covenant is validated against the
  rules:  boons are paid for by hooks, a minor one being worth one
  point and a major one three, each taking counted, and the budget
  balancing exactly;  hooks alone are allowed, for the stories they
  bring.  The validation runs whenever an advancement changes the
  boons and hooks, in the design and in play alike, and the annals
  list the boons and hooks an advancement gains.
* The Prestige boon gives the covenant its reputation:  a minor
  boon a reputation of score 3, a major one of score 9 [ArM5 DE,
  Chapter Six], the content and the type of the reputation written
  in the detail of the boon, and each taking for a different group
  giving its own reputation.  The reputations render on the
  covenant page in the style of the character sheet.  The
  reputation of the demo covenant, hand-written as a trait before,
  is now inferred from its Prestige boon.
* Source quality is inferred where the rules give it: reading from
  the book, taught seasons from the teacher (Communication + Teaching
  adjusted for teacher virtues), and adventures from the stories the
  covenant plans for the same season, the story with the highest
  source quality being chosen and named in the validation.  A
  manually entered source quality is always kept, and it is checked
  against the book for reading seasons.  The adventure source
  quality is no longer read from the data block of the covenant
  concept; this is a breaking change for covenants defining
  Adventure SQ there.
* A covenant plan entry for a later season is kept when an unplanned
  season passes, instead of being silently discarded, matching how
  character advancements are held until their season comes.
* Repeat reading of tractatus is reported; the `reread` count of the
  book stats gives the number of tractatus a text counts as, and the
  text can be read that many times.
* A character can spend a season copying or writing a book, and the
  new book is created as a possession: a careful copy keeps the stats
  of the original, a written tractatus has quality equal to the
  author's Communication + 6.  Books owned by a character are listed
  on the character sheet.
* A character can give a possession to another character or to the
  covenant, with a give change naming the possession and the
  recipient.  The acquire and lose changes are inferred from it:
  the giver's advancement receives a change taking the items away,
  and the recipient acquires them, a covenant outright and a
  character through an inferred acquisition in their current
  advancement, a fresh one being recorded for a recipient who has
  none for the season.  Possessions which are not owned, and
  recipients which are not found, are reported as validation
  errors.
* The vis of a covenant's vis sources is harvested and added to
  the vis stock.  Each source is harvested once a year, in the
  season given by its `harvest` option, Winter by default;  the
  yield is added to the covenant's vis stock of the same Art, and
  recorded as a new stock when the covenant holds none.  Loose
  vis, one pawn per item, is added to the count of the stock, and
  vis held in a single multi-pawn item to the pawns of the item.
  The harvest is recorded on the covenant's advancement, and thus
  in the annals.  Sources without an art, or without a positive
  yield, are reported as warnings.
* The yearly finances of a covenant are inferred each Winter.  The
  income is inferred from the income sources among the covenant's
  possessions, and the expenditure from the covenfolk:  one pound
  per point of inhabitants, with the servants and teamsters needed
  to run the covenant inferred, one pound per magus and book-trade
  covenfolk for writing materials, one pound per 320 points of
  weapons and armour, and one per laboratory, less one pound per
  labourer capped at half the provisions.  The savings change by
  the difference, and the accounts are recorded on the covenant's
  Winter advancement, and thus in the annals;  validation messages
  of covenant advancements are now shown in the annals.
* A book created by copying or writing goes to the library of the
  author's covenant by default; the acquisition is inferred from
  the delivery, and the book appears among the covenant's
  possessions and not on the author's sheet.  The `keep` option on
  the advancement leaves the book with the author instead, and an
  author without a covenant keeps it with a warning.
* Fixed a serious pipeline bug: the advancement of an idle character
  was re-applied every season, inflating xp and aging and repeating
  validation messages.
* Aging works for both pre-game and in-game advancement.  The aging
  change now carries the years of the advancement, so a character
  ages even when the change only records the roll, and the roll
  total is computed from the die and the character's aging bonus.
  Each year past the age limit calls for a roll, and multi-year
  pre-game advancements take a list of rolls, one per year.  A
  character under a Longevity Ritual rolls every year no matter
  his age, with rolls of ten and more counting as nine before the
  age limit.  The aging table is applied: apparent age falls
  behind on low rolls, aging points are placed on the
  characteristics named by the table or, on results of 10 to 12,
  chosen by the player, and the matching Decrepitude points are
  inferred.  A crisis, on totals of 13 and 22 or more, calls for
  aging points sufficient to reach the next level in Decrepitude,
  which are recorded on the characteristics and checked against the
  number the table requires;  the crisis die recorded with the roll
  is required, and the crisis table is applied to it and the
  outcome reported.  The crisis spends the Longevity Ritual, which
  also gives one warping point per year.

### Robustness

* `fromJust` is eliminated throughout; Maybe checks and extraction
  are fused into pattern guards, and converters are total.
* Artless vis renders as Raw with a warning instead of crashing the
  renderers.
* Advancement error cases are reported through the validation channel
  instead of crashing: possession, age, and combat advancement,
  enchantment costs, and non-character covenfolk keys.
* The build is zero-warning.

### Input and output

* All input is YAML or JSON; the CSV loaders are gone.  There is a
  central book catalogue, and parse errors report file name and line
  number.
* The covenant file holds three sections only, like the character
  file:  concept, pregameAdvancement (the design), and
  futureAdvancement (the in-game advancement).  This is a breaking
  change:  the state sections of the old format -- season,
  covenfolk, traits, boonhook, possessions, and labs -- and the old
  design, plan, history, and pregame keys are no longer read.  The
  state of the covenant is inferred:  the design is applied to the
  empty covenant, as the in-game advancement is applied to the
  game-start state.  Design entries gain two ways to build the
  state that were missing:  the traits of a covenant are changed
  by the changes and traits keys, the score of a change adding to
  the score the covenant has, and laboratories are installed by
  the labs key.  Design records of a real season, such as the
  pre-saga history, show in the annals like in-game records.
* Output files are written with explicit LF newlines.
* The character portraits are copied into the book project, so it
  is self-contained:  the image source of the saga file names the
  directory holding the image files, the image directory gives
  their address on the pages, and the portraits used by the
  characters land under that address in the output.  The golden
  tests track the copied images.
* The portraits are rendered as MyST images with the CSS class
  `portrait`, floated in the running text at 40% of the page
  width.  A style sheet written into the book project positions
  them, and the generated `myst.yml` registers it with MyST as
  the `site.options.style`;  the style key of the myst section
  overrides the generated entry, like the id, the title, the toc,
  and the bibliography.  The golden tests track the style sheet.
* The bibliography files listed in the saga file are copied into
  the book and registered with MyST, so the citations of the pages,
  such as the rules books cited in the demo, resolve.  The
  bibliography key of the myst section overrides the generated
  entry, like the id, the title, and the toc.
* The author of the generated sheets is declared as a literal
  name, the object form of the author name of MyST, for hArM is a
  program and not a person:  the build no longer warns that the
  name has no given name to parse.
* The advancement records no longer nest under an empty bullet.
  An empty list item cannot interrupt the paragraph above it, so
  the markdown renderers read the bullets of the record as plain
  text and left their plus signs in the pages:  the stories,
  changes, and validation of a covenant season now join the
  covenant bullet in the annals directly, and the changes of an
  advancement join its bullet on the character sheets.
* The data model can be written back to YAML through
  `ArM.IO.YAML`, for interactive applications.  The `ToJSON`
  instances are rewritten to mirror the input parsers, writing the
  keys as they are read and omitting optional and default fields,
  and the output is readable block style YAML.
* The generated pages form a self-contained Jupyter Book project
  with a generated `myst.yml`.

### Code organisation

* `ArM.Trait.Trait` is split into Core, Book, and the trait knot;
  the advancement types are split into ProtoTrait, trait advancement
  rules, Validation, and CovAdvancement; the markdown modules are
  split per domain.
* The `CharacterLike` class is dissolved into plain functions, and
  the `PostProcessor` type and the covenant validation stub are
  retired.
* The empty advancement of a season is defined once, for every
  kind of advancement:  the `ContractAdvancement` class gains the
  `noAdvancement` method, giving the empty advancement its season,
  and the shared `noAdvT` and `noAdv` build the empty augmented
  advancement from it.  The character and covenant modules had a
  definition each, under the same names.
* A story object is rendered to a list entry by one shared helper,
  taking the header line as its argument:  the abilities of the
  sheet head their entries with the full stat line, the story
  entries of the annals with the name.  The virtues and flaws of
  the character and the boons and hooks of the covenant go through
  one list builder, under their own headers;  the boons and hooks
  now sit directly beneath their header, as the virtues and flaws
  always did.
* Every module has an explicit export list.

### Testing

* Golden file regression tests cover the markdown output of the demo
  saga; the demo data includes test cases for the new validations
  and inferences, and the golden set includes the sheets of the
  aging test character.
* Aging has its own test module, covering the aging table row by
  row, the age bookkeeping, the aging inference, and the
  serialisation of aging objects.
* Round trip tests decode every input file of the demo saga,
  serialise it, and decode it again.
* The test suite is split into per-area modules and includes
  QuickCheck properties; tests run in the release workflow.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
