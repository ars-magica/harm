# Revision history for armchar-swish

## 0.2.0.0 -- YYYY-mm-dd

Tentative summary of the unreleased work.  Notable changes to input
formats and the advancement pipeline are listed below; the output of
the demo saga is byte-identical except where new validations and new
inferences add messages.

### Advancement pipeline

* Every advancement step receives the same context, giving access to
  the season, the saga state, and the states of all completed
  seasons.  Steps can read other characters and covenants; the
  character database is dissolved into plain queries on the saga.
* Source quality is inferred where the rules give it: reading from
  the book, taught seasons from the teacher (Communication + Teaching
  adjusted for teacher virtues), and adventures from the covenant,
  which can define a default in the data block of its concept.  A
  manually entered source quality is always kept, and it is checked
  against the book for reading seasons.
* Repeat reading of tractatus is reported; the `reread` count of the
  book stats gives the number of tractatus a text counts as, and the
  text can be read that many times.
* A character can spend a season copying or writing a book, and the
  new book is created as a possession: a careful copy keeps the stats
  of the original, a written tractatus has quality equal to the
  author's Communication + 6.  Books owned by a character are listed
  on the character sheet.
* Fixed a serious pipeline bug: the advancement of an idle character
  was re-applied every season, inflating xp and aging and repeating
  validation messages.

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
* Output files are written with explicit LF newlines.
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
* Every module has an explicit export list.

### Testing

* Golden file regression tests cover the markdown output of the demo
  saga; the demo data includes test cases for the new validations
  and inferences.
* The test suite is split into per-area modules and includes
  QuickCheck properties; tests run in the release workflow.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
