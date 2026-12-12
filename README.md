# armchar-swish

ArM character generator implemented in declarative programming,
using Haskell.  This is work in progress, and is best documented
by various sample files.  See for instance the
[harm-test](https://github.com/ars-magica/harm-test/) repository.

The aim is to support character generation according to
[ArM5 DE](https://www.redcap.org/page/Ars_Magica_Definitive_Edition_Open_Content),
with consistency checking as far as possible.

The [documentation site](https://ars-magica.github.io/) is also
work in progress.

## Download

Precompiled binaries are available from the releases
(right hand side on github).
+ `harm` is the executable for Linux
+ `harm-macos` is the executable for MacOS
+ `harm.exe` is the executable for Windows

I have only had opportunity to test on Linux.

## Build

Obviously, if you have the haskell platform and cabal installed,
you can clone the repository and compile yourself:
```sh
cabal build harm
```
or if you have trouble with incompatible dependencies, you can
force cabal to disregard them
```sh
cabal build harm --allow-newer=base --allow-newer=template-haskell
```
This is an issue if you have a new compiler, for which the libraries
have not been tested.

## Usage

Sample files are provided in the Data subdirectory.
The following command builds all the character sheets for the
Hibernia saga defined in `Data/hibernia.yaml:
```
cabal -s Data/hibernia.yaml 
```

Although other options are defined in the source code (`src/harm.hs`),
these are not used at present.  The only use case supported is the
generation of web pages (markdown) from a collection of files defined
by the saga file specified by `-s`.

## Databases

The spell, weapon, armour, and book databases are read from YAML
files listed in the saga file under `spellFiles`, `weaponFiles`,
`armourFiles`, and `bookFiles`.  The singular keys `spellFile`,
`weaponFile`, and `armourFile` are accepted for a single file, and
are the default when no list is given.

A database may be built from several files.  Records with the same
key are merged field by field, before decoding: fields present in
only one file are kept, equal values are kept, and different values
for the same field give an error message with the file, line, record
key, and field.  The free text list fields `narrative`, `comment`,
and `description` are appended instead.  The spell database is keyed
by the `spell` field, the book database by `bookID`, and the weapon
and armour databases by `name`.

Records without a key get one generated from their name.  For books,
the key is made from the title, or, when the book has no title, from
its first stats entry; *The Bible* gets the key `the-bible` and an
untitled *Intrigue Q9* tractatus gets `intrigue-q9`.  Generated keys
are unique in the database and written into the record, so the book
can be referred to by its generated key.  Records with neither a key
nor a name give an error.

The book database is the saga's book catalogue.  In addition to the
files under `bookFiles`, every book read from a covenant's `bookFile`
is registered in the catalogue.  A covenant can acquire a book from
the catalogue by reference, using the `book` key:

```yaml
acquired:
  - book: CreoL15Q14
    count: 2
```

The reference is resolved when the saga is loaded, and the possession
is completed with the stats of the catalogue entry.  Books read by
characters (`reads`) are looked up in the character's own possessions
and those of the covenant, as before.

## Jupyter Book

The output is a complete Jupyter Book v2 (MyST MD) project.  In
addition to the markdown pages, `harm` writes a `myst.yml` project file
in the root output directory, with a table of contents covering the
index page, the annals, and every season with its character, covenant,
and library sheets.  The book can be built with `jupyter book build` or
`myst build` run in the output directory.

The `myst.yml` file can be configured from the saga file, using the
optional `myst` key:

```yaml
myst:
  project:
    keywords:
      - Ars Magica
    github: https://github.com/ars-magica/harm
  site:
    template: book-theme
```

Entries under `project` and `site` are merged into the corresponding
sections of `myst.yml`, overriding the keys which harm generates
(`project.id`, `project.title`, `project.toc`, and `site.template`);
any other keys are copied to the top level of `myst.yml`.  See the
`ArM.Types.Myst` module for details and `Data/hibernia.yaml` for an
example.

Hand-written pages, such as descriptions of library books, can be
listed under `libraryFiles` in the saga file.  They are copied verbatim
to the `Library` subdirectory of the output and included in the table
of contents.  Everything else under the output directory is generated
by harm, so the output is self-contained.

## Tests

The test suite is run with `make test` or `cabal test`.  Besides
property tests for the core modules, it includes golden file tests
which run harm on the demo saga (`Data/hibernia.yaml`) and compare
the generated markdown - character, covenant, and library sheets, the
index pages, the annals, and `myst.yml` - against the golden copies
in `test/golden`.

When the output changes, the golden files have to be regenerated and
the diff reviewed:

```sh
HARM_REGENERATE_GOLDEN=1 cabal test
```

