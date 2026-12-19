# con-lang-gen: design document

Last updated: 2026-12-19

## Purpose and goals

con-lang-gen turns one seed into a fictional language family and a typeset PDF describing it, written as if by an English-speaking linguist who studied that family. The family has a proto-language, its daughters, and their daughters. Every form in the pamphlet comes from a mechanical, logged simulation, so the history it tells can be checked against the data.

**Principles**

- **Mechanical, not decorative.** Languages change only through explicit rules: sound laws, analogy, grammaticalization, borrowing. Every change is recorded with its conditions and examples.
- **Explainable.** Every claim in the pamphlet traces back to a fact in the generated data. Prose may vary; facts may not.
- **Reproducible.** The same seed and version produce the same family and the same pamphlet. The optional LLM polish is the one exception, and it is clearly marked.
- **Plausible over exhaustive.** Choices follow typological frequencies, so the output looks like real languages, not a catalogue of every possibility.
- **An academic voice in English.** The pamphlet reads like a grammar sketch or a historical-linguistics monograph, with tables, glossed examples, trees, and a bibliography.

**Non-goals**

- Rich worldbuilding. The world exists only to motivate splits, contact, and rates of change.
- Perfect typological coverage. Rare phenomena can come later.
- An interactive app. The output is a PDF plus the data behind it.

## The pamphlet

The deliverable is a LaTeX monograph of roughly 40–120 pages, titled something like *The Varn Languages: A Comparative and Historical Sketch*. Its structure is fixed and its contents are generated. Language names and section titles here are placeholders.

1. **Front matter.** Title page, fictional author and affiliation, preface, abbreviations list (Leipzig glossing abbreviations), conventions (IPA, romanization, the asterisk for reconstructed forms).
2. **Introduction.**
   1. The speakers and their world: a one-page summary with a map.
   2. The family tree, with dates of the splits.
   3. Sources and prior scholarship (fictional, cited).
3. **Proto-Varn.** A full grammar sketch:
   1. Phonology: consonant and vowel charts, allophony, stress and tone.
   2. Phonotactics: syllable templates, permitted clusters.
   3. Morphology: inflectional paradigms, derivation, compounding.
   4. Syntax: word order, parameters, syntax trees of complex sentences.
   5. Glossed example sentences with free translations.
   6. Core lexicon by semantic field.
4. **Historical phonology.** For each branch, the ordered sound laws with environment, examples and relative chronology. Includes chain-shift diagrams and before/after vowel charts.
5. **One chapter per descendant**, nested as the tree nests:
   1. What changed from its parent: sound laws, grammar changes, lexical replacements, loans.
   2. A full synchronic sketch, in the same structure as Proto-Varn.
   3. Its writing system, set in its own generated font.
6. **Comparative appendix.**
   1. Cognate sets across the modern languages.
   2. Sound-correspondence tables.
   3. A Swadesh-list comparison.
   4. One parallel text in every language.
7. **Back matter.** Bibliography, index of forms.

**Artifacts and how they are typeset**

| Artifact | Example | LaTeX approach |
| --- | --- | --- |
| Phoneme charts | IPA consonant grid, vowel trapezoid | `tabularray`; TikZ for the vowel space |
| Paradigm tables | Noun case × number | `tabularray`, with romanization and IPA |
| Glossed examples | Three-line interlinear gloss with translation | `expex` (or `gb4e` + `cgloss4e`) |
| Syntax trees | Phrase-structure trees of example sentences | `forest` |
| Family tree | Splits plotted against a time axis | `forest` or TikZ |
| Sound laws | \*p > f / V\_V, with examples | Custom macro; `tabularray` for the chronology |
| Chain shifts | Arrows across the vowel space | TikZ over the vowel chart |
| Charts | Inventory sizes, lexical retention by branch | `pgfplots` |
| Map | Regions and migration routes | TikZ from world-seed coordinates |
| Native script | Running text and glyph charts | Generated OTF fonts through `fontspec` |

It is built with LuaLaTeX, because it needs `fontspec`, Unicode IPA and generated fonts.

## System overview

One seed drives a pure simulation, the engine, that writes everything it decides into a single JSON family record. A separate publisher turns that record into the PDF. Nothing in the publisher makes a linguistic decision.

```mermaid
flowchart LR
  subgraph Engine["Engine (Rattle, or Haskell)"]
    W["World seed<br/>regions, peoples, dated events"] --> P["Proto-language<br/>phonology, grammar, lexicon, syntax"]
    P --> D["Diachronic engine<br/>sound laws, grammar, lexical change;<br/>one run per edge"]
    D --> A["Analysis<br/>cognate sets, correspondences,<br/>reconstruction check"]
  end
  A --> R[("Family record (JSON)<br/>versioned schema, the only contract")]
  subgraph Publisher["Publisher (Python)"]
    T["Templates<br/>prose, tables, glosses, trees"] -.-> L["LLM polish (optional)<br/>facts must survive"]
    L -.-> X["LuaLaTeX build<br/>fontspec, forest, expex, Biber"]
    T --> X
    F["Font builder<br/>fontTools: one OTF per script"] --> X
    X --> PDF["PDF pamphlet<br/>plus the record and build log"]
  end
  R --> T
  R --> F
```

The diachronic engine runs once per edge of the family tree, epoch by epoch, so a three-generation family runs it once for every parent–daughter pair. The dashed path is optional.

## World seed

The world is a small event timeline over a region graph. Its only job is to tell the diachronic engine when languages split, who meets whom, and how fast each one changes. It holds about a page of facts, enough for the introduction and the map.

**What is generated**

- **Regions.** 6–20 nodes, each with a terrain (coast, steppe, forest, mountain, river valley, island) and adjacency edges marked as easy or hard to cross.
- **Peoples.** One people speaks each language node. Each has a home region, a size class (band, tribe, chiefdom, state) and a subsistence mode (forager, herder, farmer, trader).
- **Events.** A dated list: migration, split, contact, conquest or prestige shift, isolation, literacy adopted.
- **Eras.** Absolute dates in years before the present, used to space the family tree and to set how many change steps each branch gets.

**How events drive the language simulation**

| World event | Effect on languages |
| --- | --- |
| Migration and split | A new daughter node, with change steps proportional to elapsed time |
| Long isolation (island, mountain valley) | Higher rate of internal change; archaisms more likely to survive |
| Contact between neighbours | Loanwords in culturally weighted semantic fields; areal features may spread (for example tone or a word order) |
| Conquest or prestige | Heavy borrowing from the prestige language; possible simplification of the dominated language's morphology |
| Literacy | A writing system is created or borrowed; its spelling then freezes while pronunciation keeps changing |
| New terrain or subsistence | Vocabulary gains and losses, such as words for sea and boats, or herding terms |

**Culture, lightly.** Subsistence mode and terrain weight the lexicon: herders get rich livestock terms, coastal peoples get fish and boat words. Culture also supplies flavour for example sentences and the parallel text. Nothing deeper is planned. The pamphlet treats culture as background, the way a real historical grammar does.

## Proto-language generation

The proto-language is generated once, layer by layer, and each layer is constrained by the ones before it. The current code's biggest weakness is inventories far larger than real languages have. The fix is to weight every choice by typological frequency, so a typical language has 15–30 consonants and 5–7 vowels.

**Phonology**

- Segments are bundles of distinctive features (place, manner, voicing, airstream, height, backness, rounding, length, nasality). Every segment and every rule works on features, never on symbols.
- Inventories grow from a core (stops at three places, two nasals, five vowels) by adding contrasts with frequency weights. One example: voicing on stops 0.6, ejectives 0.05.
- Symmetry rules fill gaps: a series is adopted at most places of articulation, not just one.
- Suprasegmentals: a stress rule (fixed, weight-sensitive or lexical) or a tone system, rarely both.
- Allophony is an ordered rule set mapping underlying to surface forms, such as intervocalic lenition or vowel reduction in unstressed syllables. These are the same rule type the diachronic engine uses.

**Phonotactics**

- Syllable templates (such as (C)(C)V(C)), plus a sonority scale and a minimum sonority distance, decide which clusters are allowed.
- Every generated form must pass these checks. The check is reused to repair forms after sound change.

**Morphology**

- Morphological type (isolating, agglutinating, fusional, templatic) is a top-level parameter. It drives how grammatical categories are expressed.
- Categories and their values come from the existing `raw/grammatical categories/` data: case, number, gender, tense, aspect, mood, evidentiality and so on.
- Exponents are affixes, particles, stem changes, tone or reduplication. Paradigms are generated in full, with optional irregular forms for the most frequent stems.
- Derivation and compounding are rule sets with English glosses, such as AGENT-of-verb or DIMINUTIVE.

**Lexicon**

- Meanings come from a concept list grouped by semantic field. The core is the Swadesh 207 list, then an extended list of about 1,000 concepts.
- Roots are generated with a Zipf-weighted choice of syllable shapes, so frequent words are shorter.
- Some meanings are expressed by derivation or compounding instead of a root. The choice is recorded, because it is good material for the pamphlet's etymologies.
- Colour terms and number systems follow typological hierarchies: Berlin–Kay stages, and number bases of 10, 20, 5+20 and so on.

**Syntax**

- A parameter set covers basic word order, head direction per phrase type, alignment (accusative, ergative, split), pro-drop, adjective and genitive order, relative-clause strategy, question formation, and the position of negation.
- Example sentences are built from semantic templates (agent, action, patient, plus modifiers) through a phrase-structure generator. The output is a tree, a surface string, an interlinear gloss and an English translation, all from the same structure.
- Complex sentences (relative clauses, embedded clauses, questions, coordination) are templates too, so the pamphlet can show the interesting syntax deliberately rather than by chance.

## Diachronic engine

The diachronic engine is the heart of the program. It turns a parent language into a daughter by applying an ordered series of change events, and it logs every event with enough detail to write the history chapters from the log alone. Each tree edge is a sequence of epochs, and each epoch applies a handful of changes drawn from weighted catalogues.

**Sound change**

- A sound law is a feature-matrix rewrite, `A → B / X _ Y`. A, X and Y are partial feature bundles or boundaries (#, σ), and B is a feature delta, so assimilation ("take the place of the following consonant") can be expressed. The current rule type, `Rule` in `src/Data/Soundchange.hs`, already has this shape but can't refer to its environment's features.
- Supported operations: feature change (lenition, fortition, voicing, palatalization, assimilation, umlaut), deletion (apocope, syncope, cluster simplification), insertion (epenthesis, prothesis), metathesis, merger, split (phonologized allophony), and tonogenesis from lost codas or voicing.
- Laws are drawn from a catalogue of attested change types with weights and preconditions. For example, palatalization of velars before front vowels only fires if the language has front vowels and velars. This keeps the output natural, unlike the current random feature swaps.
- **Chain shifts** are a compound event. A push or pull chain moves several vowels or consonants in one direction across the vowel or consonant space, avoiding mergers. The existing `Morph/VowelShift.hs` idea becomes a proper event type.
- Laws apply in order, and the order is the relative chronology. The engine records feeding and bleeding between laws, so the pamphlet can say "\*k > c before \*i must precede the loss of final \*-i".
- After each epoch, a repair step rebuilds the inventory, phonotactics and syllabification from the actual forms.

**Grammatical change**

- **Grammaticalization paths.** For example, a verb "go" becomes a future marker, a demonstrative becomes a definite article, a noun "back" becomes an adposition and then a case suffix. They run from a catalogue of known clines, using the lexicon's own words.
- **Erosion.** Sound change wears down affixes. When case endings merge, the engine can shift to fixed word order or adpositions to keep contrasts.
- **Analogical levelling** of irregular paradigms, more often in less frequent words.
- **Word-order drift**, constrained by harmonic correlations: OV goes with postpositions, VO with prepositions.

**Lexical change**

- Replacement at a rate weighted by meaning stability. Core vocabulary changes slowly, which produces realistic cognate-retention curves.
- Semantic shift along attested paths: "to grasp" becomes "to understand", "dog" becomes "animal".
- Borrowing from contact languages, adapted to the borrower's phonology, so a loanword is visibly different from the inherited word.
- New coinages by the language's own derivation rules.

**The change log**

Every event is a record: its type, the rule, epoch and date, the trigger (internal or a world event), every affected lexeme with its before and after forms, and any interactions with other laws. The history chapters, correspondence tables and etymologies are written from these records, never by re-deriving them.

**Invariants (verification targets)**

- Sound-law application is total and deterministic over every well-formed word.
- The inventory after an epoch is exactly the set of segments that occur in the forms.
- Every lexeme's history is a complete chain from the proto form to the modern form, and replaying the log reproduces the daughter exactly.

## Writing systems and fonts

Each literate language gets a generated script, built into a real OpenType font, so native text typesets in LaTeX like any other font. Scripts descend along the family tree the way languages do.

**Script design**

- Script type is chosen to fit the phonology and morphology. Examples: an abjad for a templatic (root-and-pattern) language, a syllabary for a language with few syllable types, an abugida, an alphabet, or a logographic system for an isolating language with few affixes.
- Glyphs come from a stroke grammar. A script has a "hand": a small set of stroke primitives (lines, arcs, hooks, dots), a stroke weight and a typical structure. Glyphs combine primitives under that hand's rules, so the set looks like one script. This continues the radical-based idea in `src/Gen/Grapheme.hs`, which composes characters from a few shared radicals.
- Distinctiveness checks reject glyphs too similar to an existing one, using a raster distance.
- Spelling rules map phonemes to graphemes, including digraphs, diacritics for features like length or tone, and abugida vowel marks.

**Font build**

- Glyph outlines are produced as vector paths and assembled into an OTF font with fontTools (Python).
- Codepoints come from the Unicode Private Use Area, one block per script.
- OpenType features: GSUB for ligatures and contextual forms, GPOS mark positioning for diacritics and abugida vowel signs. Kerning is optional.
- Each font is licensed the same way as the pamphlet and embedded in the PDF.

**Script evolution**

When a daughter inherits writing, its script mutates along the edge: glyphs simplify, strokes merge, letters split for new phonemes, and unused letters drop. A daughter may instead borrow a neighbour's script. Spelling freezes at the moment of literacy, so later sound changes produce historical spellings, which the pamphlet can discuss.

**In the pamphlet**

- A glyph chart per script, with romanization and IPA.
- Example sentences shown in native script above the transliteration.
- A figure of the script family tree showing how glyphs evolved.

## Document generation

The publisher turns the family record into LaTeX in two layers. Deterministic templates always produce a complete, correct pamphlet; an optional LLM pass can then polish the prose without touching any fact.

**Templates**

- The document skeleton and every table, gloss and tree are Jinja2 templates. LaTeX-safe delimiters (`((* *))` and `((( )))`) avoid clashes with braces.
- Prose comes from sentence templates with variants, chosen by the seed so the pamphlet doesn't repeat itself. For example: "Proto-Varn \*p became *f* between vowels in all Eastern languages" or "Intervocalic \*p is uniformly reflected as *f* in the Eastern branch".
- Templates use academic conventions: hedging ("probably", "the evidence suggests") where the data is ambiguous, cross-references to sections and examples, and footnotes citing the fictional literature.
- A fictional scholarly apparatus (prior researchers, competing hypotheses about a subgroup, a bibliography) is generated from the change log. For example, an unusual sound law can be presented as "first identified by" a fictional author.

**The optional LLM polish pass**

- Off by default. When on, the Claude API rewrites prose paragraph by paragraph for flow and variety. Tables, glosses, trees and forms are never sent for rewriting.
- **Facts are frozen.** Every form, number, gloss and reference in a paragraph is tagged before rewriting. After rewriting, the publisher checks that each tag survived unchanged, and falls back to the template paragraph if not.
- Results are cached by a hash of the input paragraph, so rebuilding is cheap and repeatable once polished.
- The colophon states that the prose was machine-polished, and which model did it.

**Reconstruction voice**

The pamphlet is written as if the author worked backwards, from the modern languages to the proto-language, even though the program works forwards. Proto forms carry asterisks, and the comparative appendix presents correspondences as evidence for them. An optional check runs a simple comparative reconstruction over the daughters and reports where the "author" would have got the proto-language wrong. Those mismatches can become footnotes about uncertain reconstructions.

**Build**

The publisher writes `.tex` files, fonts and figures into one build folder, runs LuaLaTeX and Biber, and produces the PDF. The family record and the build log are kept beside it.

## Data model and architecture

The program splits into an **engine**, which simulates the family and writes one JSON family record, and a **publisher**, which reads that record and builds the PDF. The record is the only contract between them, so each side can be rewritten, or written in a different language, without touching the other.

**Core types (engine)**

| Type | Holds |
| --- | --- |
| `FeatureBundle` | A partial map from feature to value; used for segments, rule targets and environments |
| `Segment` | A full feature bundle, plus its IPA and romanization |
| `Syllable`, `Word` | Onset, nucleus and coda; tone and stress; morpheme boundaries |
| `Morpheme`, `Lexeme` | Form, meaning, category, etymology pointer (inherited, derived, borrowed, coined) |
| `Paradigm` | Category values × forms for one lexeme |
| `Grammar` | Morphological type, syntax parameters, category inventory, exponence |
| `SoundLaw` | `A → B / X _ Y`, plus its catalogue type and conditions |
| `ChangeEvent` | One logged change: kind, rule, epoch, trigger, affected forms, interactions |
| `Language` | Inventory, phonotactics, grammar, lexicon, script; built from records with named fields, not the current 23-field positional constructor |
| `LanguageNode` | A language, its parent edge (the list of `ChangeEvent`s), and its children |
| `World` | Regions, peoples, events, eras |
| `FamilyRecord` | The seed, engine version, world, root node, and analysis results (cognate sets, correspondences) |

**Family record.** Versioned JSON with a published JSON Schema. Small families (about 1–5 MB) stay readable in a diff, which makes golden tests practical.

**Randomness.** One seed, split into independent streams per subsystem (phonology, lexicon, sound change for each edge, and so on) by hashing the seed with the subsystem's name. Changing one generator then doesn't reshuffle every other result. Every random choice goes through a small helper library (weighted choice, sampling without replacement, Zipf), with tests for each distribution. Those are the functions the recent LLM migration got wrong.

**Configuration.** Weights, catalogues (sound changes, grammaticalization paths, semantic shifts) and concept lists live in TOML or plain data files under `data/`, so tuning needs no recompiling.

**Repository layout**

- `engine/`: the simulation.
- `publisher/`: Python templates, font builder, LLM pass, build script.
- `data/`: catalogues, concept lists, grammatical categories (moved from `raw/`).
- `schema/`: the family-record JSON Schema.
- `docs/`: this document.
- `golden/`: seeds and expected outputs.

**Implementation languages**

- **Publisher: Python.** It has the best ecosystem for this layer: Jinja2, fontTools, the Anthropic SDK, and easy process control for LuaLaTeX.
- **Engine: Rattle, as an experiment.** [Rattle](https://github.com/anthropics/rattle) is Anthropic's research language: Rust-like, dependently typed, with `requires`/`ensures` contracts proven down to the executable. The engine is a good fit: pure, deterministic, with invariants worth proving (see the diachronic engine's verification targets).
- **The costs of Rattle.**
  - It runs only on x86-64 Linux, so it needs WSL2 on this Windows machine.
  - It needs 16 GiB RAM (fine with 64 GB here) and about 10 GB of disk. Free space is tight: about 3 GB on C: and 7.9 GB on D:.
  - Building from source takes 4–6 hours on 12 cores; on this 4-core i5-6600K, likely much longer.
  - It is a research preview that isn't maintained. It has no package manager and can't start processes, so it couldn't run LaTeX or the font tools in any case.
- **Fallback: Haskell.** If the Rattle spike (milestone M0) fails its criteria, the engine is written in Haskell, reusing the current code's types and generators. Because the record is the contract, switching later is still possible.

## Testing and validation

Three kinds of tests guard the project: golden seeds catch any unintended change, property tests catch broken logic, and linguistic sanity checks catch output that is valid but implausible. The recent migration slipped in silent logic changes, and these tests exist so that can't happen again.

- **Golden seeds.** About 10 fixed seeds, with their family records and rendered `.tex` checked in under `golden/`. Any diff fails the test until it is reviewed and accepted. Intended changes update the snapshots in the same commit.
- **Distribution tests.** Each random helper (weighted choice, sampling without replacement, Zipf, triangular) is sampled many times and compared against its expected distribution.
- **Property tests.**
  - Every generated and every evolved form satisfies its language's phonotactics.
  - Replaying a node's change log from its parent reproduces the node exactly.
  - Every segment in the inventory occurs in some form, and every occurring segment is in the inventory.
  - Applying a sound law is deterministic, and applying it twice changes nothing more unless the law can feed itself.
  - The record validates against its JSON Schema.
- **Linguistic sanity checks.** Run over a batch of seeds and reported, not failed:
  - Inventory sizes compared with typological norms (WALS ranges).
  - Cognate retention per millennium in the expected range.
  - Correspondence tables that recover the sound laws: a simple comparative reconstruction should get most proto-segments right.
- **Build check.** The golden pamphlets compile with LuaLaTeX in CI, with no undefined references and no missing glyphs.
- **Rattle proofs.** If the engine is written in Rattle, the invariants above become contracts and are proven rather than only tested.

## Relationship to current code

The current Haskell program (about 6,400 lines) already generates a family tree with phonology, inflection, roots, parse trees, glyphs and a rough LaTeX report, so the overhaul reuses its ideas and data far more than its structure.

| Current code | Decision | Why |
| --- | --- | --- |
| `src/Data/Phoneme.hs`, `src/Out/IPA.hs` | Port | The feature types and IPA mapping are sound; they become `FeatureBundle` and `Segment` |
| `raw/grammatical categories/`, `raw/meanings/` | Keep, move to `data/` | Curated category systems and about 900 meanings; converted from Haskell `Read` syntax to TOML |
| `src/Data/Grammar.hs` | Port and extend | Its parameters become part of the syntax parameter set |
| `src/Data/Soundchange.hs`, `src/Morph/Phonology.hs` | Rewrite | Keep the rule notation; replace random feature swaps with the weighted catalogue, and add environment-referencing changes |
| `src/Gen/Phonology.hs`, `src/Gen/Phonotactics.hs` | Rewrite | Keep the sonority approach; add typological weights so inventories shrink to realistic sizes |
| `src/Gen/Inflection.hs`, `src/Gen/Morpheme.hs` | Port | The fusional/agglutinative choice and the exponent systems carry over |
| `src/Gen/ParseTree.hs`, `src/Latex/Sentence.hs` | Rewrite | The README already calls the parse tree generator a mess; keep the gloss/romanization/IPA lines idea |
| `src/Gen/Grapheme.hs` | Port the idea | Radical-based glyph composition becomes the stroke grammar for fonts |
| `src/Latex/` | Replace | Its structure ideas move into Jinja templates in the publisher |
| `src/Out/` (HTML output) | Drop | The PDF is the product |
| `src/MinProg.hs`, `src/Gen/Meaning.hs`, `src/Morph/VowelShift.hs` | Drop or fold in | Dead code outside the build; the vowel-shift and colour/number-system ideas move into the new engine |
| `src/Data/Language.hs` | Replace | The 23-field positional records become named, nested records |

The current program stays on master until the new engine's milestone M2 produces a better pamphlet.

## Roadmap

The work runs in eight milestones, and every one ends with a buildable pamphlet, so the project is useful at each step. M0 settles the engine language before any engine code is written.

```mermaid
flowchart LR
  M0["M0 Rattle spike<br/>WSL2 and toolchain,<br/>toy sound-law applier<br/>with one proof"] --> G{"go/no-go:<br/>Rattle or Haskell"}
  G --> M1["M1 Proto-language<br/>engine core, record,<br/>skeleton pamphlet"]
  M1 --> M2["M2 Sound change<br/>laws, change log,<br/>one daughter, history chapter"]
  M2 --> M3["M3 Family tree<br/>multi-generation, cognate sets,<br/>correspondences"]
  M3 --> M4["M4 Syntax<br/>trees, glossed examples,<br/>complex sentences"]
  M4 --> M5["M5 Scripts<br/>stroke grammar, OTF fonts,<br/>script evolution"]
  M5 --> M6["M6 World seed<br/>events drive splits,<br/>contact and loans, map"]
  M6 --> M7["M7 LLM polish<br/>optional prose pass,<br/>fact checks, cache"]
```

M1–M3 build the core claim of the project: a proto-language, mechanical change, and a family whose history can be read back out of its data. M4–M7 add depth and polish, and can be reordered.

## Open questions

- [ ] **Rattle go/no-go.** Proposed criteria for M0: the toolchain builds on this machine within a weekend, and a toy sound-law applier compiles with one proven invariant. Is that the right bar, and is about 10 GB on D: acceptable?
- [ ] **Reconstruction depth.** Should the "author" only present the true proto-language, or run a real comparative reconstruction and discuss where it differs from the truth?
- [ ] **Concept list source.** A curated list of about 1,000 concepts (simpler), or WordNet, with hypernyms filling gaps (as the README proposes)?
- [ ] **Pamphlet size.** How many descendants and generations by default? A target of about 6–10 modern languages keeps the PDF under 120 pages.
- [ ] **Licensing of output.** What licence do generated pamphlets and fonts carry? The SIL Open Font License is one choice for the fonts.
- [ ] **The LLM pass.** Which model, and what budget per pamphlet?
