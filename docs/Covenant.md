---
title: Covenant
tags:
  - covenant
  - armchar/domain
---

+ [ ] Library resources  
    + [ ] link books to advancements
    + [ ] check for conflicts
+ [ ]  Joint advancement log (view) 
+ [ ]  Other shared resources 
+ [x]  Finances 
    + [x] Infer income from income sources (possessions with `income`)
    + [x] Infer expenditure from covenfolk
        + [x] Inhabitants: one pound per point;  magi count five points
          each, companions three, specialists two, and grogs, servants,
          teamsters, and labourers one.  The servants needed, one per
          five points of other covenfolk, and the teamsters needed, one
          per ten points less two per labourer, are inferred.
        + [x] Writing materials: one pound per magus and per covenfolk
          with a trade in books (scribe, bookbinder, illuminator).
          Literate covenfolk who do not use letters in their role are
          not charged;  counting Artes Liberales 1+ instead is a
          possible extension.
        + [x] Weapons and armour: one pound per 320 points, a grog's
          standard outfit counting 32 points.  The covenant's armoury
          is counted, not the martial skills of the covenfolk.
        + [x] Laboratories: one pound per laboratory of the covenant
          or its covenfolk.
        + [x] Labourers save one pound each, capped at half the
          provisions.
    + [x] Infer silver spent to costs:  the savings change by income
      less expenditure each Winter, and the accounts are recorded on
      the covenant's Winter advancement.
    + [ ] low maintenance covenfolk
    + [ ] inflation, craftsmen's cost savings, cost savings from magic

+ [x] Vis economy
    + [x] Vis stocks:  possessions with `pawns` of vis per item and
      `count` items of the same Art.
    + [x] Vis sources:  possessions with `yield` pawns per year and
      an art.
    + [x] Automatic harvest:  each year, in the `harvest` season of
      the source, Winter by default, the yield is added to the
      covenant's vis stock of the same Art, a new stock being
      recorded if there is none.  Loose vis, one pawn per item, is
      added to the count of the stock, and vis held in a single
      multi-pawn item to the pawns of the item.
    + [ ] Pay vis to members
+ [ ] Covenant members
	+ [ ] Link by name or ID.
	+ [ ] Validation: check that the character is in game
	+ [x] List members and covenfolk on page
+ [x] The covenant file
    + [x] Three sections only:  concept, pregameAdvancement (the
      design), and futureAdvancement (the in-game advancement), like
      the character file.  The state of the covenant is not
      recorded, but inferred by applying the design to the empty
      covenant and by the in-game advancement:  covenfolk join and
      leave, boons and hooks are taken, traits are changed,
      possessions are acquired and lost, and labs are installed.
    + [x] Design records of a real season, such as the pre-saga
      history, show in the annals;  timeless design records, such
      as the foundation, do not.
+ [ ] Advancement
	+ [ ] Members coming and going
	+ [ ] Books acquired

+ [x] Covenant traits
    + [x] The traits of a covenant are changed by its advancement:
      the design establishes them, the in-game advancement changes
      them, and the score of a change adds to the score the
      covenant has.
    + [ ] Rendering of the covenant traits on the page.
    + [ ] OtherTrait
        + [ ] health
        + [ ] aura
    + [x] VF (hooks and boons):  parsed as boonhook on the covenant
      and on every advancement, merged on advancement, rendered on
      the covenant page, and budget-validated against the rules;
      boons are paid for by hooks, and the budget must balance
      exactly.
    + [x] Prestige infers the reputation of the covenant:  a minor
      boon a reputation of score 3, a major one of score 9, the
      content and the type written in the detail of the boon, and
      each taking for a different group giving its own reputation.
      The reputations render on the covenant page in the style of
      the character sheet.
    + [ ] Reputation growth in play, e.g. one point per noteworthy
      deed, as characters grow theirs.
    + [ ] Boon effects, e.g. Aura on the labs, Wealth on income.
