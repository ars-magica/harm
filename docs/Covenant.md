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
+ [ ] Advancement
	+ [ ] Members coming and going
	+ [ ] Books acquired

+ [ ] Covenant traits
    + [ ] OtherTrait
        + [ ] health
        + [ ] aura
    + [x] VF (hooks and boons):  parsed as boonhook on the covenant
      and on every advancement, merged on advancement, rendered on
      the covenant page, and budget-validated against the rules;
      boons are paid for by hooks, and the budget must balance
      exactly.
    + [ ] Boon effects, e.g. Aura on the labs, Wealth on income.
    + [ ] Reputation ?
