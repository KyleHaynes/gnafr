# Lots without a house number

An address like `LOT 3 RIDGE ROAD` has a lot number but no house number. gnafr
finds these, but it never accepts one without a check. This page explains why,
with real Queensland examples.
([#35](https://github.com/KyleHaynes/gnafr/issues/35))

## The short version

A lot number is only unique within its **plan**. A road can pass through several
plans, and each plan has its own lot 1, lot 2, lot 3 and so on. So
`LOT 3 RIDGE ROAD` can be two or more different properties, sometimes kilometres
apart. The address alone cannot tell you which one is meant.

## Lot and plan

Every piece of land in Queensland has a lot and a plan, written as `lot/plan`,
for example `3/RP617007`. The plan is the survey that created the lot. When a
property has no house number, its address is just the lot and the road:
`LOT 3 PEAK DOWNS HIGHWAY`. The plan is left out, and that is where the trouble
starts.

## Real examples

These come from G-NAF and Queensland's property index (the PLI), December 2026.

**Lot 2 Campbells Road, Punchs Creek.** G-NAF holds one lot 2, on plan
`RP60015`. The PLI holds another lot 2, on plan `RP22800`, about 1.7 km away.
Before this change, gnafr accepted G-NAF's lot 2 without asking, even when the
other one was meant.

**Lot 4 Ashmore Road, Benowa (Gold Coast).** Three properties are lot 4 on this
road:

| Address | Lot/plan | Where it comes from |
|---|---|---|
| LOT 4 ASHMORE ROAD | 4/RP888058 | G-NAF |
| LOT 4 ASHMORE ROAD | 4/RP222145 | PLI, about 2 km from the first |
| 130 ASHMORE ROAD | 4/RP164413 | G-NAF, a house that also sits on a lot 4 |

**Lot 6 Pacific Highway, Springwood.** G-NAF alone holds two: a lot-only
address on `6/RP189829`, and 3384 Pacific Highway on `6/SP219276`, about 800 m
apart.

**Lot 2 Diamantina Developmental Road, Quilpie.** The same label on two plans,
128 km apart. Long outback roads cross many plans.

## How common it is

- In the PLI, 7.8% of lot-only labels are on more than one plan: 9,899 labels
  covering 26,835 addresses.
- G-NAF on its own has 5,443 Queensland lot-only labels on more than one plan.
- For another 8,622 labels, G-NAF and the PLI hold the label on different plans.
  Often G-NAF has only one of them, so a match against G-NAF alone looks
  certain when it is not.
- Those plans are usually about 2 km apart. One in four is more than 5.6 km
  apart, and one in ten more than 14 km.

## What gnafr does now

| What the input matches | `status` | `action` |
|---|---|---|
| One lot-only address with that label | `matched` | `accept_with_changes` |
| The same label on two or more plans | `tied` | `review` |
| A lot-only address and a numbered address on the same lot number | `tied` | `review` |
| Only a numbered address that sits on that lot | `matched` | `accept_with_changes` or `review` |

A lot-only match is never `accept`, not even when the input is written exactly
as G-NAF has it.

An address with a real house number is not affected. `4 ASHMORE ROAD, BENOWA`
is still accepted as number 4.

Here is Campbells Road again, matched with and without the PLI loaded:

```r
gnaf_match("LOT 2 CAMPBELLS ROAD, PUNCHS CREEK QLD 4357", con, max_results = 2)
```

| Database | Result | `legal_parcel_id` | `status` | `action` |
|---|---|---|---|---|
| G-NAF only | LOT 2 CAMPBELLS ROAD (G-NAF) | 2/RP60015 | `matched` | `accept_with_changes` |
| G-NAF and PLI | LOT 2 CAMPBELLS ROAD (G-NAF) | 2/RP60015 | `tied` | `review` |
| | LOT 2 CAMPBELLS ROAD (PLI) | 2/RP22800 | | |

## What you can do

- **Compare the plan.** If your records carry the lot and plan (rates and title
  data often do), check it against the result's `legal_parcel_id` column.
- **See the other candidates.** Use `max_results = 2` or more, or open the
  address in the geocoder app to see the alternatives on a map.
- **Load the PLI** for Queensland addresses. It adds lots that G-NAF is
  missing, so a hidden second lot shows up as a tie instead of looking like a
  sure match. See [Adding PLI.md](../Adding%20PLI.md).
- **Treat `accept_with_changes` as "probably right".** For most lot-only
  addresses there really is only one plan. Check them when being wrong would
  matter.

## A related case: a house number that is really a lot

Rural addresses are often written without the word "Lot", so `5 TOBACCO ROAD`
may mean `LOT 5 TOBACCO ROAD`. If the road has a real number 5, gnafr takes that
one. If it only has a lot 5, gnafr offers the lot for a check instead of
accepting it. ([#36](https://github.com/KyleHaynes/gnafr/issues/36))
