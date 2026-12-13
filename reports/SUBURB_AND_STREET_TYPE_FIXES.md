# When a quick match fixes the suburb or street type

gnafr matches a clean address straight away. If the address has one small slip
(a wrong postcode, suburb or street type), gnafr fixes it and still matches it
straight away. These results show `match_basis = "deterministic"` and are
accepted without a check.

Checking against Queensland's own address list showed that fixing the
**suburb** or the **street type** sometimes landed on a different property. gnafr
now makes those fixes straight away only when they are safe. The rest are
scored like any other address and offered for a check.
([#34](https://github.com/KyleHaynes/gnafr/issues/34))

## The short version

G-NAF does not have every address. New houses and new estates can be missing.
If you match an address that G-NAF is missing, gnafr can "fix" it into a
different address that has the same number and street name.

So a fix is now taken straight away only when the address you wrote probably
has a slip in it, not when it might just be an address G-NAF lacks:

- **Suburb:** the street you wrote must exist in the suburb you wrote, within
  1 km of the answer.
- **Street type:** the street you wrote, with the type you wrote, must exist in
  the suburb.
- **Postcode:** no change. See [below](#why-postcodes-are-left-alone).

When the check fails, the address goes through normal scoring instead. You
still get the same answer, but it is marked `accept_with_changes` or `review`
instead of `accept`.

## Suburb fixes

A wrong suburb is usually a boundary slip. The street runs through two suburbs,
and the address sits near the line. Those fixes are safe, and gnafr still
accepts them:

| You wrote | gnafr returns | Why it is safe |
|---|---|---|
| 1410 Logan Road, Mount Gravatt | 1410 Logan Road, Mount Gravatt East | Logan Road is in Mount Gravatt, 25 m from the answer |
| 192 Hindes Street, Lota | 192 Hindes Street, Manly West | Hindes Street is in Lota, 38 m from the answer |
| 4 Barter Avenue, Holland Park | 4 Barter Avenue, Holland Park West | Barter Avenue is in Holland Park, 24 m from the answer |

The risky ones jump to the same street in a suburb far away. These were
accepted before. Each one was a different property:

| You wrote | gnafr used to accept | The real property is |
|---|---|---|
| 294 Kilcool Road, Alpha | 294 Kilcool Road, Pine Hill | 9.9 km away. Alpha's stretch of Kilcool Road is 15 km from the answer. |
| 144 Borallon Station Road, Bundamba | 144 Borallon Station Road, Blackstone | 2.8 km away. G-NAF has no Borallon Station Road in Bundamba. |

Both now come back with `status = "matched"` and `action = "review"`, with
`LN:N` in `match_codes` to show the suburb did not agree.

## Street type fixes

When the street you wrote exists in the suburb, a different type is usually a
slip, and gnafr still accepts the fix:

| You wrote | gnafr returns | Why it is safe |
|---|---|---|
| 53 Cayuga Road, Nerang | 53 Cayuga Street, Nerang | Nerang has a Cayuga Road too, 23 m from the answer |
| 97 Holmedale Road, Oxley | 97 Holmedale Street, Oxley | Oxley has a Holmedale Road too, 33 m from the answer |

When the street you wrote does not exist in the suburb at all, it is usually a
new street that G-NAF does not have yet. These were accepted before and were
wrong:

| You wrote | gnafr used to accept | The real property is |
|---|---|---|
| 16 Hydrangea Avenue, Beach Holm | 16 Hydrangea Way, Beach Holm | 2.4 km away, on a new street |
| 78 Gibbings Avenue, Lilywood | 78 Gibbings Court, Lilywood | 310 m away, in a new estate |

Both are now `accept_with_changes`, with `ST:N` in `match_codes` to show the
street type was changed.

A **missing** street type is still filled in straight away, as before:
`12 Hindes, Lota` is accepted as 12 Hindes Street.

## The numbers

From matching about 260,000 addresses from Queensland's property index (the
PLI), written several ways, against G-NAF:

| Fix | Before: right | Before: wrong | Now taken straight away: right | Now taken straight away: wrong |
|---|---|---|---|---|
| Suburb | 1,365 | 408 | 875 | 46 |
| Street type (a type was given) | 195 | 122 | 126 | 6 |
| Postcode (unchanged) | 1,525 | 116 | 1,525 | 116 |

- About 9 in 10 wrong suburb fixes, and almost all wrong street type fixes, are
  no longer accepted.
- Right suburb fixes almost always land on the property itself, within a few
  metres. Wrong ones were usually about 6 km away.

## What it costs

Some right fixes now ask for a check too. About 490 right suburb fixes and 69
right street type fixes now go through scoring. For example, `8 Filmer Lane,
West End` is really 8 Filmer Street, but G-NAF has no Filmer Lane in West End.
It now comes back as `accept_with_changes` instead of `accept`.

That trade is deliberate. A wrong match that is accepted is easy to miss. A
right match that asks for a check costs a moment.

## Why postcodes are left alone

A wrong postcode is the most common slip of all. The wrong postcode fixes look
just like the right ones, so there is no simple test that separates them.
Postcode fixes are still taken straight away.

## What you can do

- Treat `accept_with_changes` as "probably right". Check it when being wrong
  would matter.
- Look at `match_codes`: `LN:N` means the suburb was changed, `ST:N` the street
  type.
- For Queensland, load the PLI. It adds many addresses that G-NAF is missing,
  so they match as written and nothing needs fixing. See
  [Adding PLI.md](../Adding%20PLI.md).
