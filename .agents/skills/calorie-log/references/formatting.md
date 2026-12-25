# Calorie log formatting

Use this exact clean, headed format — the user found the previous dense running-text format hard to read.

## Template

**Added: <items>** (single-meal additions; for a full-day restatement use **Today so far**)

**Meal 1**
- <Item> (<portion>): <kcal> kcal · <P>g protein · <C>g carb · <F>g fat
- <Item> (<portion>): ...

**Meal 2**
- ...

**Remaining today**
- **<remaining> kcal** / 2,350
- **<remaining>g protein** / 100g

**Totals so far**
- <total> kcal · <P>g protein · <C>g carb · <F>g fat

## Rules

- One headed section per meal, one bullet per item — never inline run-on lines.
- After adding items, always show Remaining today (bold remaining kcal + protein) then Totals so far.
- Increment meal numbers for distinct eating occasions in the same day; keep a running day total across messages.

## Label calculation

When the user provides a nutrition label per 100g: convert per-piece by (packet weight ÷ pieces per packet) as grams per piece, scale label kcal/P/C/F by that weight/100, then multiply by pieces eaten. Show the working inline in the item bullet, e.g. `label: 525 kcal · 26g fat · 65g carb · 8g protein per 100g; 90g packet ÷ 11 rusks ≈ 8.2g each, so ~33g for 4`.
