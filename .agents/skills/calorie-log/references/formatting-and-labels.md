# Calorie log formatting and nutrition-label calculation

## Formatting (user-corrected — compact run-on lines are hard to read)
Use this structure every log update:

**Today so far**

**Meal 1**
- Item (portion): X kcal · Yg protein · Zg carb · Wg fat

**Meal 2**
- ...

**Remaining today**
- **N kcal** / 2,350
- **Ng protein** / 100g

**Totals so far**
- X kcal · Yg protein · Zg carb · Wg fat

Group items under their meal heading; do not collapse everything into one-line `Item: ... Remaining: ... Totals: ...` paragraphs.

## Nutrition-label calculation
When the user provides a label (often per 100g):
1. Note the basis (per 100g vs per piece/serving) and packet total weight + piece count if given.
2. Grams per piece = packet weight ÷ piece count (e.g. 90g ÷ 11 rusks ≈ 8.2g each).
3. Portion grams = grams per piece × pieces eaten (e.g. 4 × 8.2g ≈ 33g).
4. Scale every macro linearly: value = (label value per 100g × portion grams ÷ 100), rounded sensibly.
5. Show the label basis and the portion math inline on the item bullet so the estimate is auditable, then continue with the standard Remaining/Totals sections.
