# Calorie log format and Bangladeshi food estimates

## Required readable format

User found dense contiguous logging hard to read. Always use:

```markdown
**Added: <item(s)>**

- Item (portion): X kcal · Yg protein · Zg carb · Wg fat

**Remaining today**
- **R kcal** / 2,350
- **Pg protein** / 100g

**Totals so far**
- T kcal · Pg protein · Cg carb · Fg fat
```

For a reformat/full-day view, group items under `**Meal 1**`, `**Meal 2**`, etc., with one bullet per item, then the same Remaining/Totals sections. Show negative remaining as-is when over goal.

## Showing work from a nutrition label

When user provides a label/photo: state per-100g values, piece/packet weight math, and resulting portion macros briefly on the item bullet. Example method: label 525 kcal/26g fat/65g carb/8g protein per 100g; 90g packet ÷ 11 rusks ≈ 8.2g each; 4 rusks ≈ 33g → scale all macros by portion weight/100.

## Reusable approximate estimates (adjust to pictured portion)

- Rotis (2): 150 kcal · 4g protein · 28g carb · 2g fat
- Aloo vaji (~150g bowl): 200 kcal · 3g protein · 30g carb · 8g fat
- Milk tea (1 cup with sugar): 75 kcal · 2g protein · 12g carb · 2g fat
- Rice (~200g cooked): 260 kcal · 5g protein · 56g carb · 1g fat; ~180g: 240 kcal · 5g protein · 52g carb · 1g fat
- Shaak (~100g cooked): 70 kcal · 3g protein · 6g carb · 4g fat; ~90g: 60 kcal · 3g protein · 5g carb · 4g fat
- Sim aloo (~150g): 130 kcal · 4g protein · 18g carb · 5g fat; ~140g: 120 kcal · 4g protein · 17g carb · 5g fat
- Shing mach with aloo (~120g fish + ~80g potato): 260 kcal · 21g protein · 12g carb · 13g fat; ~115g fish + ~80g potato: 250 kcal · 20g protein · 12g carb · 12g fat
- Instant noodles (1 pack): 370 kcal · 8g protein · 49g carb · 15g fat
- Peanut biscuits (4, ~20g each): 300 kcal · 6g protein · 36g carb · 16g fat
- Ghee toast/rusk (4, ~33g, from label above): 172 kcal · 3g protein · 21g carb · 9g fat
