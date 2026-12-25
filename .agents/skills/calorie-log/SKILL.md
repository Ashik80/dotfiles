---
name: calorie-log
description: "Log meals/food items and maintain a running daily calorie/macro total. Use when the user says 'log X', 'starting calorie log', names foods/meals/snacks/drinks, or asks remaining calories/protein."
---

# Calorie Log

Goal: ~2,350 kcal/day, ~100g protein/day.

## Workflow
1. Treat terse food entries (e.g. 'Log sandwich', 'Noodles with 1 egg') as additions to today's log; do not restart unless user says starting a new log/day.
2. Maintain running totals across turns in the session: kcal, protein, carb, fat. Compute remaining = goal - totals for calories and protein.
3. For each addition, use this cleaner meal-grouped format with blank lines between sections (user found the previous Added/Remaining/Totals inline format hard to read):
   - `**Today so far**` heading
   - Group items by meal: `**Meal 1**`, `**Meal 2**`, etc. (a new batch of items = next meal number; keep earlier meals listed)
   - Under each meal, per-item bullets: `- <item> (<portion>): <kcal> kcal · <p>g protein · <c>g carb · <f>g fat`
   - `**Remaining today**` heading, then two bullets with bold remaining numbers: `- **<kcal left> kcal** / 2,350` and `- **<protein left>g protein** / 100g`
   - `**Totals so far**` heading, then one bullet: `- <kcal> kcal · <p>g protein · <c>g carb · <f>g fat`
4. Keep it concise. No extra advice, questions, or meal planning unless asked.
5. Estimate portions from pictures/descriptions when given; state assumed portion in parentheses.

## Default estimates (reuse unless portion differs)
- Khichuri, bhuna, ~300g cooked: 430 kcal · 13g protein · 69g carb · 13g fat
- Fried egg, 1: 95 kcal · 6g protein · 1g carb · 7g fat
- Jolpai er achar, ~1 tbsp: 40 kcal · 0g protein · 4g carb · 3g fat
- Milk tea, 1 cup with sugar: 75 kcal · 2g protein · 12g carb · 2g fat
- Banana, 1 medium: 120 kcal · 1g protein · 31g carb · 0g fat
- Red grapes, 5: 35 kcal · 0g protein · 9g carb · 0g fat
- Mandarin segments, ~7: 35 kcal · 1g protein · 8g carb · 0g fat
- Chicken sandwich (roll pictured): bread roll 190 kcal · 6g protein · 36g carb · 3g fat; chicken-mayo/lettuce/cheese filling 170 kcal · 13g protein · 4g carb · 11g fat
- Almonds, 8: 55 kcal · 2g protein · 2g carb · 5g fat
- Golden raisins, ~20g: 60 kcal · 1g protein · 16g carb · 0g fat
- Pumpkin seeds, ~15g: 85 kcal · 4g protein · 2g carb · 7g fat
- Instant noodles, 1 pack: 370 kcal · 8g protein · 49g carb · 15g fat
- Rotis, 2: 150 kcal · 4g protein · 28g carb · 2g fat
- Aloo vaji, ~150g: 200 kcal · 3g protein · 30g carb · 8g fat
- Rice, ~200g cooked: 260 kcal · 5g protein · 56g carb · 1g fat
- Shaak, ~100g cooked: 70 kcal · 3g protein · 6g carb · 4g fat
- Sim aloo, ~150g: 130 kcal · 4g protein · 18g carb · 5g fat
- Shing mach with aloo, ~120g fish + ~80g potato: 260 kcal · 21g protein · 12g carb · 13g fat

## Verification
- Before replying, re-add the new item to prior totals and check remaining = goal - total for both calories and protein.
- Do not carry totals across days; new 'starting calorie log' resets to zero.
