---
name: wedding-promo-coded-animation
description: "Make/cost Spondora wedding promo videos via coded animation (no AI video generation): Playwright frame-by-frame capture of the live template, Python-coded animated hook/CTA cards, free edge-tts voiceover, ffmpeg assembly. Use when the user asks about coded-animation promos, promo cost in Claude/Opus, whether Opus improves such videos, or reusing ~/promo-standard/."
---

# Wedding promo — coded animation (not AI video gen)

## Clarify first
- `coded animation` = browser/ffmpeg rendering, free at render time; cost is only model tokens for writing/fixing code and reviewing frames. Do not quote per-second AI-video-generation prices for this.
- If the user wants generated video instead, use the existing `wedding-promo-video` skill (text-free B-roll library + overlay real screenshot/text).

## Existing pipeline (`~/promo-standard/`, made 22 Dec 2026)
1. Playwright frame-by-frame capture of the live invite template.
2. Python-coded animated hook/CTA cards (plain drawing e.g. PIL).
3. Free edge-tts voiceover (EN and BN variants).
4. ffmpeg assembly (capture + cards + voice + music/subtitles).

Check this folder/session for the real prior parameters before estimating or rebuilding; reuse and upgrade the pipeline rather than starting over.

## Cost estimation (Opus 5.6 prices, Dec 2026: $4/M input, $0.20/M cached input, $20/M output)
- Prior EN+BN pair session usage: ~237k input, 13.1M cached input, 111k output tokens.
- All-Opus end to end: ~$5.80 for the pair (realistically $4–9 with iterations).
- Opus as planner + frame reviewer, cheap model codes/renders: ~$0.60–1.00 Opus + ~$0.15 coder per pair.
- Formula: cost = input×$4/M + cached×$0.20/M + output×$20/M. State the token basis and iteration range, not false precision.

## Will a stronger model make it more attractive?
Somewhat, not magically:
- Helps: motion choices in coded cards (easing, fades, spacing, typography), frame-by-frame review (subtitle overlap, dead pacing, unreadable CTA), fewer broken renders/wasted iterations.
- Does not change: capture, ffmpeg, free voice, template assets, music — same visual ceiling. The model sees sampled screenshots, not actual motion feel.
- Most of the pipeline (capture, subtitles, loudness) is routine; a cheap model is already fine there.

## Recommended spend
- Do not pay Opus end-to-end per video. Spend Opus once to upgrade the reusable pipeline (e.g. better animated cards — GSAP instead of plain PIL drawing), then let a cheap model reuse it per template (~$1 per EN/BN pair vs ~$6).

## QA
- Review sampled frames for subtitle overlap, CTA readability, pacing/dead frames.
- Remember sampled frames cannot judge motion feel — flag that limitation when promising quality gains.
