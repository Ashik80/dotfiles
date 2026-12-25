# GSAP vs PIL for promo cards

Your current coded-animation promos (`~/promo-standard/make_scenes.py`) draw hook/CTA/closing cards with PIL: for every frame, code manually calculates position, opacity, blur, etc. Smooth motion requires hand-written easing maths and tends to look stiff.

GSAP (JavaScript animation library in-browser) instead animates elements on a timeline: e.g. fade headline up over 1.2s, stagger letters, sweep shine across gold text. GSAP does easing in-between maths automatically. Scene code is usually shorter.

For Spondora promos:
- Keep live-template section as Playwright browser capture unchanged.
- GSAP replaces only PIL-drawn hook, CTA, and closing cards (~20s of video).
- Step frame-by-frame with `timeline.seek(t)` to fit existing 30fps screenshot capture.
- Browser shapes Bangla text correctly for free; PIL subtitle code needed special conjunct handling.
- Both are free/local; cost difference is only model tokens writing the code.

## Cost (EN+BN pair, based on real 22 Dec session: ~237k input, 13.1M cached, 111k output at Opus $4/$0.20 cached/$20 per M)
- All-Opus end-to-end: ~$5.80 (realistically $4-9 with iterations)
- Opus planner + frame reviewer, cheap model codes/renders: ~$0.60-1.00 Opus + ~$0.15 coder

Recommendation: spend Opus once to upgrade reusable pipeline (better animated cards), then cheap model reuses it per template. Opus helps motion choices and frame review (subtitle overlap, pacing, CTA readability) and reduces broken renders; it does not raise ceiling from same capture/ffmpeg/voice/assets, and model sees sampled screenshots not actual motion feel.
