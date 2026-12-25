# Own-voice promo workflow (replaces AI edge-tts voice)

Use when the user records the promo script themselves (phone recorder, mp3/wav/m4a) instead of AI voiceover.

## Input to request
- Audio file(s). One continuous take works; separate lines or ~1s pauses between lines give near-perfect subtitle timing.
- Script text too (helps accuracy for Bangla words/names like "Spondora"); transcription from audio alone is the fallback.
- Note any misspoken/ad-libbed lines — subtitles must match what was actually said, with clean spelling.

## Steps
1. Transcribe locally with Whisper (free, one-time install on the laptop; no per-use cost). Align word/line timestamps to the script.
2. Generate subtitles from the timestamps, burned into video, timed to the actual voice; keep the existing style including highlighted phone number; browser/GSAP shaping handles Bangla conjuncts for free.
3. Mix: user voice as main track, loudness-normalised to -14 LUFS; music bed ducked quietly underneath only if wanted.
4. Retiming: stretch/shrink scene durations to match speaking pace instead of fixed lengths forced by the AI voice. Live-template browser capture stays unchanged; GSAP (timeline.seek(t) at 30fps) replaces PIL only for hook/CTA/closing cards when smoother motion is wanted.
5. Verify with a short (~10s) one-line sample with synced subtitles before redoing a full video.

## Why own voice
Real person for customers, user's own pronunciation of brand names, no AI-content labels on social platforms.

## PIL vs GSAP note
PIL (`make_scenes.py`) is deterministic and fast for mostly-static cards but motion is hand-calculated per frame and looks stiff. GSAP describes elements + timeline and provides professional easing automatically; stepped frame-by-frame capture fits the existing 30fps pipeline. Prefer GSAP when cards are the star; PIL is acceptable when live-template capture dominates and reliability matters more than motion polish.
