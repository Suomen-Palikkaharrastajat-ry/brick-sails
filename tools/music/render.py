#!/usr/bin/env python3
"""Render the Brick Sails sea-shanty soundtrack and pre-rendered sound effects.

Generates 3 seamless looping maritime shanty tracks (FluidSynth FluidR3_GM2-2.sf2
with circular tail-folding, convolution reverb, and circular peak limiting) and
24 layered one-shot sound effects covering every event in Sails.Sound plus UI
click and gull cries.

Usage:
    tools/music/build.sh
    python3 tools/music/render.py --sf2 PATH.sf2 --wav-dir DIR
"""
import argparse
import json
import pathlib
import sys
import tempfile
import zlib

import numpy as np

HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import melodies as M  # noqa: E402
import synth as S  # noqa: E402
from synth import SR, TWO_PI, mtof  # noqa: E402

TARGET_RMS_DB = -17.5
PEAK_CEIL_DB = -1.8

MAJ = (0, 4, 7)
MIN = (0, 3, 7)
DOM7 = (0, 4, 7, 10)

# GM programs (0-based)
GLOCK = 9
MARIMBA = 12
TUBULAR_BELL = 14
ACCORDION = 21
AC_BASS = 32
VIOLIN = 40
HARP = 46
CHOIR = 52
VOICE_OOHS = 53
TRUMPET = 56
TROMBONE = 57
TUBA = 58
FRENCH_HORN = 60
BRASS = 61
RECORDER = 74

# GM drum keys (channel 9)
KICK = 36
SNARE = 38
CLAP = 39
STOMP = 41
HAT = 42
TOM_LO = 43
TOM_MID = 47
CRASH = 49
TOM_HI = 50
TAMB = 54
SHAKER = 70
WOOD_HI = 76


def chord(root_pc, q):
    return (root_pc % 12, q)


def chord_pcs(c):
    r, q = c
    return {(r + i) % 12 for i in q}


def melody_events(mel, transpose=0):
    t = 0.0
    ev = []
    for p, d in mel["notes"]:
        if p is not None:
            ev.append((t, d, p + transpose))
        t += d
    return ev, t


def harmonize(events, length, window, offset, candidates, tonic):
    nwin = int(round(length / window))
    result = []
    prev = tonic
    for w in range(nwin):
        a = offset + w * window
        b = a + window
        score = {}
        for c in candidates:
            pcs = chord_pcs(c)
            s = 0.0
            for (on, du, p) in events:
                for shift in (0.0, length, -length):
                    lo, hi = max(a, on + shift), min(b, on + shift + du)
                    if hi > lo:
                        wgt = hi - lo
                        if abs(on + shift - a) < 1e-6:
                            wgt *= 1.6
                        s += wgt if p % 12 in pcs else -0.45 * wgt
            s += 0.12 if c == tonic else 0.0
            s += 0.06 if c == prev else 0.0
            score[c] = s
        best = max(candidates, key=lambda c: score[c])
        if w == nwin - 1 and score[tonic] >= score[best] - 0.6:
            best = tonic
        result.append((a, best))
        prev = best
    return result


def voicing(c, center=64):
    r, q = c
    base = [r + i for i in q]
    best = None
    for octv in range(2, 7):
        for inv in range(len(q)):
            notes = sorted(base[inv:] + [x + 12 for x in base[:inv]])
            notes = [x + 12 * octv for x in notes]
            dist = abs(sum(notes) / len(notes) - center)
            if best is None or dist < best[0]:
                best = (dist, notes)
    return best[1]


def bass_note(pc, low=36, high=48):
    n = low + ((pc - low) % 12)
    return n if n < high else n - 12


def third_below(p, scale_pcs):
    cand = p - 1
    steps = 0
    while steps < 2 and cand > p - 6:
        if cand % 12 in scale_pcs:
            steps += 1
            if steps == 2:
                return cand
        cand -= 1
    return p - 3


def line(E, ch, notes, base=0.0, transpose=0, vel=0.9, legato=0.92):
    for on, du, p in notes:
        accent = 1.08 if abs(on - round(on)) < 1e-6 else 0.95
        E.note(ch, base + on, du, p + transpose, vel * accent, legato)


def seq(notes, start=0.0):
    out, t = [], float(start)
    for p, d in notes:
        if p is not None:
            out.append((t, d, p))
        t += d
    return out


def chord_at(harm, t):
    cur = harm[0][1]
    for a, c in harm:
        if a <= t + 1e-6:
            cur = c
    return cur


# ========================================================= music-sails-voyage
def arrange_voyage():
    """Blow the Man Down (trad.), G major, 2/4 shuffle sailing march (128 BPM)."""
    mel = M.BLOW_THE_MAN_DOWN
    raw, Lq = melody_events(mel, 4)  # Eb -> G major
    k = 2.0 / 3.0
    pick = mel["pickup"] * k
    ev = [(on * k - pick, du * k, p) for on, du, p in raw]
    L = Lq * k  # 16 beats = 8 bars of 2/4
    wrapped = [((on % L), du, p) for on, du, p in ev]
    G, C, D7, Em, Am = (
        chord(7, MAJ),
        chord(0, MAJ),
        chord(2, DOM7),
        chord(4, MIN),
        chord(9, MIN),
    )
    harm = harmonize(wrapped, L, 1.0, 0.0, [G, C, D7, Em, Am], G)
    scale = {7, 9, 11, 0, 2, 4, 6}
    passes = 8
    total = L * passes  # 128 beats @ 128 BPM = 60.0 s
    E = S.Events(total, seed=7)
    FI, AC, WH, AC2, CHO, TU, BA = 0, 1, 2, 3, 4, 5, 6
    third = [(o, d, third_below(p, scale)) for o, d, p in ev]

    for n in range(passes):
        b0 = n * L
        if n == 0:
            line(E, AC, ev, b0, 0, 0.9)
        elif n == 1:
            line(E, FI, ev, b0, 0, 0.9)
        elif n == 2:
            line(E, FI, ev, b0, 0, 0.95)
            line(E, AC2, third, b0, 0, 0.6)
        elif n == 3:
            line(E, WH, ev, b0, 12, 0.78)
            line(E, AC2, ev, b0, -12, 0.45)
        elif n == 4:
            line(E, FI, ev, b0, 0, 1.0)
            line(E, AC, ev, b0, 0, 0.72)
        elif n == 5:
            line(E, FI, ev, b0, 12, 0.85)
            line(E, AC, ev, b0, 0, 0.75)
        elif n == 6:
            line(E, AC, ev, b0, 0, 0.9)
            line(E, FI, third, b0, 12, 0.55)
        else:
            line(E, FI, ev, b0, 0, 1.0)
            line(E, AC, ev, b0, 0, 0.75)
            line(E, AC2, third, b0, 0, 0.5)

        if n != 3:
            for on, du, p in ev:
                if du >= 0.6:
                    E.note(WH, b0 + on + 1.0 / 3.0, 1.0 / 3.0, p + 12, 0.6, 0.8)
                if du >= 0.9:
                    c = chord_at(harm, on % L)
                    tones = sorted(voicing(c, 79))
                    hi = [t for t in tones if t > p + 12][:1] or [tones[-1]]
                    E.note(WH, b0 + on + 2.0 / 3.0, 1.0 / 3.0, hi[0], 0.65, 0.8)

        full = n not in (0, 3)
        for a, c in harm:
            b = b0 + a
            root = bass_note(c[0], 36, 48)
            beatno = int(round(a)) % 2
            E.note(TU, b, 0.5, root if beatno == 0 else root + 7, 0.95)
            if full:
                E.note(BA, b, 0.45, root if beatno == 0 else root + 7, 0.7)
            for p in voicing(c, 64):
                E.note(CHO, b + 2.0 / 3.0, 0.25, p, 0.55 if n != 3 else 0.3)
            E.hit(KICK, b, 1.0)
            E.hit(STOMP, b, 0.72)
            E.hit(CLAP, b, 0.78 if n != 3 else 0.92)
            E.hit(TAMB if full else HAT, b + 2.0 / 3.0, 0.5)
            if n in (4, 5, 7) and beatno == 1:
                E.hit(SNARE, b, 0.74)
        if n in (1, 4, 7):
            E.hit(CRASH, b0, 0.68)
        if n in (2, 6):
            for s in range(3):
                E.hit(SNARE, b0 + L - 1 + s / 3.0, 0.45 + 0.15 * s)

    cfg = {
        FI: ("lead", VIOLIN, "Violin (fiddle)", 0.16),
        AC: ("lead", ACCORDION, "Accordion (lead)", -0.2),
        AC2: ("lead", ACCORDION, "Accordion (harmony)", -0.35),
        WH: ("lead", RECORDER, "Recorder (whistle fills)", 0.3),
        CHO: ("chords", ACCORDION, "Accordion (off-beat chords)", 0.3),
        TU: ("bass", TUBA, "Tuba (oom)", 0.0),
        BA: ("bass", AC_BASS, "Acoustic Bass", 0.0),
        9: ("drums", None, "GM drums: kick, stomp, claps, snare, tambourine", 0.0),
    }
    meta = dict(
        song="Blow the Man Down (trad.), sailing shuffle march",
        key="G major",
        meter="2/4 (triplet shuffle)",
        bpm=128,
        passes=passes,
    )
    return E, total, cfg, 128, (2, 4), meta


# ========================================================= music-sails-shanty
def arrange_shanty():
    """Drunken Sailor (trad.), D dorian, 2/4 lively harbor band (124 BPM)."""
    mel = M.DRUNKEN_SAILOR
    ev, L = melody_events(mel)  # 32 beats = 16 bars of 2/4
    passes = 4
    total = L * passes  # 128 beats @ 124 BPM = 61.94 s
    Dm, C = chord(2, MIN), chord(0, MAJ)
    harm = harmonize(ev, L, 2.0, 0.0, [Dm, C], Dm)
    scale = {2, 4, 5, 7, 9, 11, 0}
    third = [(o, d, third_below(p, scale)) for o, d, p in ev]
    E = S.Events(total, seed=19)
    FI, AC, WH, BR, CHO, TU, BA = 0, 1, 2, 3, 4, 5, 6

    for k in range(passes):
        base = k * L
        if k == 0:
            line(E, AC, ev, base, 0, 0.94)
        elif k == 1:
            line(E, FI, ev, base, 12, 0.92)
            line(E, AC, ev, base, 0, 0.52)
        elif k == 2:
            line(E, WH, ev, base, 12, 0.85)
            line(E, FI, third, base, 0, 0.45)
        else:
            line(E, FI, ev, base, 12, 0.96)
            line(E, AC, ev, base, 0, 0.82)
            line(E, BR, ev, base, 0, 0.56, legato=0.82)

        for a, c in harm:
            b = base + a
            root = bass_note(c[0], 38, 50)
            fifth = root + 7 if root + 7 < 52 else root - 5
            E.note(TU, b, 0.85, root, 0.85 if k == 2 else 0.96)
            if k != 2:
                E.note(TU, b + 1.0, 0.85, fifth, 0.86)
                E.note(BA, b, 0.8, root, 0.72)
                E.note(BA, b + 1.0, 0.8, fifth, 0.65)
            vo = voicing(c, 62)
            for off in (0.5, 1.5):
                if k == 2 and off == 0.5:
                    continue
                for p in vo:
                    E.note(CHO, b + off, 0.34, p, 0.5 if k != 2 else 0.36)

        nbars = int(L / 2)
        for bar in range(nbars):
            b = base + bar * 2.0
            if k == 2 and bar % 2 == 1:
                E.hit(KICK, b, 0.8)
                E.hit(CLAP, b + 1.0, 0.88)
                continue
            E.hit(KICK, b, 0.98)
            E.hit(STOMP, b, 0.6)
            E.hit(SNARE, b + 1.0, 0.82)
            E.hit(CLAP, b + 1.0, 0.65 if k != 2 else 0.85)
            if k != 2:
                E.hit(TAMB, b + 1.0, 0.58)
            if k in (1, 3):
                for s in range(4):
                    E.hit(SHAKER, b + s * 0.5, 0.55 if s % 2 == 0 else 0.34)
            if bar == nbars - 1:
                for s in range(4):
                    E.hit(SNARE, b + 1.0 + s * 0.25, 0.45 + 0.12 * s)
        if k in (1, 3):
            E.hit(CRASH, base, 0.7)

    cfg = {
        FI: ("lead", VIOLIN, "Violin (fiddle lead)", 0.18),
        AC: ("lead", ACCORDION, "Accordion (lead)", -0.22),
        WH: ("lead", RECORDER, "Recorder (whistle break)", 0.24),
        BR: ("brass", BRASS, "Brass Section (finale lift)", -0.15),
        CHO: ("chords", ACCORDION, "Accordion (off-beat chords)", 0.32),
        TU: ("bass", TUBA, "Tuba (oom-pah)", 0.0),
        BA: ("bass", AC_BASS, "Acoustic Bass", 0.0),
        9: ("drums", None, "GM drums: kick, snare, claps, tambourine, shaker", 0.0),
    }
    meta = dict(
        song="What Shall We Do with the Drunken Sailor? (trad.)",
        key="D dorian",
        meter="2/4",
        bpm=124,
        passes=passes,
    )
    return E, total, cfg, 124, (2, 4), meta


# ========================================================= music-sails-horizon
# Original call-and-response open-sea shanty chorus (C major, 4/4, 120 BPM).
HORIZON_RESPONSE = [
    (72, 0.5), (72, 0.5), (69, 1.0), (67, 0.5), (67, 0.5), (64, 1.0),
    (65, 0.5), (65, 0.5), (62, 0.5), (64, 0.5), (60, 2.0),
]
HORIZON_CALLS = [
    [(67, 0.5), (72, 0.5), (72, 0.5), (72, 0.5), (74, 1.0), (72, 1.0), (76, 1.5), (74, 0.5), (72, 1.0), (None, 1.0)],
    [(67, 0.5), (72, 0.5), (72, 0.5), (72, 0.5), (74, 1.0), (72, 1.0), (69, 1.5), (71, 0.5), (67, 1.0), (None, 1.0)],
    [(69, 0.5), (69, 0.5), (72, 0.5), (69, 0.5), (67, 1.0), (64, 1.0), (65, 0.5), (69, 0.5), (72, 0.5), (74, 0.5), (76, 1.5), (None, 0.5)],
    [(76, 0.5), (76, 0.5), (74, 0.5), (72, 0.5), (74, 1.0), (67, 1.0), (72, 0.5), (71, 0.5), (69, 0.5), (71, 0.5), (72, 1.0), (None, 1.0)],
]


def arrange_horizon():
    units = 8  # 8 x 4 bars = 128 beats @ 120 BPM = 64.0 s
    U = 16.0
    total = U * units
    C, F, G7, Am, Dm, Em = (
        chord(0, MAJ),
        chord(5, MAJ),
        chord(7, DOM7),
        chord(9, MIN),
        chord(2, MIN),
        chord(4, MIN),
    )
    scale = {0, 2, 4, 5, 7, 9, 11}
    E = S.Events(total, seed=29)
    ACC, FI, WH, CH1, CH2, CHO, BASS, BR = 0, 1, 2, 3, 4, 5, 6, 7
    resp = seq(HORIZON_RESPONSE)

    for u in range(units):
        b0 = u * U
        call = seq(HORIZON_CALLS[u % 4])
        unit_ev = call + [(8.0 + o, d, p) for o, d, p in resp]
        harm = harmonize(unit_ev, U, 2.0, 0.0, [C, F, G7, Am, Dm, Em], C)
        if u < 4:
            line(E, ACC, call, b0, 0, 0.94)
            if u >= 2:
                line(E, WH, call, b0, 12, 0.42)
        else:
            line(E, FI, call, b0, 12 if u >= 6 else 0, 0.94)
            line(E, ACC, call, b0, 0, 0.55)
        line(E, CH1, resp, b0 + 8.0, 0, 0.94 if u >= 4 else 0.84, 0.97)
        line(E, CH1, resp, b0 + 8.0, -12, 0.68, 0.97)
        line(E, CH2, [(o, d, third_below(p, scale)) for o, d, p in resp], b0 + 8.0, 0, 0.54, 0.97)
        if u >= 4:
            line(E, WH, resp, b0 + 8.0, 12, 0.5)
        if u >= 6:
            line(E, BR, resp, b0 + 8.0, 0, 0.52)

        for a, c in harm:
            b = b0 + a
            root = bass_note(c[0], 36, 48)
            E.note(BASS, b, 0.9, root, 0.95)
            E.note(BASS, b + 1.0, 0.9, root + 7, 0.8)
            for p in voicing(c, 64):
                E.note(CHO, b + 0.5, 0.4, p, 0.5)
                E.note(CHO, b + 1.5, 0.4, p, 0.45)
            E.hit(KICK, b, 1.0)
            E.hit(STOMP, b, 0.58)
            E.hit(SNARE if u >= 2 else CLAP, b + 1.0, 0.72)
            E.hit(CLAP, b + 1.0, 0.74)
            for s in range(4):
                E.hit(TAMB, b + s * 0.5, 0.44 if s % 2 else 0.28)
        E.hit(STOMP, b0 + 14.5, 0.78)
        E.hit(KICK, b0 + 15.0, 0.9)
        E.hit(CLAP, b0 + 15.5, 0.88)
        if u % 2 == 0:
            E.hit(CRASH, b0, 0.6 if u else 0.74)

    cfg = {
        ACC: ("lead", ACCORDION, "Accordion (call)", -0.2),
        FI: ("lead", VIOLIN, "Violin (call)", 0.2),
        WH: ("lead", RECORDER, "Recorder (doubling)", 0.34),
        CH1: ("crew", CHOIR, "Choir Aahs (crew answer)", 0.0),
        CH2: ("crew", VOICE_OOHS, "Voice Oohs (answer harmony)", -0.12),
        BR: ("crew", BRASS, "Brass Section (answer lift)", 0.12),
        CHO: ("chords", ACCORDION, "Accordion (off-beat chords)", 0.3),
        BASS: ("bass", TUBA, "Tuba (oom-pah)", 0.0),
        9: ("drums", None, "GM drums: kick, snare, claps, tambourine", 0.0),
    }
    meta = dict(
        song="Original call-and-response shanty — Horizon (Brick Sails)",
        key="C major",
        meter="4/4",
        bpm=120,
        units=units,
    )
    return E, total, cfg, 120, (4, 4), meta


def render_music_track(name, arrangement, sf2, wav_dir, gains, sends, reverb):
    E, total, cfg, bpm, ts, meta = arrangement()
    spb = 60.0 / bpm
    n = int(round(total * spb * SR))
    stems = {}
    with tempfile.TemporaryDirectory() as tmp:
        tmp = pathlib.Path(tmp)
        for stem in sorted({v[0] for v in cfg.values()}):
            chans = [c for c, v in cfg.items() if v[0] == stem]
            S.write_midi(tmp / f"{stem}.mid", E.ev, total, chans, cfg, bpm, ts, stem, tail_s=5.5)
            x = S.fluid_render(sf2, tmp / f"{stem}.mid", tmp / f"{stem}.wav")
            stems[stem] = S.fold(x, n) * gains.get(stem, 1.0)
    if "lead" in stems:
        lead = stems["lead"]
        stems["lead"] = lead + S.circular_delay(lead, 0.5 * spb, feedback=0.17, repeats=3)
    dry = sum(stems.values())
    wet_in = sum(stems[k] * sends.get(k, 0.2) for k in stems)
    wet = S.circular_convolve(wet_in, S.make_ir(rt60=reverb, seed=11)) * 0.3
    out = dry + wet
    for c in range(2):
        out[c] = S.circular_filter(out[c], lo=35.0)
    out -= out.mean(axis=1, keepdims=True)
    g = 10.0 ** (TARGET_RMS_DB / 20.0) / (np.sqrt(np.mean(out ** 2)) + 1e-12)
    out, gr = S.circular_limiter(out * g, 10.0 ** (PEAK_CEIL_DB / 20.0))
    S.write_wav(pathlib.Path(wav_dir) / f"{name}.wav", out)
    info = dict(
        meta,
        samples=n,
        seconds=round(n / SR, 4),
        beats=total,
        stem_rms_dbfs={k: round(S.db(np.sqrt(np.mean((v * g) ** 2))), 1) for k, v in stems.items()},
        limiter_max_gain_reduction_db=round(gr, 2),
        rms_dbfs=round(S.db(np.sqrt(np.mean(out ** 2))), 2),
        peak_dbfs=round(S.db(np.max(np.abs(out))), 2),
    )
    print(f"  {name}: {n / SR:.2f}s RMS={info['rms_dbfs']}dBFS peak={info['peak_dbfs']}dBFS", flush=True)
    return info


# ===================================================================== SFX
def _cannon_core(rng, far=False):
    dur = 1.25 if far else 0.95
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    # Deep powder boom dropping pitch rapidly
    f = (38.0 + 78.0 * np.exp(-t / 0.08)) if far else (42.0 + 115.0 * np.exp(-t / 0.045))
    sub = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / (0.28 if far else 0.22))
    sub *= np.clip(t / (0.012 if far else 0.0015), 0.0, 1.0)
    blast = S.fft_filter(rng.standard_normal(n), lo=45, hi=700 if far else 2200) * np.exp(-t / (0.22 if far else 0.14))
    # Over-water stereo rolling echo
    roll_l = S.fft_filter(rng.standard_normal(n), lo=50, hi=460 if far else 640)
    roll_r = S.fft_filter(rng.standard_normal(n), lo=50, hi=460 if far else 640)
    env_roll = (1.0 - np.exp(-t / 0.07)) * np.exp(-t / (0.45 if far else 0.34)) * (1.0 + 0.35 * np.exp(-((t - 0.36) / 0.09) ** 2))
    out[0] += roll_l * env_roll * 0.45
    out[1] += roll_r * env_roll * 0.45
    S.place_stereo(out, sub * (0.65 if far else 1.0) + blast * (0.55 if far else 0.8), 0.0, 0.0, 1.0)
    if not far:
        crack = S.fft_filter(rng.standard_normal(n), lo=1600, hi=8000) * np.exp(-t / 0.014) * 0.72
        S.place_stereo(out, crack, 0.0, 0.04, 1.0)
        # Gun carriage knocking back on wooden deck
        S.place_stereo(out, S.wood_knock(rng, 210.0, 0.12, 0.35), 0.055, -0.15, 1.0)
    out = S.room(out, wet=0.14 if far else 0.1, seconds=0.65, rt60=0.5, seed=41 if not far else 42)
    out /= np.max(np.abs(out)) + 1e-12
    out = np.tanh(1.3 * out) / np.tanh(1.3)
    return S.oneshot(out, -2.5 if not far else -4.0, fade_out=0.12)


def sfx_cannon(_sf2, rng, _tmp):
    return _cannon_core(rng, far=False)


def sfx_enemy_cannon(_sf2, rng, _tmp):
    return _cannon_core(rng, far=True)


def sfx_splash(_sf2, rng, _tmp):
    dur = 0.68
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    f = 160.0 + 440.0 * np.exp(-t / 0.042)
    plunk = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.07) * np.clip(t / 0.002, 0.0, 1.0)
    spray_l = S.fft_filter(rng.standard_normal(n), lo=350, hi=2600) * np.exp(-t / 0.18) * np.clip(t / 0.01, 0.0, 1.0)
    spray_r = S.fft_filter(rng.standard_normal(n), lo=350, hi=2600) * np.exp(-t / 0.18) * np.clip(t / 0.01, 0.0, 1.0)
    fizz = S.fft_filter(rng.standard_normal(n), lo=1800, hi=7500) * np.exp(-t / 0.09) * 0.42
    out[0] += spray_l * 0.62
    out[1] += spray_r * 0.62
    S.place_stereo(out, plunk * 0.95 + fizz, 0.0, 0.0, 1.0)
    for t0, f0, f1, pan in ((0.11, 520, 820, -0.35), (0.19, 680, 1080, 0.3), (0.28, 860, 1340, -0.15)):
        S.place_stereo(out, S.bubble_pop(rng, f0, f1, 0.075, 0.32), t0, pan, 1.0)
    return S.oneshot(S.room(out, wet=0.08, seed=43), -3.0, fade_out=0.07)


def _impact_core(rng, dur, thump_f, wood_f, brick_count, brick_lo, brick_hi, seed, stone=False):
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    f = 38.0 + thump_f * np.exp(-t / 0.035)
    sub = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.12) * np.clip(t / 0.0015, 0.0, 1.0)
    crack = S.fft_filter(rng.standard_normal(n), lo=1000 if not stone else 700, hi=6800) * np.exp(-t / 0.032) * 0.82
    crunch = S.fft_filter(rng.standard_normal(n), lo=120, hi=1500) * np.exp(-t / 0.11) * 0.72
    S.place_stereo(out, sub * 0.95 + crunch, 0.0, 0.0, 1.0)
    S.place_stereo(out, crack, 0.0, 0.06, 0.9)
    S.place_stereo(out, S.wood_knock(rng, wood_f, 0.15, 0.62), 0.004, -0.1, 1.0)
    for i in range(brick_count):
        t0 = 0.015 + i * (0.042 if brick_count <= 6 else 0.035) + rng.uniform(0.0, 0.015)
        p = rng.uniform(brick_lo, brick_hi)
        v = (0.72 - 0.35 * i / max(1, brick_count)) * rng.uniform(0.8, 1.15)
        S.place_stereo(out, S.abs_brick_clack(rng, p, 0.05, v), t0, rng.uniform(-0.7, 0.7), 0.75)
    out = S.room(out, wet=0.1, seconds=0.45, rt60=0.35, seed=seed)
    out /= np.max(np.abs(out)) + 1e-12
    out = np.tanh(1.3 * out) / np.tanh(1.3)
    return S.oneshot(out, -2.5, fade_out=0.06)


def sfx_hit_ship(_sf2, rng, _tmp):
    return _impact_core(rng, 0.44, 155, 290, 6, 1300, 2900, 44)


def sfx_hit_dock(_sf2, rng, _tmp):
    return _impact_core(rng, 0.48, 130, 220, 5, 1000, 2200, 45)


def sfx_hit_building(_sf2, rng, _tmp):
    return _impact_core(rng, 0.52, 145, 260, 8, 1400, 3200, 46, stone=True)


def sfx_hull_hit(_sf2, rng, _tmp):
    return _impact_core(rng, 0.45, 125, 240, 5, 1150, 2400, 47)


def sfx_collapse(_sf2, rng, _tmp):
    return _impact_core(rng, 0.92, 135, 195, 15, 1050, 3100, 48, stone=True)


def sfx_sunk(_sf2, rng, _tmp):
    dur = 1.15
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    # Deep hull groan sinking down
    f = 38.0 + 135.0 * np.exp(-t / 0.28)
    groan = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.42) * np.clip(t / 0.01, 0.0, 1.0)
    surge_l = S.fft_filter(rng.standard_normal(n), lo=100, hi=900) * np.sin(np.pi * np.clip(t / 0.85, 0.0, 1.0)) ** 1.2 * 0.52
    surge_r = S.fft_filter(rng.standard_normal(n), lo=100, hi=900) * np.sin(np.pi * np.clip(t / 0.85, 0.0, 1.0)) ** 1.2 * 0.52
    out[0] += surge_l
    out[1] += surge_r
    S.place_stereo(out, groan * 0.85, 0.0, 0.0, 1.0)
    for i in range(9):
        t0 = 0.02 + i * 0.055
        S.place_stereo(out, S.abs_brick_clack(rng, rng.uniform(1100, 2600), 0.05, 0.65 - 0.05 * i), t0, rng.uniform(-0.65, 0.65), 0.72)
    for i, t0 in enumerate((0.36, 0.48, 0.6, 0.73, 0.86)):
        S.place_stereo(out, S.bubble_pop(rng, 260 + 80 * i, 540 + 120 * i, 0.085, 0.42), t0, rng.uniform(-0.4, 0.4), 1.0)
    return S.oneshot(S.room(out, wet=0.14, seconds=0.7, rt60=0.55, seed=49), -2.5, fade_out=0.12)


def sfx_wrecked(sf2, rng, tmp):
    """Ship breakup crumble followed by a comic descending brass 'wah-wah-wah'."""
    dur = 1.95
    crumble = _impact_core(rng, 0.85, 135, 200, 12, 1100, 2800, 50)
    ev = [
        (0.42, 0.24, 0, 67, 102),  # G4
        (0.72, 0.24, 0, 64, 102),  # E4
        (1.02, 0.75, 0, 60, 108),  # C4
        (0.42, 0.24, 1, 55, 86),
        (0.72, 0.24, 1, 52, 86),
        (1.02, 0.75, 1, 48, 92),
    ]
    cfg = {
        0: ("a", TROMBONE, "Trombone", 0.08),
        1: ("b", TUBA, "Tuba", -0.08),
    }
    brass = S.fluid_oneshot(sf2, ev, cfg, 120, dur, tmp, "wrecked")
    out = np.zeros((2, int(dur * SR)))
    S.place_stereo(out, crumble, 0.0, 0.0, 0.85)
    S.place_stereo(out, brass, 0.0, 0.0, 0.95)
    return S.oneshot(S.room(out, wet=0.14, seconds=0.8, rt60=0.6, seed=51), -2.5, fade_out=0.2)


def sfx_bump(_sf2, rng, _tmp):
    dur = 0.4
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    f = 46.0 + 75.0 * np.exp(-t / 0.038)
    thud = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.11) * np.clip(t / 0.003, 0.0, 1.0)
    grind = S.fft_filter(rng.standard_normal(n), lo=90, hi=680) * np.exp(-t / 0.14) * np.clip(t / 0.01, 0.0, 1.0) * 0.75
    S.place_stereo(out, thud * 0.9 + grind, 0.0, 0.0, 1.0)
    S.place_stereo(out, S.wood_knock(rng, 250.0, 0.14, 0.65), 0.01, 0.1, 1.0)
    return S.oneshot(S.room(out, wet=0.08, seed=52), -3.0, fade_out=0.05)


def _coins_core(sf2, rng, tmp, big=False):
    dur = 0.82 if big else 0.66
    notes = [83, 88, 91, 95] if big else [83, 88, 91]
    ev = []
    for i, m in enumerate(notes):
        t0 = i * 0.075
        ev.append((t0, 0.36 if i == len(notes) - 1 else 0.18, 0, m, 112))
        ev.append((t0, 0.36 if i == len(notes) - 1 else 0.18, 1, m - 12, 94))
    cfg = {
        0: ("a", GLOCK, "Glockenspiel", 0.12),
        1: ("b", MARIMBA, "Marimba", -0.12),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 140, dur, tmp, "coins_big" if big else "coins")
    # Metallic coin clink sparkle on top
    n = x.shape[1]
    t = np.arange(n) / SR
    for j in range(5 if big else 3):
        t0 = 0.01 + j * 0.055
        m = int(0.18 * SR)
        tt = np.arange(m) / SR
        f0 = 2637.0 * rng.uniform(0.95, 1.25)
        ting = (np.sin(TWO_PI * f0 * tt) + 0.4 * np.sin(TWO_PI * f0 * 1.52 * tt)) * np.exp(-tt * 16.0) * 0.25
        S.place_stereo(x, ting, t0, rng.uniform(-0.5, 0.5), 1.0)
    return S.oneshot(S.room(x, wet=0.14, seconds=0.5, rt60=0.4, seed=53 if not big else 54), -3.0, fade_out=0.08)


def sfx_coins(sf2, rng, tmp):
    return _coins_core(sf2, rng, tmp, big=False)


def sfx_coins_big(sf2, rng, tmp):
    return _coins_core(sf2, rng, tmp, big=True)


def sfx_debris_collected(sf2, rng, tmp):
    dur = 0.34
    ev = [
        (0.05, 0.12, 0, 81, 102),
        (0.12, 0.2, 0, 88, 112),
    ]
    cfg = {0: ("a", MARIMBA, "Marimba", 0.1)}
    x = S.fluid_oneshot(sf2, ev, cfg, 140, dur, tmp, "debris")
    S.place_stereo(x, S.wood_knock(rng, 420.0, 0.11, 0.72), 0.0, -0.12, 1.0)
    return S.oneshot(S.room(x, wet=0.09, seed=55), -3.0, fade_out=0.04)


def sfx_bell(sf2, rng, tmp):
    """Authentic double-strike ship's brass bell (ding-ding!)."""
    dur = 1.95
    n = int(dur * SR)
    out = np.zeros((2, n))
    base = 740.0
    partials = [(1.0, 1.0, 0.72), (2.0, 0.48, 0.48), (2.76, 0.34, 0.34), (5.4, 0.14, 0.18)]
    for strike_t, amp_scale in ((0.0, 1.0), (0.31, 0.76)):
        k = int(strike_t * SR)
        m = n - k
        tt = np.arange(m) / SR
        sig = np.zeros(m)
        for ratio, amp, tau in partials:
            sig += amp * np.sin(TWO_PI * base * ratio * tt) * np.exp(-tt / tau)
        clapper = S.fft_filter(rng.standard_normal(m), lo=2200, hi=8500) * np.exp(-tt / 0.005) * 0.25
        sig = (sig + clapper) * np.clip(tt / 0.0015, 0.0, 1.0) * amp_scale
        S.place_stereo(out, sig, strike_t, -0.08 if strike_t == 0 else 0.08, 0.72)
    ev = [(0.0, 0.45, 0, 78, 92), (0.31, 1.2, 0, 78, 84)]
    cfg = {0: ("a", TUBULAR_BELL, "Tubular Bells", 0.0)}
    tb = S.fluid_oneshot(sf2, ev, cfg, 120, dur, tmp, "bell")
    out += tb * 0.42
    return S.oneshot(S.room(out, wet=0.18, seconds=1.0, rt60=0.8, seed=56), -3.0, fade_out=0.22)


def sfx_finish(sf2, rng, tmp):
    """Triumphant voyage fanfare: brass + marimba arpeggio + ship's bell + crash."""
    dur = 2.45
    ev = [
        (0.0, 0.18, 0, 72, 112),
        (0.18, 0.18, 0, 76, 114),
        (0.36, 0.18, 0, 79, 116),
        (0.54, 0.2, 0, 84, 120),
        (0.76, 1.4, 0, 88, 124),
        (0.0, 0.7, 1, 60, 96),
        (0.76, 1.4, 1, 60, 108),
        (0.76, 1.4, 1, 64, 104),
        (0.76, 1.4, 1, 67, 106),
        (0.76, 1.4, 2, 72, 110),
        (0.76, 1.4, 2, 76, 108),
        (0.76, 1.2, 9, CRASH, 96),
        (0.76, 0.4, 9, KICK, 114),
    ]
    cfg = {
        0: ("a", MARIMBA, "Marimba", -0.15),
        1: ("b", BRASS, "Brass Section", 0.12),
        2: ("c", TRUMPET, "Trumpet", 0.0),
        9: ("d", None, "Drums", 0.0),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 130, dur, tmp, "finish")
    bell = sfx_bell(sf2, rng, tmp)
    S.place_stereo(x, bell, 0.42, 0.0, 0.28)
    return S.oneshot(S.room(x, wet=0.18, seconds=1.1, rt60=0.85, seed=57), -2.5, fade_out=0.25)


def sfx_horn(sf2, rng, tmp):
    """Rich harbour steamer horn: toot-tooooot!"""
    dur = 1.55
    ev = [
        (0.0, 0.26, 0, 50, 112),
        (0.0, 0.26, 1, 57, 100),
        (0.0, 0.26, 2, 38, 95),
        (0.36, 0.95, 0, 50, 118),
        (0.36, 0.95, 1, 57, 108),
        (0.36, 0.95, 2, 38, 102),
    ]
    cfg = {
        0: ("a", FRENCH_HORN, "French Horn", -0.1),
        1: ("b", TROMBONE, "Trombone", 0.1),
        2: ("c", TUBA, "Tuba", 0.0),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 120, dur, tmp, "horn")
    for ch in range(2):
        x[ch] = S.fft_filter(x[ch], lo=55, hi=1400)
    return S.oneshot(S.room(x, wet=0.22, seconds=1.0, rt60=0.85, seed=58), -2.8, fade_out=0.16)


def sfx_anchor_drop(_sf2, rng, _tmp):
    """Iron anchor chain rattling out + heavy splash plunk."""
    dur = 1.05
    n = int(dur * SR)
    out = np.zeros((2, n))
    for i in range(11):
        t0 = 0.01 + i * 0.033 + rng.uniform(0.0, 0.008)
        m = int(0.045 * SR)
        tt = np.arange(m) / SR
        f1 = rng.uniform(2200, 3800)
        f2 = f1 * rng.uniform(1.32, 1.55)
        link = (np.sin(TWO_PI * f1 * tt) + 0.6 * np.sin(TWO_PI * f2 * tt)) * np.exp(-tt / 0.01)
        link += S.fft_filter(rng.standard_normal(m), lo=2800, hi=9500) * np.exp(-tt / 0.005) * 0.6
        S.place_stereo(out, link * 0.45, t0, rng.uniform(-0.4, 0.4), 1.0)
    splash = sfx_splash(_sf2, rng, _tmp)
    S.place_stereo(out, splash, 0.34, 0.0, 0.88)
    return S.oneshot(S.room(out, wet=0.1, seed=59), -3.0, fade_out=0.09)


def sfx_anchor_weigh(_sf2, rng, _tmp):
    """Capstan wooden ratchet clicking upward + solid deck lock knock."""
    dur = 0.56
    n = int(dur * SR)
    out = np.zeros((2, n))
    for i in range(7):
        t0 = 0.01 + i * 0.056
        S.place_stereo(out, S.abs_brick_clack(rng, 1600 + i * 160, 0.038, 0.62 + 0.04 * i), t0, -0.18 + 0.06 * i, 1.0)
    S.place_stereo(out, S.wood_knock(rng, 290.0, 0.14, 0.95), 0.4, 0.0, 1.0)
    return S.oneshot(S.room(out, wet=0.08, seed=60), -3.0, fade_out=0.05)


def sfx_thunder(_sf2, rng, _tmp):
    """Sharp lightning crack + deep thunderbolt boom + rolling stereo storm."""
    dur = 1.85
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    w_l = rng.standard_normal(n)
    w_r = rng.standard_normal(n)
    crack = S.fft_filter(w_l, lo=650, hi=5200) * np.exp(-t / 0.055) * 0.65
    f = 34.0 + 44.0 * np.exp(-t / 0.18)
    sub = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.48) * np.clip(t / 0.012, 0.0, 1.0) * 0.85
    env = (1.0 - np.exp(-t / 0.06)) * np.exp(-t / 0.72) * (1.0 + 0.4 * np.sin(TWO_PI * 2.1 * t) * np.sin(TWO_PI * 0.8 * t))
    out[0] += S.fft_filter(w_l, lo=28, hi=210) * env * 1.15
    out[1] += S.fft_filter(w_r, lo=28, hi=210) * env * 1.15
    S.place_stereo(out, sub + crack, 0.0, 0.05, 1.0)
    return S.oneshot(S.room(out, wet=0.18, seconds=0.9, rt60=0.75, seed=61), -2.5, fade_out=0.22)


def sfx_ghost_appear(sf2, rng, tmp):
    """Eerie ghostly choir + wavering tones + spectral wind."""
    dur = 1.75
    n = int(dur * SR)
    t = np.arange(n) / SR
    ev = [
        (0.0, 1.45, 0, 69, 82),  # A4
        (0.0, 1.45, 0, 72, 74),  # C5
        (0.0, 1.45, 0, 75, 68),  # Eb5 diminished eerie sheen
        (0.0, 1.45, 1, 45, 78),
    ]
    cfg = {
        0: ("a", VOICE_OOHS, "Voice Oohs", 0.0),
        1: ("b", CHOIR, "Choir Aahs", 0.0),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 100, dur, tmp, "ghost_appear")
    # Wavering beating tones + phantom wind
    env = np.sin(np.pi * np.clip(t / dur, 0.0, 1.0)) ** 1.4
    waver = (np.sin(TWO_PI * (440.0 - 40.0 * t / dur) * t) + np.sin(TWO_PI * (445.5 - 42.0 * t / dur) * t)) * 0.14 * env
    wind_l = S.fft_filter(rng.standard_normal(n), lo=260, hi=920) * env * 0.25
    wind_r = S.fft_filter(rng.standard_normal(n), lo=260, hi=920) * env * 0.25
    x[0] += waver + wind_l
    x[1] += waver + wind_r
    return S.oneshot(S.room(x, wet=0.28, seconds=1.1, rt60=0.95, seed=62), -3.5, fade_in=0.06, fade_out=0.25)


def sfx_ghost_banish(sf2, rng, tmp):
    """Sparkling rising harp + glockenspiel magic chime."""
    dur = 1.15
    ev = [
        (0.0, 0.35, 0, 72, 100),
        (0.07, 0.35, 0, 76, 104),
        (0.14, 0.35, 0, 79, 108),
        (0.21, 0.45, 0, 84, 112),
        (0.28, 0.65, 0, 88, 116),
        (0.35, 0.8, 1, 96, 114),
    ]
    cfg = {
        0: ("a", HARP, "Orchestral Harp", -0.12),
        1: ("b", GLOCK, "Glockenspiel", 0.16),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 135, dur, tmp, "ghost_banish")
    return S.oneshot(S.room(x, wet=0.22, seconds=0.85, rt60=0.7, seed=63), -3.0, fade_out=0.16)


def sfx_click(_sf2, rng, _tmp):
    dur = 0.085
    n = int(dur * SR)
    out = np.zeros((2, n))
    S.place_stereo(out, S.wood_knock(rng, 1150.0, 0.045, 0.85), 0.001, 0.0, 1.0)
    S.place_stereo(out, S.abs_brick_clack(rng, 1850.0, 0.032, 0.45), 0.002, 0.0, 1.0)
    return S.oneshot(S.room(out, wet=0.04, seconds=0.07, rt60=0.05, seed=64), -4.0, fade_in=0.001, fade_out=0.018)


def sfx_gull(_sf2, rng, _tmp):
    """Distant seagull cry: two curving airy whistles over the sea."""
    dur = 0.78
    n = int(dur * SR)
    out = np.zeros((2, n))
    for start, d, f0, f_pk, f1, pan in (
        (0.02, 0.24, 1320, 1980, 1460, -0.25),
        (0.31, 0.34, 1820, 1920, 1180, -0.15),
    ):
        m = int(d * SR)
        tt = np.arange(m) / SR
        u = tt / d
        f = np.where(u < 0.35, f0 + (f_pk - f0) * (u / 0.35), f_pk + (f1 - f_pk) * ((u - 0.35) / 0.65))
        f *= 1.0 + 0.012 * np.sin(TWO_PI * 22.0 * tt)
        ph = TWO_PI * np.cumsum(f) / SR
        sig = (np.sin(ph) + 0.28 * np.sin(2.0 * ph) + 0.1 * np.sin(3.0 * ph))
        sig += S.fft_filter(rng.standard_normal(m), lo=1200, hi=3200) * 0.08
        env = np.sin(np.pi * u) ** 1.3
        S.place_stereo(out, sig * env * 0.45, start, pan, 1.0)
    return S.oneshot(S.room(out, wet=0.25, seconds=0.65, rt60=0.55, seed=65), -6.0, fade_out=0.09)


MUSIC = {
    "music-sails-voyage": (
        arrange_voyage,
        {"lead": 1.0, "chords": 0.5, "bass": 0.72, "drums": 0.88},
        {"lead": 0.25, "chords": 0.24, "bass": 0.05, "drums": 0.1},
        1.4,
    ),
    "music-sails-shanty": (
        arrange_shanty,
        {"lead": 1.0, "brass": 0.72, "chords": 0.52, "bass": 0.74, "drums": 0.86},
        {"lead": 0.24, "brass": 0.26, "chords": 0.22, "bass": 0.05, "drums": 0.1},
        1.4,
    ),
    "music-sails-horizon": (
        arrange_horizon,
        {"lead": 0.95, "crew": 0.98, "chords": 0.5, "bass": 0.72, "drums": 0.84},
        {"lead": 0.25, "crew": 0.34, "chords": 0.24, "bass": 0.05, "drums": 0.1},
        1.55,
    ),
}

SFX = {
    "sfx-cannon": sfx_cannon,
    "sfx-enemy-cannon": sfx_enemy_cannon,
    "sfx-splash": sfx_splash,
    "sfx-hit-ship": sfx_hit_ship,
    "sfx-hit-dock": sfx_hit_dock,
    "sfx-hit-building": sfx_hit_building,
    "sfx-sunk": sfx_sunk,
    "sfx-collapse": sfx_collapse,
    "sfx-hull-hit": sfx_hull_hit,
    "sfx-wrecked": sfx_wrecked,
    "sfx-bump": sfx_bump,
    "sfx-coins": sfx_coins,
    "sfx-coins-big": sfx_coins_big,
    "sfx-debris-collected": sfx_debris_collected,
    "sfx-bell": sfx_bell,
    "sfx-finish": sfx_finish,
    "sfx-horn": sfx_horn,
    "sfx-anchor-drop": sfx_anchor_drop,
    "sfx-anchor-weigh": sfx_anchor_weigh,
    "sfx-thunder": sfx_thunder,
    "sfx-ghost-appear": sfx_ghost_appear,
    "sfx-ghost-banish": sfx_ghost_banish,
    "sfx-click": sfx_click,
    "sfx-gull": sfx_gull,
}


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--sf2", required=True)
    ap.add_argument("--wav-dir", required=True)
    ap.add_argument("--only", nargs="*")
    args = ap.parse_args()
    wav_dir = pathlib.Path(args.wav_dir)
    wav_dir.mkdir(parents=True, exist_ok=True)
    info = {"soundfont": "FluidR3_GM2-2.sf2 (Frank Wen, MIT; nixpkgs soundfont-fluid)"}
    for name, (arr, gains, sends, rev) in MUSIC.items():
        if args.only and name not in args.only:
            continue
        print("rendering", name, flush=True)
        info[name] = render_music_track(name, arr, args.sf2, wav_dir, gains, sends, rev)
    with tempfile.TemporaryDirectory() as tmp:
        for name, fn in SFX.items():
            if args.only and name not in args.only:
                continue
            print("rendering", name, flush=True)
            rng = np.random.default_rng(zlib.crc32(name.encode()))
            audio = fn(args.sf2, rng, tmp)
            S.write_wav(wav_dir / f"{name}.wav", audio)
            info[name] = {
                "seconds": round(audio.shape[1] / SR, 4),
                "rms_dbfs": round(S.db(np.sqrt(np.mean(audio ** 2))), 2),
                "peak_dbfs": round(S.db(np.max(np.abs(audio))), 2),
            }
    (wav_dir / "render-info.json").write_text(json.dumps(info, indent=2) + "\n")


if __name__ == "__main__":
    main()
