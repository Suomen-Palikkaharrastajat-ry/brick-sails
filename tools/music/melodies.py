"""Public-domain traditional sea-shanty melodies used by Brick Sails.

Note data only: each melody is a list of (midi_pitch, duration_in_quarter_notes);
None as pitch means a rest. Only the bare traditional melody line is used;
all harmony, bass, rhythm, and band arrangements are written in render.py.

Source:
Richard Runciman Terry (ed.), *The Shanty Book, Part I: Sailor Shanties*,
London: J. Curwen & Sons, 1921 (Project Gutenberg eBook #20774, public domain;
published before 1929 and editor died in 1938).
"""

DRUNKEN_SAILOR = dict(
    title="What shall we do with the drunken sailor? (trad.)",
    beats_per_bar=2.0,
    pickup=0.0,
    notes=[
        # verse
        (69, 0.5), (69, 0.25), (69, 0.25), (69, 0.5), (69, 0.25), (69, 0.25),
        (69, 0.5), (62, 0.5), (65, 0.5), (69, 0.5),
        (67, 0.5), (67, 0.25), (67, 0.25), (67, 0.5), (67, 0.25), (67, 0.25),
        (67, 0.5), (60, 0.5), (64, 0.5), (67, 0.5),
        (69, 0.5), (69, 0.25), (69, 0.25), (69, 0.5), (69, 0.25), (69, 0.25),
        (69, 0.5), (71, 0.5), (72, 0.5), (74, 0.5),
        (72, 0.5), (69, 0.5), (67, 0.5), (64, 0.5), (62, 1.0), (62, 1.0),
        # chorus
        (69, 1.0), (69, 0.75), (69, 0.25), (69, 0.5), (62, 0.5), (65, 0.5), (69, 0.5),
        (67, 1.0), (67, 0.75), (67, 0.25), (67, 0.5), (60, 0.5), (64, 0.5), (67, 0.5),
        (69, 1.0), (69, 0.75), (69, 0.25), (69, 0.5), (71, 0.5), (72, 0.5), (74, 0.5),
        (72, 0.5), (69, 0.5), (67, 0.5), (64, 0.5), (62, 1.0), (62, 1.0),
    ],
)

BLOW_THE_MAN_DOWN = dict(
    title="Blow the man down (trad.)",
    beats_per_bar=3.0,
    pickup=1.0,
    notes=[
        (63, 0.5), (67, 0.5),
        (70, 0.75), (72, 0.25), (70, 0.5), (67, 0.5), (63, 0.5), (67, 0.5),
        (70, 0.5), (72, 0.5), (70, 0.5), (67, 0.5), (63, 0.5), (67, 0.5),
        (70, 1.5), (72, 1.5),
        (68, 0.75), (67, 0.25), (68, 0.5), (65, 1.0), (67, 0.5),
        (68, 0.75), (67, 0.25), (68, 0.5), (65, 0.5), (62, 0.5), (65, 0.5),
        (68, 0.5), (67, 0.5), (65, 0.5), (72, 1.0), (75, 0.5),
        (70, 0.25), (70, 0.75), (70, 0.5), (70, 1.0), (68, 0.5),
        (67, 0.75), (65, 0.25), (67, 0.5), (63, 0.5),
    ],
)
