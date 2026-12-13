# tools/music: Brick Sails sea-shanty soundtrack & SFX generator

Generates all pre-rendered `.ogg` (Vorbis) and `.m4a` (AAC fallback for older Safari/iOS) audio assets shipped in `public/audio/`.

## Regenerate

From the repository root (requires only Nix):

```sh
tools/music/build.sh
```

## Assets

### Music Loops (seamless circular renders, `-q:a 2` OGG / `96k` M4A)
- `music-sails-voyage`: *Blow the Man Down* (trad.), G major 2/4 shuffle march (~60s) — violin, accordion, recorder whistle fills, tuba, acoustic bass, deck percussion.
- `music-sails-shanty`: *What Shall We Do with the Drunken Sailor?* (trad.), D dorian 2/4 (~62s) — accordion, fiddle, recorder breakdown, brass lift, tuba, deck percussion.
- `music-sails-horizon`: Original call-and-response open-sea shanty, C major 4/4 (~64s) — accordion/fiddle call, choir/brass crew response, tuba, tambourine/drums.

### Sound Effects (`-q:a 4` OGG / `128k` M4A)
All 21 `Sails.Sound` cues (`sfx-cannon`, `sfx-enemy-cannon`, `sfx-splash`, `sfx-hit-ship`, `sfx-hit-dock`, `sfx-hit-building`, `sfx-sunk`, `sfx-collapse`, `sfx-hull-hit`, `sfx-wrecked`, `sfx-bump`, `sfx-coins`, `sfx-coins-big`, `sfx-debris-collected`, `sfx-bell`, `sfx-finish`, `sfx-horn`, `sfx-anchor-drop`, `sfx-anchor-weigh`, `sfx-thunder`, `sfx-ghost-appear`, `sfx-ghost-banish`) plus `sfx-click` and `sfx-gull`.

## Sources & Credit

- Traditional melodies (*Blow the Man Down*, *Drunken Sailor*) from R. R. Terry, *The Shanty Book* (1921, public domain).
- *Horizon* is an original melody and arrangement.
- Rendered with the Fluid (R3) GM SoundFont by Frank Wen (MIT; nixpkgs `soundfont-fluid`) and NumPy physical synthesis.
