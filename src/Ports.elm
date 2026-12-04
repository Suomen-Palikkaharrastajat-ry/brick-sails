port module Ports exposing
    ( buildHistoryLoaded
    , clearVoyageSnapshot
    , clipboardRead
    , clipboardReadFailed
    , deleteSavedGame
    , difficultyLoaded
    , downloadStudioIo
    , modelThumbnailLoaded
    , musicMutedLoaded
    , playSfx
    , plotHistoryLoaded
    , qualityLoaded
    , qualityStepDown
    , qualityTierChanged
    , readClipboard
    , requestModelThumbnails
    , requestThumbnails
    , safeModeChanged
    , saveBuildHistory
    , saveDifficulty
    , savePlotHistory
    , saveSavedGame
    , saveVoyageSnapshot
    , savedGameLoaded
    , setMusicMuted
    , thumbnailLoaded
    , updateAudioState
    , voyageInProgress
    , voyageSnapshotFound
    , windowBlurred
    )

{-| Ports of Brick Sails whose payload is its own: the procedural Web Audio
telemetry and one-shot sounds `audio.js` plays, the part and model pictures
of the ship editor, its saved build history, the saved sea setting
(`Sails.Difficulty`), reading a shared build from the
clipboard, downloading the build as a BrickLink Studio file and marking a
voyage in progress (`voyage-flag.js`), the safe mode after a crash
(`crash-guard.js`), and the window losing focus. Every other port the game uses is shared by the Brick
Frame games and lives in `Game.Ports`.
-}

import Json.Decode


{-| Stream continuous ship audio telemetry to the procedural Web Audio synthesizer.
-}
port updateAudioState :
    { active : Bool
    , windGain : Float
    , windHz : Float
    , washGain : Float
    , washHz : Float
    , hullGain : Float
    , toneHz : Float
    , toneGain : Float
    }
    -> Cmd msg


{-| Trigger a discrete one-shot sound effect.
-}
port playSfx : Json.Decode.Value -> Cmd msg


{-| Ask the shared thumbnail pipeline (`initThumbnails` in `main.js`) for a
picture of each part in a colour, for the ship editor's dock.
-}
port requestThumbnails : List { file : String, color : Int, rgb : List Float } -> Cmd msg


{-| A rendered part picture (a data URL) from the thumbnail pipeline.
-}
port thumbnailLoaded : ({ file : String, color : Int, url : String } -> msg) -> Sub msg


{-| Ask the shared thumbnail pipeline for a picture of a whole model (a
starter hull, a saved build), see `Game.ModelPreview`.
-}
port requestModelThumbnails : List { key : String, text : String, colours : List { code : Int, rgb : List Float } } -> Cmd msg


{-| A rendered model picture (a data URL), under the key it was asked for.
-}
port modelThumbnailLoaded : ({ key : String, url : String } -> msg) -> Sub msg


{-| Save the ship editor's build history (`Game.BuildHistory.toJson`) in
localStorage (`main.js`).
-}
port saveBuildHistory : String -> Cmd msg


{-| The saved build history, sent by `main.js` once the app has started (an
empty string when there is none or storage is blocked).
-}
port buildHistoryLoaded : (String -> msg) -> Sub msg


{-| Save the building editor's history (`Game.BuildHistory.toJson`) in
localStorage (`main.js`), apart from the ship editor's.
-}
port savePlotHistory : String -> Cmd msg


{-| The saved building history, sent by `main.js` once the app has started (an
empty string when there is none or storage is blocked).
-}
port plotHistoryLoaded : (String -> msg) -> Sub msg


{-| Save the shipyard's sea setting (`Sails.Difficulty.toString`) in
localStorage (`main.js`).
-}
port saveDifficulty : String -> Cmd msg


{-| The saved sea setting, sent by `main.js` once the app has started (an
empty string when there is none or storage is blocked; `Main` then keeps
`Sails.Difficulty.default`).
-}
port difficultyLoaded : (String -> msg) -> Sub msg


{-| Read the text on the clipboard (`navigator.clipboard.readText` in
`main.js`), for the ship editor's paste button. The answer comes back as
`clipboardRead` or `clipboardReadFailed`.
-}
port readClipboard : () -> Cmd msg


{-| The text read from the clipboard.
-}
port clipboardRead : (String -> msg) -> Sub msg


{-| The clipboard could not be read: `"denied"` (the browser or the player
refused the permission), `"unsupported"` (no clipboard API) or `"failed"`.
-}
port clipboardReadFailed : (String -> msg) -> Sub msg


{-| Download the build as a BrickLink Studio `.io` archive: `main.js` zips the
LDraw text as its `model.ldr` (as Brick Play does) and hands the browser the
file.
-}
port downloadStudioIo : { filename : String, ldrText : String } -> Cmd msg


{-| A voyage started (`True`) or ended normally (`False`): `main.js` keeps a
sessionStorage flag (`voyage-flag.js`), so a page load that finds it still set
knows the browser killed the tab mid-voyage.
-}
port voyageInProgress : Bool -> Cmd msg


{-| Keep the saved game (`Sails.SavedGame.toJsonString`) in localStorage
(`main.js`). It stays until the player deletes it or the voyage ends.
-}
port saveSavedGame : String -> Cmd msg


{-| Delete the saved game from localStorage.
-}
port deleteSavedGame : () -> Cmd msg


{-| The saved game the browser kept, sent once at start-up ("" when none).
-}
port savedGameLoaded : (String -> msg) -> Sub msg


{-| Keep the voyage's snapshot (`Sails.VoyageSnapshot.toJsonString`) in
localStorage (`voyage-snapshot.js`), so a crashed page can resume the voyage.
Sent while racing, every few seconds of voyage time and when the window loses
focus.
-}
port saveVoyageSnapshot : String -> Cmd msg


{-| Remove the saved voyage snapshot: the voyage ended normally, or it has
just been resumed.
-}
port clearVoyageSnapshot : () -> Cmd msg


{-| The snapshot saved before a crash, sent by `main.js` once the app has
started, only when the previous page did not end normally (`crash-guard.js`).
Nothing is resumed until the player starts the same course (`Main`).
-}
port voyageSnapshotFound : (String -> msg) -> Sub msg


{-| The window lost focus (`blur` on `window` in `main.js`): the key-ups of
keys held then go elsewhere, so the voyage lets go of its held controls.
-}
port windowBlurred : (() -> msg) -> Sub msg


{-| The previous page did not end normally (iOS killed it, most likely for
memory, and reloaded it): `main.js` sends `True` once at start-up
(`crash-guard.js`), and this load draws the voyage's canvas at a lower
resolution (`Pages.Sail.setSafeMode`).
-}
port safeModeChanged : (Bool -> msg) -> Sub msg


{-| The music's mute (the HUD's music button), saved in localStorage by
`main.js`. Only the music bus is silenced: effects and ambience keep playing.
-}
port setMusicMuted : Bool -> Cmd msg


{-| The saved music mute, handed to Elm once at start-up by `main.js`.
-}
port musicMutedLoaded : (Bool -> msg) -> Sub msg


{-| The detected or saved starting quality tier (`"high"`, `"balanced"`, or
`"low"`), sent by `main.js` at start-up.
-}
port qualityLoaded : (String -> msg) -> Sub msg


{-| Sent by `main.js`'s resource monitor when heap or WebGL mesh cache
pressure warrants stepping graphics quality down one tier.
-}
port qualityStepDown : (String -> msg) -> Sub msg


{-| Inform `main.js` whenever Elm changes the active quality tier (`"high"`,
`"balanced"`, `"low"`), so audio and persistence stay in sync.
-}
port qualityTierChanged : String -> Cmd msg
