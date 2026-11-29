module MusicMuteTest exposing (suite)

{-| The music has its own mute, apart from the sound effects' mute: the music
button flips only `musicMuted`, the effects' mute flips only `audioMuted`, and
each one can be on without the other.
-}

import Expect
import I18n exposing (Language(..))
import Pages.Sail as Sail exposing (SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Test exposing (Test, describe, test)


fresh : Sail.SailModel
fresh =
    Sail.initSail En Boats.default Archipelago.defaultCourse False Nothing Nothing { available = False, enabled = False } 800 600


after : SailMsg -> Sail.SailModel -> Sail.SailModel
after msg model =
    Tuple.first (Sail.update msg model)


suite : Test
suite =
    describe "Music and effects mute"
        [ test "both start unmuted" <|
            \_ ->
                ( fresh.musicMuted, fresh.audioMuted )
                    |> Expect.equal ( False, False )
        , test "the music button flips only musicMuted" <|
            \_ ->
                let
                    m =
                        after ToggleMusic fresh
                in
                ( m.musicMuted, m.audioMuted )
                    |> Expect.equal ( True, False )
        , test "the music button flips back on a second press" <|
            \_ ->
                let
                    m =
                        after ToggleMusic (after ToggleMusic fresh)
                in
                ( m.musicMuted, m.audioMuted )
                    |> Expect.equal ( False, False )
        , test "the effects mute flips only audioMuted" <|
            \_ ->
                let
                    m =
                        after ToggleMute fresh
                in
                ( m.musicMuted, m.audioMuted )
                    |> Expect.equal ( False, True )
        , test "the effects mute and the music mute can both be on" <|
            \_ ->
                let
                    m =
                        after ToggleMusic (after ToggleMute fresh)
                in
                ( m.musicMuted, m.audioMuted )
                    |> Expect.equal ( True, True )
        , test "a music mute set from the page holds, and does not touch the effects" <|
            \_ ->
                let
                    m =
                        Sail.setMusicMuted True fresh
                in
                ( m.musicMuted, m.audioMuted )
                    |> Expect.equal ( True, False )
        , test "a restart keeps the music mute" <|
            \_ ->
                after RestartCourse (Sail.setMusicMuted True fresh)
                    |> .musicMuted
                    |> Expect.equal True
        ]
