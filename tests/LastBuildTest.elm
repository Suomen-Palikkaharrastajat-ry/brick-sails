module LastBuildTest exposing (suite)

{-| The build a page sails when it is opened without a build in its link: the
last used (newest saved) build, after the saved builds arrive at start-up. A
build in the link is never replaced, and without a saved build the starter
hull stays.
-}

import Dict
import Expect
import Game.BuildHistory as BuildHistory
import Main exposing (Flags, Model, Msg(..))
import Sails.Editor as Editor
import Sails.Ingest as Ingest
import Test exposing (Test, describe, test)


flagsWith : String -> Flags
flagsWith hash =
    { savedAudioMuted = True
    , savedLeaderboardJson = ""
    , ldrawBase = "https://catalog.palikkaharrastajat.fi/raw"
    , ldrawFallbackBase = "https://catalog.palikkaharrastajat.fi/raw"
    , initialHash = hash
    , predecodedInitialBytes = Nothing
    , language = "en"
    , supportsPointerEvents = True
    , baseUrl = "https://ohoi.palikkaharrastajat.fi/"
    , reducedMotion = False
    }


{-| The first and second starter hulls, both rigged, with their links.
-}
hulls : ( ( Editor.Base, String ), ( Editor.Base, String ) )
hulls =
    case Editor.bases of
        first :: second :: _ ->
            ( ( first, Ingest.encodeShipLink first.document ), ( second, Ingest.encodeShipLink second.document ) )

        _ ->
            Debug.todo "two starter hulls"


historyWith : List ( Editor.Base, String ) -> String
historyWith builds =
    builds
        |> List.foldl
            (\( base, code ) history ->
                BuildHistory.record { code = code, base = base.id, parts = 1, savedAt = 0, session = 0 } history
            )
            BuildHistory.empty
        |> BuildHistory.toJson


{-| The link of the ship the model sails (its document, under its name).
-}
sailedLink : Model -> Maybe String
sailedLink model =
    Dict.get model.boat.name model.documents |> Maybe.map Ingest.encodeShipLink


suite : Test
suite =
    describe "the build sailed without a build in the link"
        [ test "the newest saved build replaces the starter hull" <|
            \_ ->
                let
                    ( _, ( second, secondCode ) ) =
                        hulls

                    start =
                        Tuple.first (Main.init (flagsWith ""))

                    loaded =
                        Tuple.first (Main.update (BuildHistoryLoaded (historyWith [ ( second, secondCode ) ])) start)
                in
                Expect.all
                    [ \m -> m.awaitingLastBuild |> Expect.equal False
                    , \m -> sailedLink m |> Expect.equal (Just secondCode)
                    , \m -> m.draft |> Maybe.map (Tuple.first >> .id) |> Expect.equal (Just second.id)
                    ]
                    loaded
        , test "a build in the link is kept" <|
            \_ ->
                let
                    ( ( _, firstCode ), ( second, secondCode ) ) =
                        hulls

                    start =
                        Tuple.first (Main.init (flagsWith firstCode))

                    loaded =
                        Tuple.first (Main.update (BuildHistoryLoaded (historyWith [ ( second, secondCode ) ])) start)
                in
                Expect.all
                    [ \m -> m.awaitingLastBuild |> Expect.equal False
                    , \m -> sailedLink m |> Expect.equal (sailedLink start)
                    ]
                    loaded
        , test "a room link is joined, not replaced by the last build" <|
            \_ ->
                let
                    start =
                        Tuple.first (Main.init (flagsWith "#room=ABCD"))

                    ( _, ( second, secondCode ) ) =
                        hulls

                    loaded =
                        Tuple.first (Main.update (BuildHistoryLoaded (historyWith [ ( second, secondCode ) ])) start)
                in
                loaded.awaitingLastBuild |> Expect.equal False
        , test "without a saved build the starter hull stays" <|
            \_ ->
                let
                    start =
                        Tuple.first (Main.init (flagsWith ""))

                    loaded =
                        Tuple.first (Main.update (BuildHistoryLoaded (historyWith [])) start)
                in
                Expect.all
                    [ \m -> m.awaitingLastBuild |> Expect.equal False
                    , \m -> sailedLink m |> Expect.equal (sailedLink start)
                    ]
                    loaded
        ]
