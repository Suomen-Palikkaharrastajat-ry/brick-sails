module DifficultyTest exposing (suite)

{-| The sea setting of the shipyard menu (`Sails.Difficulty`): how many
hostile and peaceful ships each of its four settings puts out, that the
default is the full hostile fleet the game always had, that an empty sea
and a peaceful one sail without trouble (nothing to board, fire, sink or
count), and that the setting reaches the voyage from the menu and stays
through a restart and the way back to the menu.
-}

import Expect
import Game.MapParams as MapParams
import Game.Multiplayer as Multiplayer exposing (Role(..), RoomState, RoomStatus(..))
import I18n exposing (Language(..))
import Main exposing (Flags, Model, Msg(..))
import Math.Vector3 as Vec3
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Coins as Coins
import Sails.Difficulty as Difficulty exposing (Difficulty(..))
import Sails.GhostShip as GhostShip
import Sails.I18n as T
import Sails.Pirates as Pirates exposing (Pirate)
import Sails.Types exposing (Course)
import Test exposing (Test, describe, test)


course : Course
course =
    Archipelago.defaultCourse


seeds : List Int
seeds =
    [ 1, 2, 3, 42, 777, 12345, 99991, 2024 ]


{-| Every seat's course of a few maps of each biome.
-}
someCourses : List Course
someCourses =
    MapParams.allBiomes
        |> List.concatMap (\b -> List.map (\seed -> MapParams.resolve { biome = MapParams.Exactly b, season = MapParams.Any, weather = MapParams.Any, seed = seed }) (List.range 1 4))
        |> List.concatMap (Archipelago.generate >> Archipelago.seatCourses)


fresh : SailModel
fresh =
    Sail.initSail En Boats.default course True Nothing Nothing { available = False, enabled = False } 800 600


voyageOn : Difficulty -> SailModel
voyageOn difficulty =
    Sail.setDifficulty difficulty fresh


frame : Float
frame =
    1 / 60


step : SailModel -> SailModel
step m =
    Tuple.first (Sail.update (Tick (frame * 1000)) m)


steps : Int -> SailModel -> SailModel
steps n m =
    List.foldl (\_ x -> step x) m (List.range 1 n)


{-| The boat put on a ship's track at the time of the next frame, stopped.
-}
moveOnto : Pirate -> SailModel -> SailModel
moveOnto p m =
    let
        s =
            m.state
    in
    { m | state = { s | position = (Pirates.stateAt (m.simTime + frame) p).position, speed = 0 } }


{-| A cannon ball of the boat's dropped just above a ship, coming down on it
in the next frame.
-}
ballOnto : Pirate -> SailModel -> SailModel
ballOnto p m =
    let
        at =
            (Pirates.stateAt (m.simTime + frame) p).position
    in
    { m | cannonballs = [ { id = 99, sourceSlot = 1, position = Vec3.add at (Vec3.vec3 0 1.5 0), velocity = Vec3.vec3 0 0 0, age = 0 } ] }


{-| The run as the last harbour is reached, then one frame for the ending.
-}
finished : SailModel -> SailModel
finished m =
    let
        p =
            m.progress
    in
    step { m | progress = { p | finished = True, elapsedSeconds = 50, coins = 40, currentWaypointIndex = p.totalWaypoints } }


{-| A room of two seen from the host's seat, with no other player listed.
-}
room : RoomStatus -> RoomState
room status =
    { roomId = "CREW42"
    , courseId = "island-loop"
    , role = HostCommentator
    , mySlot = 1
    , status = status
    , countdown = 0
    , players = []
    , maxPlayers = 2
    , events = []
    }


flags : Flags
flags =
    { savedAudioMuted = True
    , savedLeaderboardJson = ""
    , ldrawBase = "https://catalog.palikkaharrastajat.fi/raw"
    , ldrawFallbackBase = "https://catalog.palikkaharrastajat.fi/raw"
    , initialHash = ""
    , predecodedInitialBytes = Nothing
    , language = "en"
    , supportsPointerEvents = True
    , baseUrl = "https://ohoi.palikkaharrastajat.fi/"
    , reducedMotion = False
    }


run : List Msg -> Model
run msgs =
    List.foldl (\msg m -> Tuple.first (Main.update msg m)) (Tuple.first (Main.init flags)) msgs


{-| The hostile and peaceful ship counts of the voyage open in the app.
-}
shipsAtSea : Model -> Maybe ( Int, Int )
shipsAtSea model =
    Maybe.map (\s -> ( List.length s.pirates, List.length s.traffic )) model.sailModel


suite : Test
suite =
    describe "The sea setting"
        [ describe "fleet config"
            [ test "the four settings in the menu's order, the emptiest first" <|
                \_ -> Expect.equal [ NoNpcs, FriendlyNpcs, FewHostile, Hostile ] Difficulty.all
            , test "each setting's hostile ships, peaceful ships and ghost ship" <|
                \_ ->
                    Difficulty.all
                        |> List.map Difficulty.fleetConfig
                        |> Expect.equal
                            [ { hostileShips = 0, peacefulShips = 0, ghostShip = False }
                            , { hostileShips = 0, peacefulShips = 2, ghostShip = False }
                            , { hostileShips = 2, peacefulShips = 0, ghostShip = True }
                            , { hostileShips = 6, peacefulShips = 0, ghostShip = True }
                            ]
            , test "the default is the full hostile fleet, as the game always was" <|
                \_ ->
                    Expect.equal ( Hostile, Pirates.fleetSize, Pirates.fleetSize )
                        ( Difficulty.default, (Difficulty.fleetConfig Difficulty.default).hostileShips, (Difficulty.fleetConfig Difficulty.default).hostileShips )
            , test "the button steps through every setting and back round" <|
                \_ ->
                    List.map Difficulty.next Difficulty.all
                        |> Expect.equal [ FriendlyNpcs, FewHostile, Hostile, NoNpcs ]
            , test "a saved setting reads back as itself" <|
                \_ ->
                    List.map (Difficulty.toString >> Difficulty.fromString) Difficulty.all
                        |> Expect.equal (List.map Just Difficulty.all)
            , test "a saved setting that cannot be read is no setting" <|
                \_ -> Expect.equal [ Nothing, Nothing, Nothing ] (List.map Difficulty.fromString [ "", "HOSTILE", "pirates" ])
            , test "every setting has its own name in both languages" <|
                \_ ->
                    [ En, Fi ]
                        |> List.map (\l -> List.map (T.difficultyName l) Difficulty.all |> dedupe |> List.length)
                        |> Expect.equal [ 4, 4 ]
            ]
        , describe "fleets"
            [ test "the full hostile fleet is the race's fleet, ship for ship, on many courses and seeds" <|
                \_ ->
                    someCourses
                        |> List.all
                            (\c ->
                                List.all
                                    (\seed -> Pirates.fleetWith (Difficulty.fleetConfig Hostile) seed c == { hostile = Pirates.fleet seed c, peaceful = [] })
                                    seeds
                            )
                        |> Expect.equal True
            , test "each setting puts out its ships on the default course" <|
                \_ ->
                    Difficulty.all
                        |> List.map
                            (\d ->
                                let
                                    ships =
                                        Pirates.fleetWith (Difficulty.fleetConfig d) 42 course
                                in
                                ( List.length ships.hostile, List.length ships.peaceful )
                            )
                        |> Expect.equal [ ( 0, 0 ), ( 0, 2 ), ( 2, 0 ), ( 6, 0 ) ]
            , test "a few hostile ships are the first ships of the full fleet" <|
                \_ ->
                    seeds
                        |> List.all
                            (\seed ->
                                List.all (\p -> List.member p (Pirates.fleet seed course))
                                    (Pirates.fleetWith (Difficulty.fleetConfig FewHostile) seed course).hostile
                            )
                        |> Expect.equal True
            , test "hostile and peaceful ships share no patrol spot" <|
                \_ ->
                    let
                        ships =
                            Pirates.fleetWith { hostileShips = 3, peacefulShips = 3 } 42 course

                        ids =
                            List.map .id (ships.hostile ++ ships.peaceful)
                    in
                    Expect.equal ( 6, 6 ) ( List.length ids, List.length (dedupe ids) )
            , test "counts below 0 are none and the two together are at most a full fleet" <|
                \_ ->
                    let
                        count cfg =
                            Pirates.fleetWith cfg 42 course |> (\s -> ( List.length s.hostile, List.length s.peaceful ))
                    in
                    Expect.equal [ ( 0, 0 ), ( 6, 0 ), ( 4, 2 ) ]
                        [ count { hostileShips = -3, peacefulShips = -1 }
                        , count { hostileShips = 20, peacefulShips = 5 }
                        , count { hostileShips = 4, peacefulShips = 9 }
                        ]
            , test "the coin target counts only the hostile ships to sink" <|
                \_ ->
                    Expect.equal
                        ( Coins.courseTargetWith Pirates.fleetSize course, Coins.courseTargetWith Pirates.fleetSize course - Coins.pirateSunk * Pirates.fleetSize )
                        ( Coins.courseTargetWith Pirates.fleetSize course, Coins.courseTargetWith 0 course )
            ]
        , describe "on the default sea"
            [ test "setting the default leaves a voyage exactly as it was" <|
                \_ -> Expect.equal fresh (Sail.setDifficulty Hostile fresh)
            , test "a voyage starts on the default sea" <|
                \_ -> Expect.equal ( Hostile, 6, 0 ) ( fresh.difficulty, List.length fresh.pirates, List.length fresh.traffic )
            , test "the ending counts on the whole fleet" <|
                \_ -> Expect.equal (Just (Coins.courseTargetWith Pirates.fleetSize course)) (Maybe.map .coinTarget (finished fresh).ending)
            ]
        , describe "on an empty sea"
            [ test "no ships, and the ghost ship is gone for good" <|
                \_ ->
                    let
                        m =
                            voyageOn NoNpcs
                    in
                    Expect.equal ( ( [], [] ), ( True, False ) ) ( ( m.pirates, m.traffic ), ( m.ghostShip.banished, GhostShip.canTarget m.ghostShip ) )
            , test "the ghost ship does not rise even in a storm" <|
                \_ ->
                    let
                        m =
                            voyageOn NoNpcs

                        w =
                            m.weather

                        ( ghost, appeared, _ ) =
                            GhostShip.step 5 { w | squall = 1 } [] m.ghostShip
                    in
                    Expect.equal ( False, False ) ( ghost.active, appeared )
            , test "a voyage sails on with nothing sunk, boarded or fired at the boat" <|
                \_ ->
                    let
                        m =
                            steps 300 (voyageOn NoNpcs)
                    in
                    Expect.equal ( ( 0, [] ), ( 0, 0 ), [] )
                        ( ( m.progress.shipsSunk, m.piratesSunk ), ( m.pirateCooldown, m.progress.coins ), List.filter (\b -> b.sourceSlot >= Pirates.shipSlot 0) m.cannonballs )
            , test "the ending counts on no ships to sink" <|
                \_ -> Expect.equal (Just (Coins.courseTargetWith 0 course)) (Maybe.map .coinTarget (finished (voyageOn NoNpcs)).ending)
            , test "sailing again keeps the sea empty" <|
                \_ ->
                    let
                        again =
                            Tuple.first (Sail.update RestartCourse (voyageOn NoNpcs))
                    in
                    Expect.equal ( NoNpcs, ( [], [] ), True ) ( again.difficulty, ( again.pirates, again.traffic ), again.ghostShip.banished )
            ]
        , describe "on a peaceful sea"
            [ test "two peaceful ships, none hostile, no ghost ship" <|
                \_ ->
                    let
                        m =
                            voyageOn FriendlyNpcs
                    in
                    Expect.equal ( 0, 2, True ) ( List.length m.pirates, List.length m.traffic, m.ghostShip.banished )
            , test "a peaceful ship alongside never boards the boat" <|
                \_ ->
                    case (voyageOn FriendlyNpcs).traffic of
                        p :: _ ->
                            let
                                start =
                                    moveOnto p (steps 200 (voyageOn FriendlyNpcs))

                                after =
                                    List.foldl (\_ x -> step (moveOnto p x)) start (List.range 1 60)
                            in
                            Expect.equal ( 0, 0 ) ( after.pirateCooldown, after.progress.coins - start.progress.coins )

                        [] ->
                            Expect.fail "no peaceful ships"
            , test "a peaceful ship never fires at the boat" <|
                \_ ->
                    case (voyageOn FriendlyNpcs).traffic of
                        p :: _ ->
                            let
                                -- Ten seconds next to it, more than any
                                -- reload: the count of frames with one of its
                                -- balls in the air.
                                ( _, shotFrames ) =
                                    List.foldl
                                        (\_ ( x, n ) ->
                                            let
                                                y =
                                                    step (moveOnto p x)
                                            in
                                            ( y
                                            , if List.any (\b -> b.sourceSlot >= Pirates.shipSlot 0) y.cannonballs then
                                                n + 1

                                              else
                                                n
                                            )
                                        )
                                        ( voyageOn FriendlyNpcs, 0 )
                                        (List.range 1 600)
                            in
                            Expect.equal 0 shotFrames

                        [] ->
                            Expect.fail "no peaceful ships"
            , test "a cannon ball cannot sink a peaceful ship or win coins off it" <|
                \_ ->
                    case (voyageOn FriendlyNpcs).traffic of
                        p :: _ ->
                            let
                                m =
                                    steps 200 (voyageOn FriendlyNpcs)

                                hit =
                                    List.foldl (\_ x -> step (ballOnto p x)) m (List.range 1 (Pirates.hitsToSink + 1))
                            in
                            Expect.equal ( ( [], 0 ), ( 2, m.progress.coins ) )
                                ( ( hit.piratesSunk, hit.progress.shipsSunk ), ( List.length hit.traffic, hit.progress.coins ) )

                        [] ->
                            Expect.fail "no peaceful ships"
            , test "sailing again brings the same peaceful sea" <|
                \_ ->
                    let
                        again =
                            Tuple.first (Sail.update RestartCourse (voyageOn FriendlyNpcs))
                    in
                    Expect.equal ( FriendlyNpcs, 0, 2 ) ( again.difficulty, List.length again.pirates, List.length again.traffic )
            ]
        , describe "in a room"
            [ test "the host's start keeps every ship's own setting" <|
                \_ ->
                    let
                        inRoom d =
                            Sail.initSail En Boats.default course True Nothing (Just (room InRace)) { available = False, enabled = False } 800 600
                                |> Sail.setDifficulty d

                        started d =
                            Tuple.first (Sail.update (UpdateMultiplayerRoom (room (Multiplayer.Countdown 3))) (inRoom d))
                    in
                    List.map (\d -> started d |> (\m -> ( m.difficulty, List.length m.pirates, List.length m.traffic ))) Difficulty.all
                        |> Expect.equal [ ( NoNpcs, 0, 0 ), ( FriendlyNpcs, 0, 2 ), ( FewHostile, 2, 0 ), ( Hostile, 6, 0 ) ]
            , test "on the default sea the host's start brings the room's fleet, as before" <|
                \_ ->
                    let
                        m =
                            Sail.initSail En Boats.default course True Nothing (Just (room InRace)) { available = False, enabled = False } 800 600

                        started =
                            Tuple.first (Sail.update (UpdateMultiplayerRoom (room (Multiplayer.Countdown 3))) m)
                    in
                    Expect.equal m.pirates started.pirates
            ]
        , describe "a few hostile ships"
            [ test "two hostile ships and the ghost ship in a storm" <|
                \_ ->
                    let
                        m =
                            voyageOn FewHostile
                    in
                    Expect.equal ( 2, 0, False ) ( List.length m.pirates, List.length m.traffic, m.ghostShip.banished )
            , test "the ending counts on two ships to sink" <|
                \_ -> Expect.equal (Just (Coins.courseTargetWith 2 course)) (Maybe.map .coinTarget (finished (voyageOn FewHostile)).ending)
            , test "a hostile ship alongside does board the boat (the peaceful test is no fluke)" <|
                \_ ->
                    case (voyageOn FewHostile).pirates of
                        p :: _ ->
                            let
                                start =
                                    moveOnto p (steps 200 (voyageOn FewHostile))

                                after =
                                    List.foldl (\_ x -> step (moveOnto p x)) start (List.range 1 60)
                            in
                            Expect.notEqual ( 0, 0 ) ( after.pirateCooldown, after.progress.coins - start.progress.coins )

                        [] ->
                            Expect.fail "none"
            , test "the same cannon balls sink a hostile ship" <|
                \_ ->
                    case (voyageOn FewHostile).pirates of
                        p :: _ ->
                            let
                                m =
                                    steps 200 (voyageOn FewHostile)

                                hit =
                                    List.foldl (\_ x -> step (ballOnto p x)) m (List.range 1 (Pirates.hitsToSink + 1))
                            in
                            Expect.equal [ p.id ] hit.piratesSunk

                        [] ->
                            Expect.fail "none"
            , test "a hostile ship alongside does fire at the boat" <|
                \_ ->
                    case (voyageOn FewHostile).pirates of
                        p :: _ ->
                            let
                                ( _, shotFrames ) =
                                    List.foldl
                                        (\_ ( x, n ) ->
                                            let
                                                y =
                                                    step (moveOnto p x)
                                            in
                                            ( y
                                            , if List.any (\b -> b.sourceSlot >= Pirates.shipSlot 0) y.cannonballs then
                                                n + 1

                                              else
                                                n
                                            )
                                        )
                                        ( voyageOn FewHostile, 0 )
                                        (List.range 1 600)
                            in
                            Expect.notEqual 0 shotFrames

                        [] ->
                            Expect.fail "none"
            ]
        , describe "from the menu"
            [ test "a new player sails on the default sea" <|
                \_ -> Expect.equal ( Hostile, Just ( 6, 0 ) ) ( (run [ StartSailing ]).difficulty, shipsAtSea (run [ StartSailing ]) )
            , test "the picked setting reaches the voyage" <|
                \_ ->
                    List.map (\d -> shipsAtSea (run [ PickDifficulty d, StartSailing ])) Difficulty.all
                        |> Expect.equal [ Just ( 0, 0 ), Just ( 0, 2 ), Just ( 2, 0 ), Just ( 6, 0 ) ]
            , test "it stays through a restart, the way back to the menu and the next voyage" <|
                \_ ->
                    let
                        restarted =
                            run [ PickDifficulty NoNpcs, StartSailing, SailMessage Sail.RestartCourse ]

                        back =
                            run [ PickDifficulty NoNpcs, StartSailing, SailMessage Sail.ReturnToShipyard ]

                        again =
                            run [ PickDifficulty NoNpcs, StartSailing, SailMessage Sail.ReturnToShipyard, StartSailing ]
                    in
                    Expect.equal ( Just ( 0, 0 ), NoNpcs, Just ( 0, 0 ) ) ( shipsAtSea restarted, back.difficulty, shipsAtSea again )
            , test "a new map from the finish screen keeps it" <|
                \_ -> Expect.equal FriendlyNpcs (run [ PickDifficulty FriendlyNpcs, StartSailing, SailMessage Sail.NewMap ]).difficulty
            , test "a new world seed leaves it as it is" <|
                \_ -> Expect.equal FewHostile (run [ PickDifficulty FewHostile, EditSeed, SeedTyped "4242", CommitSeed ]).difficulty
            , test "a saved setting comes back at start-up, one that cannot be read leaves it" <|
                \_ ->
                    Expect.equal ( FriendlyNpcs, Hostile, NoNpcs )
                        ( (run [ DifficultyLoaded "friendly" ]).difficulty
                        , (run [ DifficultyLoaded "garbled" ]).difficulty
                        , (run [ PickDifficulty NoNpcs, DifficultyLoaded "" ]).difficulty
                        )
            ]
        ]


dedupe : List a -> List a
dedupe xs =
    List.foldl
        (\x acc ->
            if List.member x acc then
                acc

            else
                acc ++ [ x ]
        )
        []
        xs
