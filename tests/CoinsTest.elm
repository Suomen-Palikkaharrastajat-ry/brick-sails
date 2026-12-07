module CoinsTest exposing (suite)

{-| Gold coins, the score of a voyage (`Sails.Coins`): each of the four
sources (a pirate sunk, a boarding fought off, a treasure chest, a harbour
docked) adds its coins, a sunk ship throws a burst of coins, the ending,
the stars and the records rank by coins, and no time penalty or "-2 s" is
left.
-}

import Expect
import I18n exposing (Language(..))
import Math.Vector3 as Vec3
import Pages.Sail as Sail exposing (SailModel, SailMsg(..))
import Sails.Archipelago as Archipelago
import Sails.Boats as Boats
import Sails.Coins as Coins
import Sails.I18n as T
import Sails.Physics as Physics
import Sails.Pirates as Pirates exposing (Pirate)
import Sails.Toast as Toast
import Sails.Types exposing (Course)
import Test exposing (Test, describe, test)


course : Course
course =
    Archipelago.defaultCourse


fresh : SailModel
fresh =
    Sail.initSail En Boats.default course True Nothing { available = False, enabled = False } 800 600


frame : Float
frame =
    1 / 60


step : SailModel -> SailModel
step m =
    Tuple.first (Sail.update (Tick (frame * 1000)) m)


{-| Sail on for a little over 3 s (the race starts at once).
-}
racing : SailModel -> SailModel
racing m =
    List.foldl (\_ x -> step x) m (List.range 1 200)


firstPirate : SailModel -> (Pirate -> Expect.Expectation) -> Expect.Expectation
firstPirate m expect =
    case m.pirates of
        p :: _ ->
            expect p

        [] ->
            Expect.fail "no pirates"


{-| `Pirates.hitsToSink` cannon balls, one a frame, each coming down on the
pirate: the last frame is the one it sinks in.
-}
sinking : Pirate -> SailModel -> SailModel
sinking p m =
    List.foldl (\_ x -> hitOnce p x) m (List.range 1 Pirates.hitsToSink)


{-| The frame in which a cannon ball comes down on the pirate.
-}
hitOnce : Pirate -> SailModel -> SailModel
hitOnce p m =
    let
        at =
            (Pirates.stateAt (m.simTime + frame) p).position

        ball =
            { id = 99, sourceSlot = 1, position = Vec3.add at (Vec3.vec3 0 1.5 0), velocity = Vec3.vec3 0 0 0, age = 0 }
    in
    step { m | cannonballs = [ ball ] }


suite : Test
suite =
    describe "Gold coins"
        [ describe "the coins of each source"
            [ test "the values: pirate sunk 10, boarded 15, treasure chest 25, harbour 5" <|
                \_ ->
                    Expect.equal [ 10, 15, 25, 5 ]
                        [ Coins.pirateSunk, Coins.pirateBoarded, Coins.treasureChest, Coins.harbourDocked ]
            , test "docking at a harbour adds its coins, by anchor or by mooring" <|
                \_ ->
                    let
                        start =
                            Physics.initProgress course

                        harbour =
                            List.head course.waypoints

                        anchored =
                            case harbour of
                                Just wp ->
                                    let
                                        s =
                                            Physics.initSailingState course
                                    in
                                    Tuple.first (Physics.dropAnchorProgress course.waypoints { s | position = wp.position, speed = 0 } start)

                                Nothing ->
                                    start

                        moored =
                            case harbour of
                                Just wp ->
                                    let
                                        s =
                                            Physics.initSailingState course
                                    in
                                    Tuple.first (Physics.stepProgress (Physics.dockSeconds + 0.1) { s | position = wp.position, speed = 0 } course.waypoints start)

                                Nothing ->
                                    start
                    in
                    Expect.equal ( 0, Coins.harbourDocked, Coins.harbourDocked ) ( start.coins, anchored.coins, moored.coins )
            , test "sinking a pirate adds its coins" <|
                \_ ->
                    firstPirate fresh
                        (\p ->
                            let
                                m =
                                    racing fresh
                            in
                            Expect.equal (m.progress.coins + Coins.pirateSunk) (sinking p m).progress.coins
                        )
            , test "a pirate boarding the boat adds the boarding coins" <|
                \_ ->
                    firstPirate fresh
                        (\p ->
                            let
                                m =
                                    racing fresh

                                s =
                                    m.state

                                alongside =
                                    { m | state = { s | position = (Pirates.stateAt (m.simTime + frame) p).position, speed = 0 } }

                                boarded =
                                    step alongside
                            in
                            Expect.equal ( True, m.progress.coins + Coins.pirateBoarded ) ( boarded.pirateCooldown > 0, boarded.progress.coins )
                        )
            , test "taking a treasure chest aboard adds its coins and pops coins over the boat" <|
                \_ ->
                    case course.treasures of
                        t :: _ ->
                            let
                                m =
                                    racing fresh

                                s =
                                    m.state

                                found =
                                    step { m | state = { s | position = t.position, speed = 0 }, pirates = [] }
                            in
                            Expect.equal ( [ t.id ], m.progress.coins + Coins.treasureChest, True )
                                ( found.progress.treasureFound, found.progress.coins, List.length found.flyingCoins >= Coins.popCount )

                        [] ->
                            Expect.fail "no treasure"
            , test "the course has three chests with their own ids, and each pays once" <|
                \_ ->
                    let
                        m =
                            racing fresh

                        at t model =
                            let
                                s =
                                    model.state
                            in
                            step { model | state = { s | position = t.position, speed = 0 }, pirates = [] }

                        -- Each chest visited twice in a row, one after the other.
                        visits =
                            List.foldl (\t model -> at t (at t model)) m course.treasures
                    in
                    Expect.all
                        [ \_ -> Expect.equal [ 0, 1, 2 ] (List.map .id course.treasures)
                        , \_ -> Expect.equal [ 0, 1, 2 ] visits.progress.treasureFound
                        , \_ -> Expect.equal (m.progress.coins + 3 * Coins.treasureChest) visits.progress.coins
                        ]
                        ()
            , test "a chest taken twice pays once" <|
                \_ ->
                    case course.treasures of
                        t :: _ ->
                            let
                                m =
                                    racing fresh

                                s =
                                    m.state

                                once =
                                    step { m | state = { s | position = t.position, speed = 0 }, pirates = [] }

                                s1 =
                                    once.state

                                twice =
                                    step { once | state = { s1 | position = t.position, speed = 0 } }
                            in
                            Expect.equal ( [ t.id ], m.progress.coins + Coins.treasureChest )
                                ( twice.progress.treasureFound, twice.progress.coins )

                        [] ->
                            Expect.fail "no treasure"
            , test "the coin target counts every chest on the map" <|
                \_ ->
                    Expect.equal
                        (Coins.courseTargetWith Pirates.fleetSize { course | treasures = List.take 1 course.treasures } + 2 * Coins.treasureChest)
                        (Coins.courseTargetWith Pirates.fleetSize course)
            ]
        , describe "flying coins"
            [ test "a sunk ship throws a burst of coins, at most 12" <|
                \_ ->
                    firstPirate fresh
                        (\p ->
                            let
                                n =
                                    List.length (sinking p (racing fresh)).flyingCoins
                            in
                            Expect.all [ \_ -> Expect.greaterThan 0 n, \_ -> Expect.atMost 12 n ] ()
                        )
            , test "the coins fly up, come down and are gone after their lifetime" <|
                \_ ->
                    let
                        coins =
                            Coins.burst 1 (Vec3.vec3 0 0 0)

                        later t =
                            List.foldl (\_ c -> Coins.step frame c) coins (List.range 1 (round (t / frame)))

                        maxY cs =
                            List.map (.position >> Vec3.getY) cs |> List.maximum |> Maybe.withDefault 0
                    in
                    Expect.all
                        [ \_ -> Expect.equal Coins.burstCount (List.length coins)
                        , \_ -> Expect.greaterThan (maxY coins) (maxY (later 0.4))
                        , \_ -> Expect.equal [] (later (Coins.lifetime + 0.1))
                        ]
                        ()
            ]
        , describe "no time penalty"
            [ test "sinking a pirate shows its coins, not seconds off" <|
                \_ ->
                    firstPirate fresh
                        (\p ->
                            case (sinking p (racing fresh)).toast of
                                Just ( toast, _ ) ->
                                    let
                                        textLabel =
                                            Toast.label En toast
                                    in
                                    Expect.equal ( True, False, False )
                                        ( String.contains (T.coinsGained En Coins.pirateSunk) textLabel
                                        , String.endsWith " s" textLabel
                                        , String.contains "−" textLabel
                                        )

                                Nothing ->
                                    Expect.fail "no toast"
                        )
            , test "the hit and treasure phrases have no -2 s or seconds in them" <|
                \_ ->
                    [ T.hitToast En, T.hitToast Fi, T.treasureToast En 25, T.treasureToast Fi 25 ]
                        |> List.filter (\s -> String.contains "2 s" s || String.contains "−" s || String.contains " s)" s)
                        |> Expect.equal []
            ]
        ]
