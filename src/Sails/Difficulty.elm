module Sails.Difficulty exposing
    ( Difficulty(..)
    , FleetConfig
    , all
    , default
    , fleetConfig
    , fromString
    , next
    , toString
    )

{-| How many other ships sail the sea, and whether they are hostile: the
fourth world setting of the shipyard menu.

  - `NoNpcs`: an empty sea. No patrol ships, no peaceful traffic and no
    ghost ship.
  - `FriendlyNpcs`: a little peaceful traffic (`peacefulShips` ships) and
    nothing hostile: no patrol ships and no ghost ship.
  - `FewHostile`: a few hostile patrol ships (`hostileShips`) and the ghost
    ship in a storm.
  - `Hostile`: the whole hostile fleet (`Sails.Pirates.fleetSize` patrol
    ships) and the ghost ship in a storm, as the game has always been. This
    is the `default`.

A hostile ship fires at the boat, boards it and can be sunk. A peaceful one
(see `Sails.Pirates.fleetWith`) sails a patrol circle like a hostile one and
the boat bumps off it, but it never fires or boards, even when shot at. The
player's cannon balls can sink it as they sink a hostile one, but sinking it
costs coins (`Sails.Coins.peacefulSunk`) and it does not count as a ship sunk; the cannons aim at it only as at a
building, when no hostile ship is in range (`Pages.Sail`).

The setting is the player's own: it is not part of the map code, the dice
of the world leaves it as it is, and in a room every player sails with
their own.

-}

import Sails.Pirates as Pirates


{-| How hostile the sea is, from no other ships at all to the full hostile
fleet.
-}
type Difficulty
    = NoNpcs
    | FriendlyNpcs
    | FewHostile
    | Hostile


{-| What a voyage's sea holds: the number of hostile patrol ships, the
number of peaceful ships and whether the ghost ship can rise in a storm.
-}
type alias FleetConfig =
    { hostileShips : Int
    , peacefulShips : Int
    , ghostShip : Bool
    }


{-| Every setting, in the menu's order: the emptiest sea first.
-}
all : List Difficulty
all =
    [ NoNpcs, FriendlyNpcs, FewHostile, Hostile ]


{-| The setting of a new player and of a saved one that cannot be read:
the full hostile fleet, as before the setting existed.
-}
default : Difficulty
default =
    Hostile


{-| The sea of a setting (counts are at most: a cramped course may have
room for fewer ships, see `Sails.Pirates.fleet`).
-}
fleetConfig : Difficulty -> FleetConfig
fleetConfig difficulty =
    case difficulty of
        NoNpcs ->
            { hostileShips = 0, peacefulShips = 0, ghostShip = False }

        FriendlyNpcs ->
            { hostileShips = 0, peacefulShips = 2, ghostShip = False }

        FewHostile ->
            { hostileShips = 2, peacefulShips = 0, ghostShip = True }

        Hostile ->
            { hostileShips = Pirates.fleetSize, peacefulShips = 0, ghostShip = True }


{-| The setting after this one in `all`, wrapping round to the first: what
a press of the menu button picks.
-}
next : Difficulty -> Difficulty
next difficulty =
    case difficulty of
        NoNpcs ->
            FriendlyNpcs

        FriendlyNpcs ->
            FewHostile

        FewHostile ->
            Hostile

        Hostile ->
            NoNpcs


{-| The setting as it is saved in the browser (`fromString` reads it back).
-}
toString : Difficulty -> String
toString difficulty =
    case difficulty of
        NoNpcs ->
            "none"

        FriendlyNpcs ->
            "friendly"

        FewHostile ->
            "few-hostile"

        Hostile ->
            "hostile"


{-| A saved setting (`toString`); Nothing for anything else.
-}
fromString : String -> Maybe Difficulty
fromString text =
    case String.trim text of
        "none" ->
            Just NoNpcs

        "friendly" ->
            Just FriendlyNpcs

        "few-hostile" ->
            Just FewHostile

        "hostile" ->
            Just Hostile

        _ ->
            Nothing
