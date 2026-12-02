module Sails.Trading exposing
    ( Cargo
    , Good(..)
    , Market
    , Offer(..)
    , Quote
    , TradingState
    , allGoods
    , buy
    , buyPrice
    , capacity
    , countOf
    , defaultOffer
    , empty
    , exportGood
    , goodFromId
    , goodId
    , harbourMarket
    , sell
    , sellPrice
    , totalCargo
    )

{-| Harbour trading core for Brick Sails: four trade goods (`Timber`, `Spice`,
`Fish`, `Stone`), deterministic per-harbour markets seeded by `(mapSeed, harbourIndex)`,
cargo hold capacity, buy/sell transactions, and a one-click `defaultOffer`
so young players can always press OK to trade or continue sailing.
-}


{-| Tradeable goods carried between harbours in the archipelago.
-}
type Good
    = Timber
    | Spice
    | Fish
    | Stone


{-| Every tradeable good in canonical order.
-}
allGoods : List Good
allGoods =
    [ Timber, Spice, Fish, Stone ]


{-| Stable string identifier for a trade good.
-}
goodId : Good -> String
goodId good =
    case good of
        Timber ->
            "timber"

        Spice ->
            "spice"

        Fish ->
            "fish"

        Stone ->
            "stone"


{-| Parse a `Good` from its string identifier.
-}
goodFromId : String -> Maybe Good
goodFromId id =
    case id of
        "timber" ->
            Just Timber

        "spice" ->
            Just Spice

        "fish" ->
            Just Fish

        "stone" ->
            Just Stone

        _ ->
            Nothing


{-| Quantities of each good carried in the ship's hold.
-}
type alias Cargo =
    { timber : Int
    , spice : Int
    , fish : Int
    , stone : Int
    }


{-| Player's current trading hold state.
-}
type alias TradingState =
    { cargo : Cargo
    }


{-| An empty cargo hold.
-}
empty : TradingState
empty =
    { cargo =
        { timber = 0
        , spice = 0
        , fish = 0
        , stone = 0
        }
    }


{-| Maximum number of goods a ship can carry at once.
-}
capacity : Int
capacity =
    6


{-| Total units of cargo currently aboard.
-}
totalCargo : TradingState -> Int
totalCargo state =
    state.cargo.timber + state.cargo.spice + state.cargo.fish + state.cargo.stone


{-| Units of a specific good currently aboard.
-}
countOf : Good -> TradingState -> Int
countOf good state =
    case good of
        Timber ->
            state.cargo.timber

        Spice ->
            state.cargo.spice

        Fish ->
            state.cargo.fish

        Stone ->
            state.cargo.stone


addCargo : Good -> Int -> TradingState -> TradingState
addCargo good delta state =
    let
        c =
            state.cargo

        updated =
            case good of
                Timber ->
                    { c | timber = max 0 (c.timber + delta) }

                Spice ->
                    { c | spice = max 0 (c.spice + delta) }

                Fish ->
                    { c | fish = max 0 (c.fish + delta) }

                Stone ->
                    { c | stone = max 0 (c.stone + delta) }
    in
    { state | cargo = updated }


{-| Prices for a single good at a harbour.
-}
type alias Quote =
    { good : Good
    , buyPrice : Int
    , sellPrice : Int
    , isExport : Bool
    }


{-| A harbour's deterministic market: one cheap local export good and quotes
for all four goods.
-}
type alias Market =
    { export : Good
    , quotes : List Quote
    }


goodIndex : Good -> Int
goodIndex good =
    case good of
        Timber ->
            0

        Spice ->
            1

        Fish ->
            2

        Stone ->
            3


seedHash : Int -> Int -> Int -> Int
seedHash mapSeed harbourIndex salt =
    let
        s =
            modBy 65537 (abs mapSeed)

        h =
            modBy 65537 (abs harbourIndex)

        k =
            modBy 65537 (abs salt)
    in
    modBy 65537 (s * 131 + h * 977 + k * 353 + 17)


{-| The cheap local export good produced at a harbour. Consecutive harbours
cycle through the four goods so neighbouring islands always have profitable
trade routes.
-}
exportGood : Int -> Int -> Good
exportGood mapSeed harbourIndex =
    let
        idx =
            modBy 4 (modBy 4 (abs mapSeed) + abs harbourIndex)
    in
    case idx of
        0 ->
            Timber

        1 ->
            Spice

        2 ->
            Fish

        _ ->
            Stone


quoteFor : Int -> Int -> Good -> Good -> Quote
quoteFor mapSeed harbourIndex localExport good =
    let
        salt =
            goodIndex good + 10
    in
    if good == localExport then
        let
            b =
                4 + modBy 3 (seedHash mapSeed harbourIndex salt)
        in
        { good = good
        , buyPrice = b
        , sellPrice = max 1 (b - 1)
        , isExport = True
        }

    else
        let
            s =
                10 + modBy 5 (seedHash mapSeed harbourIndex (salt + 20))
        in
        { good = good
        , buyPrice = s + 2
        , sellPrice = s
        , isExport = False
        }


{-| Deterministic market at `(mapSeed, harbourIndex)`.
-}
harbourMarket : Int -> Int -> Market
harbourMarket mapSeed harbourIndex =
    let
        localExport =
            exportGood mapSeed harbourIndex
    in
    { export = localExport
    , quotes = List.map (quoteFor mapSeed harbourIndex localExport) allGoods
    }


{-| Price to buy one unit of `good` at `(mapSeed, harbourIndex)`.
-}
buyPrice : Int -> Int -> Good -> Int
buyPrice mapSeed harbourIndex good =
    (quoteFor mapSeed harbourIndex (exportGood mapSeed harbourIndex) good).buyPrice


{-| Price received when selling one unit of `good` at `(mapSeed, harbourIndex)`.
-}
sellPrice : Int -> Int -> Good -> Int
sellPrice mapSeed harbourIndex good =
    (quoteFor mapSeed harbourIndex (exportGood mapSeed harbourIndex) good).sellPrice


{-| Suggested action in the harbour trading prompt.
-}
type Offer
    = Buy Good Int
    | Sell Good Int
    | Close


{-| Pick the best default action for a player at `(mapSeed, harbourIndex)`:

1.  If the ship carries a non-local good (which sells for higher than any local
    export buy price), pre-select `Sell` for the highest-paying carried good.
2.  Otherwise, if `coins >= exportPrice` and `totalCargo state < capacity`,
    pre-select `Buy` for the harbour's cheap local export.
3.  Otherwise `Close`.

-}
defaultOffer : Int -> Int -> TradingState -> Int -> Offer
defaultOffer mapSeed harbourIndex state coins =
    let
        market =
            harbourMarket mapSeed harbourIndex

        exportBuy =
            buyPrice mapSeed harbourIndex market.export

        profitableCarried =
            market.quotes
                |> List.filter (\q -> not q.isExport && countOf q.good state > 0 && q.sellPrice > exportBuy)
                |> List.sortBy (\q -> negate q.sellPrice)
                |> List.head
    in
    case profitableCarried of
        Just q ->
            Sell q.good q.sellPrice

        Nothing ->
            if coins >= exportBuy && totalCargo state < capacity then
                Buy market.export exportBuy

            else
                Close


{-| Buy one unit of `good` at `(mapSeed, harbourIndex)` if the hold has space
and the player has enough coins.
-}
buy : Int -> Int -> Good -> TradingState -> Int -> Maybe ( TradingState, Int )
buy mapSeed harbourIndex good state coins =
    let
        price =
            buyPrice mapSeed harbourIndex good
    in
    if totalCargo state < capacity && coins >= price then
        Just ( addCargo good 1 state, coins - price )

    else
        Nothing


{-| Sell one unit of `good` at `(mapSeed, harbourIndex)` if at least one unit
is carried.
-}
sell : Int -> Int -> Good -> TradingState -> Int -> Maybe ( TradingState, Int )
sell mapSeed harbourIndex good state coins =
    if countOf good state > 0 then
        let
            price =
                sellPrice mapSeed harbourIndex good
        in
        Just ( addCargo good -1 state, coins + price )

    else
        Nothing
