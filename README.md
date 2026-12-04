# Maata näkyvissä! (Brick Sails)

Maata näkyvissä! (Brick Sails) is a toy boat sea adventure by Suomen Palikkaharrastajat ry: ride the trade winds in a little brick-built ship past reefs and palm coves, hunt for treasure and fight the pirate fleet.

It runs on the shared Brick Frame game layer of `brick-studio` (git submodule
`vendor/brick-studio`), which also brings in the family branding from
`master-builder` (`vendor/brick-studio/vendor/master-builder`). The icons,
social image, web manifest and Outfit font in `public/` are the family set
from `master-builder/public`, as in Brick Play.

## Game Goals & Objectives

### 1. Primary Voyage Objective
- **Course Navigation & Docking**: Navigate through the archipelago's waypoint sequence in order. Each waypoint is a sheltered harbour marked by beacons.
- **Mooring**: To check in at each waypoint, steer into the harbour radius, slow down, and moor (or drop anchor with the anchor button / Space).
- **Revisiting**: A harbour you have already docked at can be moored at again, but it pays no coins and records no visit.
- **Trading**: While anchored at an intact harbour, the trade button opens its market. Buy goods, sell cargo, and remember where each unit was bought: selling a unit back at the harbour you bought it at pays only half its sell price, so that round trip loses coins. Units bought elsewhere sell first.
- **Final Harbour**: Complete all legs of the route and dock at the final harbour to finish the voyage, stopping the timer and recording your time on the leaderboard.
- **Multiplayer Crew Voyage**: In an online multiplayer room, all players participate as one unified crew (`Sails.Crew`). The voyage timer starts together, and the voyage completes when the entire crew has safely moored at the final harbour.

### 2. Secondary & Auxiliary Goals
- **Naval Combat & Pirate Ships**: A fleet of six patrol ships roams the archipelago, two for each faction, in three sizes: big frigates, middling corvettes and small sloops (`Sails.Pirates`). Protect your ship by out-maneuvering them and engaging with broadside cannon fire (tap/click the sea or press Space); each ship sunk wins gold coins.
- **Regalia & Standards (War of the Three Ensigns)**: Recover faction standards (Pirates, BlueCoats, RedCoats) bobbing at sea after wrecks or dropped in combat by sailing over them.
- **Peaceful Ships**: On the "a few peaceful ships" sea setting (`Sails.Difficulty`), merchant ships under plain canvas sails patrol instead. They never fire or board, but your cannon balls can still sink them, after as many hits as a pirate; sinking a peaceful ship costs 20 coins (taken from the purse, never below zero) and does not count as a ship sunk, and it sails again later as a sunk pirate does. The cannons aim at one only as they aim at a building: when no hostile ship is in range and it is the nearest target.
- **Ghost Ship**: In stormy weather a spectral ghost ship (`Sails.GhostShip`) rises from the mist and sails a patrol loop round open water clear of the islands. A cannon hit banishes it for the rest of the voyage; it earns no coins.
- **Treasure Hunting**: Sail near secluded island beaches and coves to discover pirate chests and gather flying gold coins.
- **Seamanship & Survival**: Manage your angle to the wind across points of sail (Running, Reaching, Close-Hauled, and In Irons). Avoid shallow coral reefs, pounding rough seas, and skerry rocks—taking too much damage will wreck your vessel and end the run.

### 3. Land Party
Three microfigures can row ashore from the anchored ship and explore an island on foot (`Sails.LandParty`).
- **Land**: Drop anchor right beside an island (not a bare skerry) during the race; a **Land party** button appears above the anchor button. Tap it to send the party ashore.
- **Walk**: Ashore, W / S or Up / Down walk forward and back and A / D or Left / Right turn; on a phone, hold the **Walk** button and use the steering buttons. The camera follows the party while the ship waits at anchor.
- **Return**: Tap **Return to ship** (in the anchor button's place); the party walks back to the ship's side and climbs aboard. A wreck or a restart also puts it back on board.
- **Treasure X**: Each island (skerries aside) hides one red X on its grass. Walk the party onto it to dig up a chest worth 25 coins, once per run, a bonus on top of the course's coin target.
- **Pirate band**: After 12 s on foot, the nearest hostile ship afloat lands a band of two pirates who walk at the party a little slower than it walks. If one catches it, the party is taken back aboard and loses coins (treasure already dug up stays). The party cannot fight, but it can outrun them.
- **Building plots**: Hub and harbour islands have 2–3 empty building plots (grey pads) and each treasure isle one where its small grass band has room (a 4 x 4 one where a 6 x 6 will not fit). Walk the party onto a plot to build on it with your coins (1 coin = 1 brick).
- **Shot-down buildings**: A house shot down by cannon fire leaves an empty 4 x 4 plot where it stood, to build on like any other (the hub's landmark leaves rubble). A building you put on a plot that is shot down leaves its plot empty again, to build on afresh at the full brick price. Your buildings are saved with the voyage; buildings shot down are not, except that a house whose plot you built on stays down when the voyage resumes.
- **Multiplayer**: The land party is local only: crewmates see your ship at anchor, not your party.

---

## Hint Badges & Navigation Indicators

### 1. HUD Goal Badges
Orbiting pill badges appear around the ship in screen space to provide continuous bearing and distance readouts:
- **Harbour Goal** (Emerald green badge, Anchor icon): Displays heading and distance (in meters) to the next harbour.
- **Standard Goal** (Amber/gold badge, Flag icon): Displays heading and distance to the nearest faction standard afloat.
- **Pirate Goal** (Rose/crimson badge, Crosshair icon): Displays heading and distance to the nearest hostile pirate ship.

The badges fade out (over 0.4 s) while you are shooting and come back once you have sailed for 3 s without a shot, or when you drop anchor (`Sails.HUD.hintVisible`).

### 2. Wind Indicator
- **Wind Compass Arrow**: Points in the direction the wind is blowing relative to your ship and camera, helping you trim sails up or down to avoid getting caught "in irons" (dead into the wind).
- **Course Current**: There is no arrow back to the course: a boat far off it is carried back by the current (`Sails.Physics.courseCurrent`).

## Quick Start

Using [devenv](https://devenv.sh):

```bash
# Enter devenv shell
devenv shell

# Initialize git submodules and symlinks
make vendor

# Run checks and test suites
make test

# Start local dev server (http://localhost:5177)
make dev

# Production build
make build
```

## Licensing & Trademarks

- Software is open source under the MIT License (see [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md)).
- LEGO® is a registered trademark of the LEGO Group of companies, which does not sponsor, authorize, or endorse this project.
- LDraw™ is a trademark owned and licensed by the Estate of James Jessiman.
