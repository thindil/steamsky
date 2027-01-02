# Changelog
All notable changes to this project will be documented in this file.

## [Unreleased]

### Added
- Tooltips to the list of crafting recipes and the game's menu
- Better handling the game's crashes
- Missing tooltips in the wait menu
- Missing tooltips for tabs in the ship info, crafting, last messages,
  knowledge and game options screens

### Changed
- Better looking dialog with information about a known base
- Better looking the wait menu
- Max wait amount for days and hours intervals in the wait menu
- Better looking information about passed and expected amount of time
- Default starting base for a new game to agricultural
- Better looking the main menu of the game
- Reduced height of the game's header
- Updated appearance of advanced options in trade, the player's ship's crew
  info, crafting, last messages and known bases screens
- Better looking the list of last in-game messages
- Made buttons to move the player's ship smaller
- Made the game's map bigger in default settings
- Better looking general information about the player's ship
- Better looking information about the player's ship's crew members
- Better looking the dialog with information about the selected player's ship's
  module
- Better looking information about crafting recipes
- Better looking setting the crafting recipe's dialog
- Starting position of the map's menu's dialog
- Better looking the dialog with information about known bases
- Better looking the game statistics
- Better looking the in-game help
- Better looking the game's options
- Better looking the trading with bases and traders screen
- Better looking the school screen in bases
- Better looking the dialog with information about recruits in bases
- Better looking the dialog for hiring a crew members in bases
- Better looking the list of recipes to buy, wounded crew members and repairs
  in bases
- Better looking the dialog with information about an available mission in base
- Better looking information about a mission on the map
- Better looking the dialog for accepting missions in bases
- Better looking the list of modules to install in shipyards
- Better looking the dialogs with information about a module to install or
  remove
- Better looking the list of available missions in bases
- Redesigned ship to ship and boarding combat screens
- Starting statistics of the player's undead character
- Show information about owned food and drinks only when needed. For example,
  Undead faction doesn't need food and drinks.
- Show warning about low level of food and drinks during travelling only when
  crew members need them
- Better looking the list of accepted missions

### Fixed
- Selecting the proper workshop from their list when showing crafting recipes
  for them
- Renaming the player's ship, its crew members and modules
- Keyboard shortcuts work when entering text (like searching for messages,
  items, etc)
- Searching messages in the last messages screen
- Typo in docking to bases messages
- Look of tooltips for the list of known bases
- Tooltips in the wait menu
- Sorting items for trade after buying or selling something
- Sorting items in empty bases after getting or dropping something
- Several tooltips in the player's ship's modules' info dialog
- No items for sale in Agora type bases
- The look of the dialog with information about a module in the player's ship
- Don't change the setting of the game's window's size when the game is in
  full screen mode
- Counting width of the game's map
- Size of starting a crafting recipe dialog
- Special crafting feature related to chance to take damage for items should
  be available only for selected types of items
- Setting special features for crafting
- The look of the map's menu dialog
- Size of last messages window in the known bases, events, stories, accepted
  missions lists, trade, map, crafting, school, recruits, buying crafting
  recipes, repair the player's ship in bases, heal wounded crew members in
  bases, available missions list in bases and combat screens
- Size of last messages window in the general, crew and modules info sections
  of the player's ship's info screen
- Showing the known bases based on their type
- Size of the orders' menu when the player is at a base
- Crash when setting the new home base without enough money
- Undocking from bases when the player's ship is overloaded
- Crash when trying to undock from a base with overloaded ship
- Crash when starting a combat during a story
- Checking for the player's ship's weight when undocking from a base
- Information about money in a base not updating after buying or selling items
- Typo in buying items message
- Tooltips for tables' headers' don't have info about the mouse button
- The look of button to turn on/off the player's ship's engines
- Upgrading the player's ship's modules

## [12.9] - 2026-11-01

### Changed
- Better looking list of the player's ship's repair's actions in bases
- Better looking list of the wounded crew members in bases
- Better looking list of the modules in bases' shipyards
- Better looking list of the available missions in bases
- Better looking pagination buttons in various lists
- Redesigned the main menu of the game, now it is bigger and resizeable
  (GitHub issue #101)
- Better looking the starting a new game screen
- Updated several tooltips
- Updated modding guide
- Better looking the dialog with information about factions in the ship info
  screen
- Better looking the list of the player's reputation among factions

### Fixed
- Typo in changelog
- Starting position of an available mission's info dialog
- Crash when viewing information about finished game, like statistics,
  messages, etc
- Displaying in-game tooltips (GitHub issue #100)
- Info about randomly selected base during starting a new game
- Info about randomly selected career during starting a new game
- Missing tooltips for some buttons in dialogs
- Starting the game in full screen mode if a player set it in the game's
  settings
- Setting the game's full screen mode in the game's options
- Crash when setting a base or a mission as the target to the player's ship's
  when the ship is at the same position
- Position of the full screen keyboard shortcut in the game's settings screen
- Refreshing the player's ship's cargo list after moving an item from a crew
  member's inventory

## [12.8] - 2026-10-04

### Changed
- Icon used for showing more options in various places. Author: Lorc
  (https://game-icons.net), license CC BY 3.0
- Better looking dialog with information about the selected crew member of the
  player's ship
- Better looking dialog with information about the selected crew member's
  inventory
- Split the old engine's power management icon into two
- Updated modding guide
- Color of the icons used for setting repair priority and starting upgrades
  for the player's ship's modules
- Better looking dialog with information about the selected module of the
  player's ship
- Better looking general information about the player's ship
- Better looking the list of known crafting recipes
- Better looking the list of workshops in the crafting screen
- Better looking the list of known bases
- Better looking the list of known events
- Better looking the list of accepted missions
- Better looking the trades screen
- Better looking the looting bases screen
- Better looking the list of recruits in bases
- Better looking the list of recipes to buy in bases

### Removed
- Old icon used to manage the player's ship's engines' power

### Fixed
- Showing information about the player's ship's modules' upgrade progress
- Typo in information about owners of the player's ship's cabin
- Starting position of rename dialog
- Showing information about the player's ship's destination
- Starting position of the player's ship's orders menu
- Giving orders to crew members
- Issues with progress bars and scroll bars on Windows (GitHub issue #105)
- Size of last messages window in the trading and looting screens
- Showing last messages in the bases looting screen
- Showing last messages in the list of recruits in bases

## [12.7] - 2026-09-06

### Added
- Saving and loading keyboard shortcuts from a file

### Changed
- Size of last messages window in the map screen
- Better looking the shipyard screen
- Better looking information about the player's ship's and enemy's ship's
  damage in combat
- Better looking general information about the player's ship
- Better looking information about the player's ship's cargo
- Better looking information about the player's ship's modules
- Better looking information about the player's ship's crew
- Better looking dialog to change the order of the player's ship's crew member

### Fixed
- Typos in changelog
- Setting the game options in the options screen
- Showing the last in-game messages in the school, recruits, buying recipes,
  healing wounded crew memebers, repair the ship, available missions, shipyard,
  bases' looting, combat, crafting and statistics screens
- Setting keyboard shortcuts in the in-game options screen
- Setting keyboard shortcuts for the player's ship's speed
- Setting a base in debug menu
- Setting type of a base in debug menu
- Crash when no base was selected in the debug menu
- Selecting non-existing items, ships and bases in the debug menu
- Updating bases in the debug menu
- Setting bases' types in the debug menu
- Blocked main menu after quitting the game in the debug mode
- Information about an abandoned base on the map
- Size of the last in-game messages window in crafting screen
- Scrolling the last messages window when switching screens with keyboard
  shortcuts
- Scrolling the last messages window after resizing it

## [12.6] - 2026-08-09

### Added
- Auto scroll the last messages window on a new message
- Cancel buttons to various dialogs in debug menu
- Ability to search for various things when modifying the game via debug menu
- Deleting events in the debug menu
- Resizing the map's font with mouse wheel

### Changed
- Better looking dialogs with information about the player's ship's modules and
  crew members
- Better looking information about not visited base on the map
- Redesigned look of the player's ship's info screen, the knowledge screen and
  the combat screen
- Order of columns in the player's ship's cargo info section, crew members'
  inventory dialog and the trading screen
- Better looking checkboxes in tables
- Better looking trading screen
- Size of the player's ship's movement buttons

### Removed
- Unused keyboard shortcuts

### Fixed
- Showing orders for the whole player's ship's crew
- Showing the last in-game messages in the player's ship's info, knowledge and
  trade screens
- Title for showing the enemy's ship's crew info during boarding
- Showing orders menu after docking to a base
- Starting combat when an enemy's ship intercepts the player
- Showing info about gender in the player's ship's crew members' info dialog
- Refreshing the list of ships prototypes in the debug menu
- Centering the map on the player's ship's after moving to the destination
- Showing reputation in not visited bases
- Size of the player's ship's orders' menu
- Crash when entering the player's ship's info screen after trading items
- Crash when trading items in bases

## [12.5] - 2026-07-12

### Changed
- Better looking dialogs with information about installing or removing modules
  in shipyards, buying recipes/healing wounded crew members/repairing the ship
  in bases, setting boarding party or defenders in combat, hiring recruits in
  bases, information about crafting recipe, debug dialog, messages, questions,
  items' stats, giving, dropping, buying, selling items, setting shortcut keys,
  setting new goal, known bases, known events, accepted missions, map menu,
  available mission's info, accepting missions in bases, renaming the player's
  ship its modules and crew members, giving orders to crew members, information
  about crew members, crew members inventories, assigning crew members to a
  module, assigning an ammunition to a gun, assigning a skill to a training
  room, information about the player's ship's module
- Better looking general information about the player's ship
- Updated README.md
- Updated modding guide

### Fixed
- Info about unique modules when installing them in shipyards
- Showing advanced options in bases' shipyards
- Showing items and modules durability on Windows
- Info about the player's ship's defenders in the combat screen
- Showing info about the map's cells
- Crash when quitting from the game in debug mode
- Counting height of dialogs with information about items
- Stopping setting keyboard shortcuts with Escape key
- Setting the player's goal for a new game
- Crash when setting the player's goal as random
- Setting the player's goal for an existing game
- Showing last messages on various screens
- Quitting the game in debug mode

## [12.4] - 2026-06-14

### Added
- The new user interface for the game

### Changed
- Updated README.md

## [12.3] - 2026-05-17

### Added
- Use the defender's armor's quality to reduce damage in the melee combat
- Special features for crafted items related to items' efficiency
- Icon for map menu, author: Delapouite (https://game-icons.net),
  license CC BY 3.0

### Fixed
- Items don't break during usage
- Studying an item teach all recipes
- Typos in changelog
- Keyboard shortcuts in combat, ticket b0e2652a18
- Crash when updating the player's ship's crew members, ticket 11b71c4c15

## [12.2] - 2026-04-19

### Fixed
- Typos in messages about lack of crew members on duty
- Special features for crafted items related to items' breakability

## [12.1] - 2026-03-22

### Added
- New special features for crafted items: more (malus) or less (bonus) breakable

### Changed
- Updated README.md
- Reduced size of saved games files
- Updated help
