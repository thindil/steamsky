# Copyright 2025-2026 Bartek thindil Jasicki
#
# This file is part of Steam Sky.
#
# Steam Sky is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# Steam Sky is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with Steam Sky.  If not, see <http://www.gnu.org/licenses/>.

## Provides code related to the information about the player's ship, like
## minimizing/maximizin its sections, setting the ship's name, etc.

import std/[strutils, tables]
import contracts, nuklear/nuklear_sdl_renderer
import ../[config, game, maps, messages, reputation, ships, shipscrew, types]
import coreui, dialogs, errordialog, header, mapsui, messagesui, setui,
    shipsuicargo, shipsuicrew, shipsuimodules, themes

var newName: string = ""

proc showRenameDialog*(dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual.} =
  ## Show the dialog to rename things
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  const width: float = 400
  let height: float = labelHeight + buttonHeight + buttonHeight + 60

  let windowName: string = "Rename the " & (case dialog
    of renameDialog:
      "ship"
    of renameMemberDialog:
      "crew member"
    of renameModuleDialog:
      "module"
    else:
      "")
  updateDialog(width = width, height = height)
  window(name = windowName, x = dialogX, y = dialogY, w = width, h = height,
      flags = {windowBorder, windowTitle, windowNoScrollbar, windowMovable}):
    setLayoutRowDynamic(height = labelHeight, cols = 1)
    label(str = "Enter a new name" & (case dialog
      of renameDialog:
        ""
      of renameMemberDialog:
        " for " & playerShip.crew[crewIndex].name
      of renameModuleDialog:
        " for " & playerShip.modules[moduleIndex].name
      else:
        "") & ":")
    setLayoutRowDynamic(height = buttonHeight, cols = 1)
    editString(text = newName, maxLen = 64)
    setLayoutRowDynamic(height = buttonHeight, cols = 2)
    setButtonStyle(field = textNormal, color = theme.colors[greenColor])
    if newName.len == 0:
      disabled:
        imageLabelButton(image = images[editColoredIcon], label = "Rename"):
          dialog = setError(message = "Disabled button clicked")
    else:
      imageLabelButton(image = images[editColoredIcon], label = "Rename",
          tooltip = windowName):
        case dialog
        of renameDialog:
          playerShip.name = newName
        of renameMemberDialog:
          playerShip.crew[crewIndex].name = newName
        of renameModuleDialog:
          playerShip.modules[moduleIndex].name = newName
        else:
          dialog = setError(message = "Unknown rename option")
        newName = ""
        dialog = none
    restoreButtonStyle()
    addCloseButton(dialog = dialog, icon = cancelIcon, color = redColor,
        isPopup = false, label = "Cancel")

  windowSetFocus(name = windowName)

proc cancelUpgrade(dialog: var GameDialog) {.raises: [], tags: [WriteIOEffect,
    TimeEffect, RootEffect], contractual.} =
  ## Cancel the current player's ship's upgrade
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  playerShip.upgradeModule = -1
  for index, member in playerShip.crew:
    if member.order == upgrading:
      try:
        giveOrders(ship = playerShip, memberIndex = index,
            givenOrder = rest)
      except CrewOrderError:
        dialog = setMessage(message = getCurrentExceptionMsg(),
            title = "Can't give orders")
        return
      except:
        dialog = setError(message = "Can't give orders to a crew member.")
        return
      break
  addMessage(message = "You stopped current upgrade.", mType = orderMessage)

proc setRepair(moduleIndex: int = -1) {.raises: [], tags: [], contractual.} =
  ## Remove or set the current player's ship's repair's priority
  ##
  ## * moduleIndex - the index of the module which will be repaired first. If
  ##                 -1, remove the priority
  playerShip.repairModule = moduleIndex
  if moduleIndex == -1:
    addMessage(message = "You removed the repair's priority.",
        mType = orderMessage)
  else:
    addMessage(message = "You assigned " & playerShip.modules[
        playerShip.repairModule].name & " as the repair's priority.",
        mType = orderMessage)

var
  factionName, factionDescription: string = ""

proc showFactionInfo*(dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual.} =
  ## Show the dialog with information about the selected faction
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog.
  let
    height: float = gameSettings.windowHeight.float * 0.6
    dialogWidth: float = gameSettings.windowWidth.float * 0.7
    textLines: float = try:
        countLines(factionDescription, (dialogWidth - 30).Positive).float
      except Exception:
        0.0
  if textLines == 0.0:
    dialog = setError(message = "Can't count lines of faction description.")
    return
  updateDialog(width = dialogWidth, height = height)
  window(name = factionName, x = dialogX, y = dialogY, w = dialogWidth,
      h = height, flags = {windowBorder, windowTitle, windowMovable,
          windowNoScrollbar}):
    setLayoutRowDynamic(height = height - buttonHeight - 60, 1)
    group(title = "DescriptionGroup", flags = {windowNoFlags}):
      setLayoutRowDynamic(height = labelHeight * textLines, 1)
      wrapLabel(str = factionDescription)
    setLayoutRowDynamic(height = buttonHeight, cols = 1)
    addCloseButton(dialog = dialog, isPopup = false)

  windowSetFocus(name = factionName)

proc showGeneralInfo(dialog: var GameDialog; state: var GameState) {.raises: [],
    tags: [WriteIOEffect, TimeEffect, RootEffect], contractual.} =
  ## Show the general info about the player's ship
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ## * state - the current game's state
  ##
  ## Returns the modified parameters dialog and state.
  let
    groupWidth: float = (gameSettings.windowWidth.float - buttonHeight)
    col1: float = groupWidth * 0.3
    col2: float = groupWidth - col1 - 110
  setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [col1.cfloat,
      col2, 115])
  label(str = "Name:", tooltip = "The name of your ship")
  colorLabel(str = playerShip.name, color = theme.colors[goldenColor],
      tooltip = "The name of your ship", align = centered)
  imageLabelButton(image = images[editIcon],
      tooltip = "Set a new name for the ship", label = "    Rename"):
    dialog = renameDialog
    setDialog(x = gameSettings.windowWidth.float / 4)
  if playerShip.upgradeModule > -1:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
        col1.cfloat, col2])
    label(str = "Upgrade:")
    var
      upgradeInfo: string = playerShip.modules[
          playerShip.upgradeModule].name & " "
      maxUpgrade: int = 0
    case playerShip.modules[playerShip.upgradeModule].upgradeAction
    of durability:
      upgradeInfo.add(y = "(durability)")
      maxUpgrade = try:
          modulesList[playerShip.modules[
              playerShip.upgradeModule].protoIndex].durability
        except:
          dialog = setError(message = "Can't set max upgrade info.")
          return
    of maxValue:
      try:
        case modulesList[playerShip.modules[
            playerShip.upgradeModule].protoIndex].mType
        of engine:
          upgradeInfo.add(y = "(power)")
          maxUpgrade = (modulesList[playerShip.modules[
              playerShip.upgradeModule].protoIndex].maxValue / 20).int
        of cabin:
          upgradeInfo.add(y = "(quality)")
          maxUpgrade = modulesList[playerShip.modules[
              playerShip.upgradeModule].protoIndex].maxValue
        of gun, batteringRam:
          upgradeInfo.add(y = "(damage)")
          maxUpgrade = modulesList[playerShip.modules[
              playerShip.upgradeModule].protoIndex].maxValue * 2
        of hull:
          upgradeInfo.add(y = "(enlarge)")
          maxUpgrade = modulesList[playerShip.modules[
              playerShip.upgradeModule].protoIndex].maxValue * 40
        of harpoonGun:
          upgradeInfo.add(y = "(strength)")
          maxUpgrade = modulesList[playerShip.modules[
              playerShip.upgradeModule].protoIndex].maxValue * 10
        else:
          dialog = setError(message = "Invalid info about module maxValue upgrade.")
          return
      except:
        dialog = setError(message = "Can't set upgrade info.")
        return
    of value:
      try:
        if modulesList[playerShip.modules[
            playerShip.upgradeModule].protoIndex].mType == engine:
          upgradeInfo.add(y = "(fuel usage)")
          maxUpgrade = modulesList[playerShip.modules[
              playerShip.upgradeModule].protoIndex].value * 20
      except:
        dialog = setError(message = "Can't set upgrade fuel usage info.")
        return
    else:
      dialog = setError(message = "Invalid type of module upgrade.")
      return
    maxUpgrade = (maxUpgrade.float * newGameSettings.upgradeCostBonus).int
    if maxUpgrade == 0:
      maxUpgrade = 1
    var upgradePercent: int = 100 - ((playerShip.modules[
        playerShip.upgradeModule].upgradeProgress.float / maxUpgrade.float) * 100.0).int
    colorLabel(str = upgradeInfo, color = theme.colors[goldenColor],
        align = centered)
    setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [(col1 +
        col2 + 4).cfloat, 115])
    progressBar(value = upgradePercent, maxValue = 100, modifyable = false,
        tooltip = "The current ship's upgrade progress")
    setButtonStyle(field = textNormal, color = theme.colors[redColor])
    imageLabelButton(image = images[cancelIcon],
        tooltip = "Stop the current upgrade", label = "     Cancel"):
      cancelUpgrade(dialog = dialog)
    restoreButtonStyle()
  if playerShip.repairModule > -1:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
        col1.cfloat, col2, 115])
    label(str = "Repair first:", tooltip = "If damaged, the module will be repaired as the first")
    colorLabel(str = playerShip.modules[playerShip.repairModule].name,
        color = theme.colors[goldenColor],
        tooltip = "If damaged, the module will be repaired as the first",
        align = centered)
    setButtonStyle(field = textNormal, color = theme.colors[redColor])
    imageLabelButton(image = images[cancelIcon],
        tooltip = "Remove the repair priority", label = "     Cancel"):
      setRepair()
    restoreButtonStyle()
  if playerShip.destinationX > 0 and playerShip.destinationY > 0:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
        col1.cfloat, col2, 115])
    label(str = "Destination:", tooltip = "The current travel destination of your ship")
    if skyMap[playerShip.destinationX][playerShip.destinationY].baseIndex > 0:
      colorLabel(str = skyBases[skyMap[playerShip.destinationX][
          playerShip.destinationY].baseIndex].name, color = theme.colors[
          goldenColor], tooltip = "The current travel destination of your ship",
          align = centered)
    else:
      colorLabel(str = "X: " & $playerShip.destinationX & " Y: " &
          $playerShip.destinationY, color = theme.colors[goldenColor],
          tooltip = "The current travel destination of your ship",
          align = centered)
    setButtonStyle(field = textNormal, color = theme.colors[redColor])
    imageLabelButton(image = images[cancelIcon], label = "     Cancel",
        tooltip = "Remove the ship destination"):
      playerShip.destinationX = 0
      playerShip.destinationY = 0
    restoreButtonStyle()
  setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [col1.cfloat,
      col2, 115])
  label(str = "Home:", tooltip = "Your ship the current home base")
  colorLabel(str = skyBases[playerShip.homeBase].name, color = theme.colors[
      goldenColor], tooltip = "Your ship the current home base",
      align = centered)
  imageLabelButton(image = images[showIcon],
      tooltip = "Show the home base on map", label = "     Show"):
    centerX = skyBases[playerShip.homeBase].skyX
    centerY = skyBases[playerShip.homeBase].skyY
    state = map
  setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [col1.cfloat, col2])
  label(str = "Weight:", tooltip = "The ship weight. The more heavy is ship, the slower it fly and need stronger engines")
  try:
    colorLabel(str = $countShipWeight(ship = playerShip) & "kg",
        color = theme.colors[goldenColor],
        tooltip = "The ship weight. The more heavy is ship, the slower it fly and need stronger engines",
        align = centered)
  except:
    dialog = setError(message = "Can't show the ship's weight")
    return
  setLayoutRowDynamic(height = buttonHeight, cols = 1)
  label(str = "Your reputation among factions", alignment = centered)
  setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [col1.cfloat, col2])
  for index, faction in factionsList:
    labelButton(title = faction.name, tooltip = "Show information about the faction"):
      try:
        factionDescription = faction.description[0..faction.description.rfind(
            sub = '\n') - 1]
        factionName = faction.name
        dialog = factionInfoDialog
        setDialog(x = gameSettings.windowWidth / 6,
            y = gameSettings.windowHeight / 6)
      except:
        dialog = setError(message = "Can't show information about the faction.")
        return
    let repLevel: int = getReputation(factionIndex = index)
    colorLabel(str = getReputationText(reputationLevel = repLevel), color = (
        if repLevel > 0: theme.colors[greenColor] elif repLevel <
        0: theme.colors[redColor] else: theme.colors[goldenColor]),
            tooltip = "Your reputation with the faction", align = centered)

var hasOptions: bool = false

proc showShipInfo*(state: var GameState; dialog: var GameDialog) {.raises: [],
    tags: [RootEffect], contractual.} =
  ## Show the screen with information about the player's ship
  ##
  ## * state - the current game's state
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameters state and dialog. The latter is modified if
  ## any error happened.
  if showHeader(dialog = dialog, close = previous, state = state,
      options = shipInfoTab in {1, 3}):
    return
  if updateData:
    refreshCargoList(dialog = dialog)
  # Show tab buttons
  changeStyle(field = spacing, x = 0, y = 0):
    changeStyle(field = buttonRounding, value = 0):
      setLayoutRowDynamic(height = tabHeight, cols = 4)
      const
        tabs: array[4, string] = ["General", "Crew", "Modules", "Cargo"]
        tabsTooltips: array[4, string] = ["General information about your ship",
            "The list of crew members and passengers on your ship",
            "The list of modules installed on your ship", "The list of items in your ship"]
      for index, tab in tabs:
        try:
          if shipInfoTab == index:
            changeStyle(src = active, dest = normal):
              labelButton(title = tab, tooltip = tabsTooltips[index]):
                discard
          else:
            labelButton(title = tab, tooltip = tabsTooltips[index]):
              shipInfoTab = index.cint
              if index == 0:
                hasOptions = false
              else:
                hasOptions = true
        except:
          dialog = setError(message = "Can't set the tabs buttons.")
  var height: float = (gameSettings.windowHeight.float - buttonHeight -
      gameSettings.messagesPosition.float - tabHeight)
  case shipInfoTab
  # General info about the player's ship
  of 0:
    setLayoutRowDynamic(height = height, cols = 1)
    group(title = "ShipInfo", flags = {windowNoFlags}):
      if dialog != none:
        windowDisable()
      showGeneralInfo(dialog = dialog, state = state)
  # The player's ship's crew info
  of 1:
    showCrewInfo(dialog = dialog, height = height)
  # The player's ship's modules info
  of 2:
    showModulesInfo(dialog = dialog, height = height)
  # The player's ship's cargo info
  of 3:
    showCargoInfo(dialog = dialog, height = height)
  else:
    dialog = setError(message = "Wrong number of tab")
  showLastMessages(theme = theme, dialog = dialog,
      height = gameSettings.windowHeight.float - height - 105, state = state)
