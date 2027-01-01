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

## Provides code related to the information about the player's ship's modules
## members, like listing them, showing information, changing their settings,
## etc.

import std/[algorithm, colors, tables]
import contracts, nimalyzer, nuklear/nuklear_sdl_renderer
import ../[config, crafts, crewinventory, game, items, messages, missions,
    ships, shipscargo, shipscrew, shipsupgrade, types]
import coreui, dialogs, errordialog, setui, table, themes

type
  ModulesSortOrders = enum
    nameAsc, nameDesc, damageAsc, damageDesc, infoAsc, infoDesc, none
  AssignType = enum
    crew, ammo, skill

const defaultModulesSortOrder: ModulesSortOrders = none

var modulesSortOrder: ModulesSortOrders = defaultModulesSortOrder

proc getModuleInfo(moduleIndex: Natural): string {.raises: [],
    tags: [], contractual.} =
  ## Get the additional information about the module
  ##
  ## * moduleIndex - the index of the module in the player's ship to show info
  ##
  ## Returns the string with the additional information about the module or the
  ## empty string if no info is available
  let module: ModuleData = playerShip.modules[moduleIndex]
  case module.mType
  of gun:
    try:
      if module.ammoIndex in 0..playerShip.cargo.high and itemsList[
          playerShip.cargo[module.ammoIndex].protoIndex].itemType ==
          itemsTypesList[modulesList[module.protoIndex].value - 1]:
        result = "Uses " & itemsList[playerShip.cargo[
            module.ammoIndex].protoIndex].name & ", "
      else:
        result = "No ammunition assigned, "
    except:
      result = "No ammunition assigned, "
    if module.owner[0] == -1:
      result.add(y = " no gunner.")
    else:
      result.add(y = " " & playerShip.crew[module.owner[0]].name & " is gunner.")
  of workshop:
    let recipeName: string = try:
        getWorkshopRecipeName(workshop = moduleIndex)
      except:
        ""
    if recipeName.len > 0:
      result = recipeName
      var hasWorkers: bool = false
      for owner in module.owner:
        if owner > -1:
          if hasWorkers:
            result.add(y = ", " & playerShip.crew[owner].name)
          else:
            result.add(y = ", workers: " & playerShip.crew[owner].name)
          hasWorkers = true
      if not hasWorkers:
        result.add(y = ", no workers assigned")
      result.add(y = ".")
    else:
      result = "No crafting order."
  of engine:
    if module.disabled:
      result = "Engine disabled"
  of trainingRoom:
    try:
      if module.trainedSkill > 0:
        result = "Set for training " & skillsList[module.trainedSkill].name
        var hasTrainees: bool = false
        for owner in module.owner:
          if owner > -1:
            if hasTrainees:
              result.add(y = ", " & playerShip.crew[owner].name)
            else:
              result.add(y = ", trainees: " & playerShip.crew[owner].name)
            hasTrainees = true
        if not hasTrainees:
          result.add(y = ", no trainees assigned")
        result.add(y = ".")
      else:
        result = "Not set for training."
    except:
      result = "Not set for training."
  else:
    discard

proc sortModules(sortAsc, sortDesc: ModulesSortOrders;
    dialog: var GameDialog) {.raises: [], tags: [RootEffect], contractual,
    ruleOff: "params".} =
  ## Sort the modules on the list
  ##
  ## * sortAsc  - the sorting value for ascending sort
  ## * sortDesc - the sorting value for descending sort
  ## * dialog   - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  if modulesSortOrder == sortAsc:
    modulesSortOrder = sortDesc
  else:
    modulesSortOrder = sortAsc
  type LocalModuleData = object
    name: string
    damage: float
    id: Natural
    info: string
  var localModules: seq[LocalModuleData] = @[]
  for index, module in playerShip.modules:
    localModules.add(y = LocalModuleData(name: module.name, damage: (
        module.durability / module.maxDurability).float, id: index,
        info: getModuleInfo(moduleIndex = index)))

  proc sortModules(x, y: LocalModuleData): int {.raises: [], tags: [],
      contractual, ruleOn: "params".} =
    ## Compare two modules and return which should go first, based on the sort
    ## order of the modules
    ##
    ## * x - the first member to compare
    ## * y - the second member to compare
    ##
    ## Returns 1 if the first module should go first, -1 if the second module
    ## should go first.
    case modulesSortOrder
    of nameAsc:
      if x.name < y.name:
        return 1
      return -1
    of nameDesc:
      if x.name > y.name:
        return 1
      return -1
    of damageAsc:
      if x.damage < y.damage:
        return 1
      return -1
    of damageDesc:
      if x.damage > y.damage:
        return 1
      return -1
    of infoAsc:
      if x.info < y.info:
        return 1
      return -1
    of infoDesc:
      if x.info > y.info:
        return 1
      return -1
    of none:
      return -1

  localModules.sort(cmp = sortModules)
  modulesIndexes = @[]
  for module in localModules:
    modulesIndexes.add(y = module.id)

var
  moduleIndex*: Natural = 0 ## The index of currently selected module
  dialogWidth: float = gameSettings.windowWidth.float - 20
  viewWidth: float = dialogWidth - buttonHeight - 5
  col1: float = viewWidth * 0.3
  col2a: float = viewWidth - col1
  col2b: float = viewWidth - col1 - 100
  col2c: float = viewWidth - col1 - 200
  col3: float = col2a / 3

proc setModuleInfo(data: int; dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual.} =
  ## Set the dialog with information about the selected module
  ##
  ## * data   - the index of the selected item
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  moduleIndex = data
  dialog = moduleInfoDialog
  dialogWidth = gameSettings.windowWidth.float - 20
  viewWidth = dialogWidth - buttonHeight - 5
  col1 = viewWidth * 0.3
  col2a = viewWidth - col1
  col2b = viewWidth - col1 - 100
  col2c = viewWidth - col1 - 205
  col3 = col2a / 3
  setDialog(x = 10, y = gameSettings.windowHeight.float / 10)

proc addUpgradeButton(upgradeType: ShipUpgrade; buttonTooltip: string;
    module: ModuleData; dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual.} =
  ## Add button related to upgrading the mdule
  ##
  ## * upgradeType   - the type of the upgrade to start after clicking the
  ##                   button
  ## * buttonTooltip - the tooltip to show on the button
  ## * module        - the currently selected module
  ## * dialog        - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  if module.upgradeAction == upgradeType and playerShip.upgradeModule == moduleIndex:
    setButtonStyle(field = textNormal, color = theme.colors[redColor])
    imageLabelButton(image = images[cancelIcon],
        tooltip = "Stop upgrading the " & buttonTooltip, label = "    Stop"):
      try:
        stopUpgrade()
      except CrewOrderError:
        dialog = setMessage(message = getCurrentExceptionMsg(),
            title = "Can't give orders")
      except:
        dialog = setError(message = "Can't give orders to a crew member.")
    restoreButtonStyle()
  else:
    setButtonStyle(field = textNormal, color = theme.colors[greenColor])
    imageLabelButton(image = images[upgradeButtonIcon],
        tooltip = "Start upgrading the " & buttonTooltip, label = "     Start"):
      let upgradeNumber: Positive = case upgradeType
        of maxValue:
          2
        of value:
          3
        else:
          1
      try:
        startUpgrading(moduleIndex = moduleIndex, upgradeType = upgradeNumber)
      except:
        dialog = setError(message = "Can't set upgrade for the module.")
        return
      try:
        updateOrders(ship = playerShip)
      except:
        dialog = setError(message = "Can't update crew orders.")
    restoreButtonStyle()

proc showModuleDamage(module: ModuleData; dialog: var GameDialog) {.raises: [],
    tags: [RootEffect], contractual.} =
  ## Show information about the selected module's damage
  ##
  ## * module - the currently selected module
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  let moduleMaxValue: Positive = try:
      (modulesList[module.protoIndex].durability.float * 1.5).Positive
    except:
      dialog = setError(message = "Can't count the module's max value.")
      return
  if module.maxDurability < moduleMaxValue:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 4, ratio = [
        col1.cfloat, col2c, 100, 100])
  else:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
        col1.cfloat, col2b, 100])
  label(str = "Status:")
  let damagePercent: float = (module.durability.float /
        module.maxDurability.float)
  var statusTooltip: string = if damagePercent < 1.0 and damagePercent > 0.79:
        "Slightly damaged"
      elif damagePercent < 0.8 and damagePercent > 0.49:
        "Damaged"
      elif damagePercent < 0.5 and damagePercent > 0.19:
        "Heavily damaged"
      elif damagePercent < 0.2 and damagePercent > 0.0:
        "Almost destroyed"
      elif damagePercent == 0.0:
        "Destroyed"
      else:
        "Not damaged"
  if module.maxDurability == moduleMaxValue:
    statusTooltip.add(y = " (max upgrade)")
  var value: int = module.durability
  if damagePercent < 0.8 and damagePercent > 0.19:
    changeStyle(field = progressbar, color = theme.colors[yellowColor]):
      progressBar(value = value, maxValue = module.maxDurability,
          modifyable = false)
  elif damagePercent < 0.2:
    changeStyle(field = progressbar, color = theme.colors[redColor]):
      progressBar(value = value, maxValue = module.maxDurability,
          modifyable = false)
  else:
    progressBar(value = value, maxValue = module.maxDurability,
        modifyable = false, tooltip = statusTooltip)
  if playerShip.repairModule == moduleIndex:
    setButtonStyle(field = textNormal, color = theme.colors[redColor])
    imageLabelButton(image = images[cancelIcon],
        tooltip = "Remove the repair priority", label = "     Clear"):
      playerShip.repairModule = -1
      addMessage(message = "You removed the repair's priority.",
          mType = orderMessage)
    restoreButtonStyle()
  else:
    setButtonStyle(field = textNormal, color = theme.colors[greenColor])
    imageLabelButton(image = images[repairPriorityIcon],
        tooltip = "Repair the selected module as first when damaged.",
        label = "    Focus"):
      playerShip.repairModule = moduleIndex
      addMessage(message = "You assigned " & module.name &
          " as the repair's priority.", mType = orderMessage)
    restoreButtonStyle()
  if module.maxDurability < moduleMaxValue:
    addUpgradeButton(upgradeType = durability,
        buttonTooltip = "module's durability.", module = module,
        dialog = dialog)

proc showModuleUpgrade(module: ModuleData; dialog: var GameDialog) {.raises: [],
    tags: [RootEffect], contractual.} =
  ## Show information about the current upgrade of the module
  ##
  ## * module - the currently selected module
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  if module.upgradeAction == none:
    return
  var
    moduleInfo: string = ""
    maxUpgrade: Natural = 0
  case module.upgradeAction
  of durability:
    moduleInfo.add(y = "Durability")
    maxUpgrade = try:
        modulesList[module.protoIndex].durability
    except:
      dialog = setError(message = "Can't get max upgrade.")
      return
  of maxValue:
    try:
      case modulesList[module.protoIndex].mType
      of engine:
        moduleInfo.add(y = "Power")
        maxUpgrade = (modulesList[module.protoIndex].maxValue / 20).int
      of cabin:
        moduleInfo.add(y = "Quality")
        maxUpgrade = modulesList[module.protoIndex].maxValue
      of gun, batteringRam:
        moduleInfo.add(y = "Damage")
        maxUpgrade = modulesList[module.protoIndex].maxValue * 2
      of hull:
        moduleInfo.add(y = "Enlarge")
        maxUpgrade = modulesList[module.protoIndex].maxValue * 40
      of harpoonGun:
        moduleInfo.add(y = "Strength")
        maxUpgrade = modulesList[module.protoIndex].maxValue * 10
      else:
        discard
    except:
      dialog = setError(message = "Can't show info about upgrade.")
      return
  of value:
    try:
      if modulesList[module.protoIndex].mType == engine:
        moduleInfo.add(y = "Fuel usage")
        maxUpgrade = modulesList[module.protoIndex].value * 20
    except:
      dialog = setError(message = "Can't show info about fuel usage ugprade.")
      return
  else:
    discard
  maxUpgrade = (maxUpgrade.float * newGameSettings.upgradeCostBonus).int
  if maxUpgrade == 0:
    maxUpgrade = 1
  if playerShip.upgradeModule == moduleIndex:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
        col1.cfloat, col2b, 100])
  else:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
        col1.cfloat, col2a])
  label(str = "Upgrade progress:")
  var upgradePercent: int = 100 - ((module.upgradeProgress.float /
      maxUpgrade.float) * 100.0).int
  if upgradePercent > 74:
    progressBar(value = upgradePercent, maxValue = 100, modifyable = false,
        tooltip = moduleInfo)
  elif upgradePercent > 24:
    changeStyle(field = progressbar, color = theme.colors[yellowColor]):
      progressBar(value = upgradePercent, maxValue = 100, modifyable = false,
          tooltip = moduleInfo)
  else:
    changeStyle(field = progressbar, color = theme.colors[redColor]):
      progressBar(value = upgradePercent, maxValue = 100, modifyable = false,
          tooltip = moduleInfo)
  if playerShip.upgradeModule == moduleIndex:
    setButtonStyle(field = textNormal, color = theme.colors[redColor])
    imageLabelButton(image = images[cancelIcon],
        tooltip = "Stop upgrading the module", label = "    Stop"):
      try:
        stopUpgrade()
      except CrewOrderError:
        dialog = setMessage(message = getCurrentExceptionMsg(),
            title = "Can't give orders")
      except:
        dialog = setError(message = "Can't give orders to a crew member.")
    restoreButtonStyle()

proc showEngineInfo(module: ModuleData; dialog: var GameDialog) {.raises: [],
    tags: [RootEffect], contractual.} =
  ## Show information about the selected engine
  ##
  ## * module - the currently selected module
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  # Show the engine's power
  var moduleMaxValue2: Natural = try:
      (modulesList[module.protoIndex].maxValue.float * 1.5).int
    except:
      dialog = setError(message = "Can't count the module max value.")
      return
  if module.maxDurability < moduleMaxValue2:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
        col1.cfloat, col2b, 100])
  else:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
        col1.cfloat, col2a])
  label(str = "Max power:")
  colorLabel(str = $module.power & (if module.power ==
      moduleMaxValue2: " (max upgrade)" else: ""), color = theme.colors[goldenColor])
  if module.power < moduleMaxValue2:
    addUpgradeButton(upgradeType = maxValue, buttonTooltip = "engine's power.",
        module = module, dialog = dialog)
  # Show the engine's fuel usage
  moduleMaxValue2 = try:
        (modulesList[module.protoIndex].value.float / 2.0).int
    except:
      dialog = setError(message = "Can't count the module's max value (2).")
      return
  if module.maxDurability > moduleMaxValue2:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
        col1.cfloat, col2b, 100])
  else:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
        col1.cfloat, col2a])
  label(str = "Fuel usage:")
  colorLabel(str = $module.fuelUsage & (if moduleMaxValue2 ==
      module.fuelUsage: " (max upgrade)" else: ""), color = theme.colors[goldenColor])
  if module.fuelUsage > moduleMaxValue2:
    addUpgradeButton(upgradeType = value,
        buttonTooltip = "engine's fuel usage.",
        module = module, dialog = dialog)
  # Show engine state
  setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [col1.cfloat,
      col2b, 100])
  label(str = "State:")
  colorLabel(str = (if module.disabled: "Disabled" else: "Enabled"),
      color = theme.colors[goldenColor])
  let
    tooltip: string = "Turn " & (if module.disabled: "on " else: "off ") &
        " the engine"
    label: string = "    " & (if module.disabled: "On" else: "Off")
    icon: PImage = (if module.disabled: images[powerOnIcon] else:
      images[powerOffIcon])
  setButtonStyle(field = textNormal, color = (if module.disabled: theme.colors[
      greenColor] else: theme.colors[redColor]))
  imageLabelButton(image = icon, tooltip = tooltip, label = label):
    if playerShip.modules[moduleIndex].disabled:
      playerShip.modules[moduleIndex].disabled = false
      addMessage(message = "You enabled " & playerShip.modules[
          moduleIndex].name & ".", mType = orderMessage)
    else:
      var canDisable: bool = false
      for index, module in playerShip.modules:
        if module.mType == ModuleType2.engine and (not module.disabled and
            index != moduleIndex):
          canDisable = true
          break
      if not canDisable:
        dialog = setMessage(message = "You can't disable this engine because it is your last working engine.",
            title = "Can't disable engine")
        return
      playerShip.modules[moduleIndex].disabled = true
      addMessage(message = "You disabled " & playerShip.modules[
          moduleIndex].name & ".", mType = orderMessage)
  restoreButtonStyle()

proc addOwnersInfo(module: ModuleData; ownersName: string;
    addButton: bool = false; dialog: var GameDialog) {.raises: [], tags: [],
        contractual.} =
  ## Show information about the selected module's owners
  ##
  ## * module     - the currently selected module
  ## * ownersName - the text to display on the label for owners
  ## * addButton  - if true, add the button to manipulate the owners
  ## * dialog     - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified when the player
  ## wants to assign crew members to the module.
  var ownersText: string = ownersName
  if module.owner.len > 1:
    ownersText.add(y = "s")
  ownersText.add(y = " (max " & $module.owner.len & "):")
  setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [col1.cfloat,
      col2b, 100])
  label(str = ownersText)
  ownersText = ""
  var haveOwner: bool = false
  for owner in module.owner:
    if owner > -1:
      if haveOwner:
        ownersText.add(y = ", ")
      haveOwner = true
      ownersText.add(y = playerShip.crew[owner].name)
  if not haveOwner:
    ownersText.add(y = "none")
  colorLabel(str = ownersText, color = theme.colors[goldenColor])
  if addButton:
    imageLabelButton(image = images[assignCrewIcon],
        tooltip = "Assign crew members to the module.", label = "     Assign"):
      setDialog(y = gameSettings.windowHeight.float / 10)
      dialog = assignCrewDialog

proc assignModule(assignAction: AssignType; assignIndex: Natural;
    dialog: var GameDialog) {.raises: [], tags: [RootEffect], contractual.} =
  ## Assign member, ammo or skill to module
  ##
  ## * assignAction - the type of assignment
  ## * assignIndex  - the index of the thing to assign
  ## * dialog       - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  case assignAction
  of crew:
    try:
      case modulesList[playerShip.modules[moduleIndex].protoIndex].mType
      of cabin:
        block modulesLoop:
          for module in playerShip.modules.mitems:
            if module.mType == ModuleType2.cabin:
              for owner in module.owner.mitems:
                if owner == assignIndex:
                  owner = -1
                  break modulesLoop
        var assigned: bool = false
        for owner in playerShip.modules[moduleIndex].owner.mitems:
          if owner == -1:
            owner = assignIndex
            assigned = true
            break
        if not assigned:
          playerShip.modules[moduleIndex].owner[0] = assignIndex
        addMessage(message = "You assigned " & playerShip.modules[
            moduleIndex].name & " to " & playerShip.crew[assignIndex].name &
                ".",
            mType = orderMessage)
      of gun, harpoonGun:
        giveOrders(ship = playerShip, memberIndex = assignIndex,
            givenOrder = gunner, moduleIndex = moduleIndex)
      of alchemyLab..greenhouse:
        giveOrders(ship = playerShip, memberIndex = assignIndex,
            givenOrder = craft, moduleIndex = moduleIndex)
      of medicalRoom:
        giveOrders(ship = playerShip, memberIndex = assignIndex,
            givenOrder = heal, moduleIndex = moduleIndex)
      of trainingRoom:
        giveOrders(ship = playerShip, memberIndex = assignIndex,
            givenOrder = train, moduleIndex = moduleIndex)
      else:
        discard
    except CrewNoSpaceError, CrewOrderError:
      dialog = setMessage(message = getCurrentExceptionMsg(),
          title = "Can't assign crew")
      return
    except:
      dialog = setError(message = "Can't assign crew member to the module.")
      return
  of ammo:
    if playerShip.modules[moduleIndex].mType == ModuleType2.gun:
      playerShip.modules[moduleIndex].ammoIndex = assignIndex
    else:
      playerShip.modules[moduleIndex].harpoonIndex = assignIndex
    try:
      addMessage(message = "You assigned " & itemsList[playerShip.cargo[
          assignIndex].protoIndex].name & " to " & playerShip.modules[
          moduleIndex].name & ".", mType = orderMessage)
    except:
      dialog = setError(message = "Can't show message about assigned ammo.")
      return
  of skill:
    if playerShip.modules[moduleIndex].trainedSkill == assignIndex:
      return
    playerShip.modules[moduleIndex].trainedSkill = assignIndex
    try:
      addMessage(message = "You prepared " & playerShip.modules[
          moduleIndex].name & " for training " & skillsList[assignIndex].name &
          ".", mType = orderMessage)
    except:
      dialog = setError(message = "Can't show message about assigned skill.")

proc showAssignCrewDialog*(dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual.} =
  ## Show assign the crew member UI
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  const
    width: float = 300
    height: float = 400

  let
    module: ModuleData = playerShip.modules[moduleIndex]
    windowName: string = "Assign a crew member to " & module.name
  updateDialog(width = width, height = height)
  window(name = windowName, x = dialogX, y = dialogY, w = width, h = height,
      flags = {windowBorder, windowTitle, windowMovable, windowNoScrollbar}):
    var assigned: Natural = 0
    setLayoutRowDynamic(height = height - buttonHeight - labelHeight -
        60, cols = 1)
    group(title = "CrewGroup", flags = {windowNoFlags}):
      setLayoutRowDynamic(height = buttonHeight, cols = 1)
      for index, member in playerShip.crew:
        var checked: bool = index in module.owner
        if checkbox(label = member.name, checked = checked):
          if checked and assigned == module.owner.len:
            checked = false
          if checked:
            assignModule(assignAction = crew, assignIndex = index,
                dialog = dialog)
          else:
            for owner in playerShip.modules[moduleIndex].owner.mitems:
              if owner == index:
                owner = -1
                break
            try:
              if modulesList[module.protoIndex].mType != ModuleType.cabin:
                giveOrders(ship = playerShip, memberIndex = crewIndex,
                    givenOrder = rest, moduleIndex = -1,
                    checkPriorities = false)
            except CrewOrderError, CrewNoSpaceError:
              dialog = setMessage(message = getCurrentExceptionMsg(),
                  title = "Can't give a order")
              return
            except:
              dialog = setError(message = "Can't give order to a crew member.")
              return
        if checked:
          assigned.inc
    setLayoutRowDynamic(height = labelHeight, cols = 1)
    label(str = "Available: " & $(module.owner.len - assigned))
    setLayoutRowDynamic(height = buttonHeight, cols = 1)
    addCloseButton(dialog = dialog, isPopup = false)
    if dialog == none:
      dialog = moduleInfoDialog
      setDialog(x = 10, y = gameSettings.windowHeight.float / 10)

  windowSetFocus(name = windowName)

proc showAssignAmmoDialog*(dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual.} =
  ## Show assign the ammo UI
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  const
    width: float = 300
    height: float = 200
    windowName: string = "Assign an ammo"

  let
    ammoIndex: int = (if playerShip.modules[moduleIndex].mType ==
        ModuleType2.gun: playerShip.modules[
        moduleIndex].ammoIndex else: playerShip.modules[
        moduleIndex].harpoonIndex)
  updateDialog(width = width, height = height)
  window(name = windowName, x = dialogX, y = dialogY, w = width, h = height,
      flags = {windowBorder, windowTitle, windowMovable, windowNoScrollbar}):
    setLayoutRowDynamic(height = height - buttonHeight - 60, cols = 1)
    group(title = "AmmoGroup", flags = {windowNoFlags}):
      setLayoutRowDynamic(height = buttonHeight, cols = 1)
      for index, item in playerShip.cargo:
        try:
          if itemsList[item.protoIndex].itemType == itemsTypesList[modulesList[
              playerShip.modules[moduleIndex].protoIndex].value - 1] and
                  index != ammoIndex:
            labelButton(title = itemsList[item.protoIndex].name):
              dialog = moduleInfoDialog
              setDialog(x = 10, y = gameSettings.windowHeight.float / 10)
              assignModule(assignAction = ammo, assignIndex = index,
                  dialog = dialog)
        except:
          dialog = setError(message = "Can't add an ammo button.")
          return
    setLayoutRowDynamic(height = buttonHeight, cols = 1)
    addCloseButton(dialog = dialog, isPopup = false)
    if dialog == none:
      dialog = moduleInfoDialog
      setDialog(x = 10, y = gameSettings.windowHeight.float / 10)

  windowSetFocus(name = windowName)

proc sortSkills(sortAsc, sortDesc: ModulesSortOrders;
    dialog: var GameDialog) {.raises: [], tags: [RootEffect], contractual,
    ruleOff: "params".} =
  ## Sort the skills on the list
  ##
  ## * sortAsc  - the sorting value for ascending sort
  ## * sortDesc - the sorting value for descending sort
  ## * dialog   - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  discard

proc assignSkill(data: int; dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual, ruleOn: "params".} =
  ## Assign the selected skill to the selected training room
  ##
  ## * data   - the index of the selected skill
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  assignModule(assignAction = skill, assignIndex = data, dialog = dialog)

proc showAssignSkillDialog*(dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual.} =
  ## Show assign the skill to train UI
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  const
    width: float = 500
    height: float = 400
    skillHeaders: array[2, HeaderData[ModulesSortOrders]] = [HeaderData[
        ModulesSortOrders](label: "Skill", sortAsc: none, sortDesc: none),
        HeaderData[ModulesSortOrders](label: "Training tool", sortAsc: none,
        sortDesc: none)]
    skillRatio: array[2, cfloat] = [230.cfloat, 230]

  let
    module: ModuleData = playerShip.modules[moduleIndex]
    windowName: string = "Assign a skill to " & module.name
  updateDialog(width = width, height = height)
  window(name = windowName, x = dialogX, y = dialogY, w = width, h = height,
      flags = {windowBorder, windowTitle, windowMovable, windowNoScrollbar}):
    setLayoutRowDynamic(height = height - buttonHeight - 60, cols = 1)
    group(title = "SkillsGroup", flags = {windowNoFlags}):
      addHeader(headers = skillHeaders, ratio = skillRatio, tooltip = "",
          code = sortSkills, dialog = dialog)
      saveButtonStyle()
      setButtonStyle(field = borderColor, a = 0)
      try:
        setButtonStyle(field = normal, color = theme.colors[tableRowColor])
        setButtonStyle(field = textNormal, color = theme.colors[tableTextColor])
      except:
        dialog = setError(message = "Can't set table color")
        return
      setButtonStyle(field = rounding, value = 0)
      setButtonStyle(field = border, value = 0)
      for index, skill in skillsList:
        var
          protoIndex: int = -1
          toolName: string = ""
        if skill.tool.len > 0:
          protoIndex = findProtoItem(itemType = skill.tool)
          toolName = try:
              (if itemsList[protoIndex].showType.len > 0: itemsList[
                  protoIndex].showType else: itemsList[protoIndex].itemType)
            except:
              dialog = setError(message = "Can't get the tool name.")
              return
        var
          skillName: string = skill.name
          toolColor: Color = theme.colors[greenColor]
        try:
          if getItemAmount(itemType = itemsList[protoIndex].itemType) == 0:
            skillName.add(y = " (no tool)")
            toolColor = theme.colors[redColor]
        except:
          dialog = setError(message = "Can't check item amount.")
          return
        addButton(label = skillName, tooltip = "Press mouse " & (
            if gameSettings.rightButton: "right" else: "left") &
            " button to set as trained skill", data = index, code = assignSkill,
            dialog = dialog)
        setButtonStyle(field = textNormal, color = toolColor)
        addButton(label = toolName, tooltip = "Press mouse " & (
            if gameSettings.rightButton: "right" else: "left") &
            " button to set as trained skill", data = index, code = assignSkill,
            dialog = dialog)
        setButtonStyle(field = textNormal, color = theme.colors[tableTextColor])
      restoreButtonStyle()
    setLayoutRowDynamic(height = buttonHeight, cols = 1)
    addCloseButton(dialog = dialog, isPopup = false)
    if dialog == none:
      dialog = moduleInfoDialog
      setDialog(x = 10, y = gameSettings.windowHeight.float / 10)

  windowSetFocus(name = windowName)

proc showCabinInfo(module: ModuleData; dialog: var GameDialog) {.raises: [],
    tags: [RootEffect], contractual.} =
  ## Show information about the selected cabin
  ##
  ## * module - the currently selected module
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog.
  var isPassenger: bool = false
  block missionLoop:
    for mission in acceptedMissions:
      if mission.mType == passenger:
        for owner in module.owner:
          if mission.data == owner:
            isPassenger = true
            break missionLoop
  addOwnersInfo(module = module, ownersName = "Owner", addButton = true,
      dialog = dialog)
  # Show information about cabin's cleanliness
  setLayoutRowStatic2(height = labelHeight.int, cols = 2, ratio = [col1.cfloat, col2a])
  label(str = "Cleanliness:")
  var damagePercent2: Natural = ((module.cleanliness.float /
      module.quality.float) * 100.0).Natural
  case damagePercent2
  of 0:
    changeStyle(field = progressbar, color = theme.colors[redColor]):
      progressBar(value = damagePercent2, maxValue = 100, modifyable = false,
          tooltip = "Ruined")
  of 1..19:
    changeStyle(field = progressbar, color = theme.colors[redColor]):
      progressBar(value = damagePercent2, maxValue = 100, modifyable = false,
          tooltip = "Very dirty")
  of 20..49:
    changeStyle(field = progressbar, color = theme.colors[yellowColor]):
      progressBar(value = damagePercent2, maxValue = 100, modifyable = false,
          tooltip = "Dirty")
  of 50..79:
    changeStyle(field = progressbar, color = theme.colors[yellowColor]):
      progressBar(value = damagePercent2, maxValue = 100, modifyable = false,
          tooltip = "Dusty")
  of 80..99:
    progressBar(value = damagePercent2, maxValue = 100, modifyable = false,
        tooltip = "Bit dusty")
  else:
    progressBar(value = damagePercent2, maxValue = 100, modifyable = false,
        tooltip = "Clean")
  # Show information about cabin's quality
  let moduleMaxValue2: Positive = try:
        (modulesList[module.protoIndex].maxValue.float * 1.5).Positive
    except:
      dialog = setError(message = "Can't count the cabin's max value.")
      return
  if module.quality < moduleMaxValue2:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
        col1.cfloat, col2b, 100])
  else:
    setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
        col1.cfloat, col2a])
  label(str = "Quality:")
  var quality: Natural = ((module.quality.float / 100.0) * 100.0).Natural
  changeStyle(field = progressbar, color = theme.colors[blueColor]):
    progressBar(value = quality, maxValue = 100, modifyable = false,
        tooltip = getCabinQuality(quality = module.quality) & (
        if module.quality ==
        moduleMaxValue2: " (max upgrade)" else: ""))
  if module.quality < moduleMaxValue2:
    addUpgradeButton(upgradeType = maxValue, buttonTooltip = "cabin's quality",
        module = module, dialog = dialog)

proc showModuleInfo*(dialog: var GameDialog) {.raises: [], tags: [
    RootEffect], contractual.} =
  ## Show the dialog with information about the selected module
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ##
  ## Returns the modified parameter dialog.
  let height: float = gameSettings.windowHeight.float - 100

  let
    module: ModuleData = playerShip.modules[moduleIndex]
    windowName: string = module.name
  updateDialog(width = dialogWidth, height = height)
  window(name = windowName, x = dialogX, y = dialogY, w = dialogWidth,
      h = height, flags = {windowBorder, windowTitle, windowMovable,
          windowNoScrollbar}):
    setLayoutRowDynamic(height = height - buttonHeight - 60, 1)
    group(title = "SkillsGroup", flags = {windowNoFlags}):
      setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
          col1.cfloat, col2b - 15, 115])
      # Show the module's name
      label(str = "Name:")
      colorLabel(str = module.name, color = theme.colors[goldenColor])
      imageLabelButton(image = images[editIcon],
          tooltip = "Set a new name for the module", label = "    Rename"):
        dialog = renameModuleDialog
        setDialog(x = gameSettings.windowWidth.float / 4)
      # Show the module's status
      showModuleDamage(module = module, dialog = dialog)
      setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
          col1.cfloat, col2a])
      # Show the module's weight
      label(str = "Weight:")
      colorLabel(str = $module.weight & " kg", color = theme.colors[goldenColor])
      # Show the module's size
      label(str = "Size:")
      try:
        colorLabel(str = $modulesList[module.protoIndex].size,
            color = theme.colors[goldenColor])
      except:
        dialog = setError(message = "Can't show the module's size")
        return
      # Show the module's repair material
      setLayoutRowStatic2(height = buttonHeight.int, cols = 4, ratio = [
          col1.cfloat, col3, col3, col3])
      label(str = "Repair material:")
      var manyMaterials: bool = false
      for item in itemsList.values:
        try:
          if item.itemType == modulesList[module.protoIndex].repairMaterial:
            if manyMaterials:
              label(str = " or ")
            colorLabel(str = item.name, color = theme.colors[(if findItem(
                inventory = playerShip.cargo, itemType = item.itemType,
                itemQuality = any, craftBonus = any, craftMalus = any) ==
                -1: redColor else: goldenColor)])
            manyMaterials = true
        except:
          dialog = setError(message = "Can't count repair material.")
          return
      # Show the module's upgrade skill
      setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
          col1.cfloat, col2a])
      label(str = "Repair skill:")
      try:
        colorLabel(str = skillsList[modulesList[
            module.protoIndex].repairSkill].name & "/" & attributesList[skillsList[
            modulesList[module.protoIndex].repairSkill].attribute].name,
            color = theme.colors[goldenColor])
      except:
        dialog = setError(message = "Can't show repair skill.")
        return
      # Show the module's upgrade action
      showModuleUpgrade(module = module, dialog = dialog)
      # Show information specific to the module's type
      case module.mType
      # Show information about engine
      of engine:
        showEngineInfo(module = module, dialog = dialog)
      # Show information about cargo room
      of cargoRoom:
        setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
            col1.cfloat, col2a])
        label(str = "Max cargo:")
        try:
          colorLabel(str = $modulesList[module.protoIndex].maxValue & " kg",
              color = theme.colors[goldenColor])
        except:
          dialog = setError(message = "Can't show the max cargo.")
          return
      # Show information about hull
      of hull:
        let moduleMaxValue2: int = try:
            (modulesList[module.protoIndex].maxValue.float * 1.5).int
          except:
            dialog = setError(message = "Can't count the module's max value (3).")
            return
        if module.maxModules < moduleMaxValue2:
          setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
              col1.cfloat, col2b, 100])
        else:
          setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
              col1.cfloat, col2a])
        label(str = "Modules installed:")
        colorLabel(str = $module.installedModules & " / " & $module.maxModules &
            (if module.maxModules == moduleMaxValue2: " (max upgrade)" else: ""),
            color = theme.colors[goldenColor])
        if module.maxModules < moduleMaxValue2:
          addUpgradeButton(upgradeType = maxValue,
              buttonTooltip = "hull's size so it can have more modules installed",
              module = module, dialog = dialog)
      # Show information about cabin
      of cabin:
        showCabinInfo(module = module, dialog = dialog)
      # Show information about guns and harpoon guns
      of gun, harpoonGun:
        # Show information about gun's strength
        let
          moduleStrength: int = try:
              (if modulesList[module.protoIndex].mType ==
                ModuleType.gun: module.damage else: module.duration)
            except:
              dialog = setError(message = "Can't count the module's strength.")
              return
          moduleMaxValue2: Positive = try:
                (modulesList[module.protoIndex].maxValue.float * 1.5).Positive
            except:
              dialog = setError(message = "Can't count the gun's max value.")
              return
        if moduleStrength < moduleMaxValue2:
          setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
              col1.cfloat, col2b, 100])
        else:
          setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
              col1.cfloat, col2a])
        label(str = "Strength:")
        colorLabel(str = $moduleStrength & (if moduleStrength ==
            moduleMaxValue2: " (max upgrade)" else: ""), color = theme.colors[goldenColor])
        if moduleStrength < moduleMaxValue2:
          try:
            addUpgradeButton(upgradeType = maxValue, buttonTooltip = (
                if modulesList[module.protoIndex].mType ==
                ModuleType.gun: "damage" else: "strength") & " of gun",
                module = module, dialog = dialog)
          except:
            dialog = setError(message = "Can't show the gun's upgrade button.")
            return
        # Show information about gun's owners
        addOwnersInfo(module = module, ownersName = "Gunner", addButton = true,
            dialog = dialog)
        # Show information about gun's ammunition
        var haveAmmo: bool = false
        let ammoIndex: int = (if module.mType ==
            ModuleType2.gun: module.ammoIndex else: module.harpoonIndex)
        try:
          if ammoIndex in playerShip.cargo.low..playerShip.cargo.high and
              itemsList[playerShip.cargo[ammoIndex].protoIndex].itemType ==
              itemsTypesList[modulesList[module.protoIndex].value - 1]:
            haveAmmo = true
        except:
          dialog = setError(message = "Can't check for the ammo.")
          return
        if haveAmmo:
          setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
              col1.cfloat - 5, col2b, 107])
        else:
          setLayoutRowStatic2(height = (labelHeight * 4).int, cols = 3,
              ratio = [col1.cfloat - 5, col2b, 107])
        label(str = "Ammunition:")
        group(title = "ammoInfo", flags = (if haveAmmo: {
            windowNoScrollbar} else: {windowNoFlags})):
          setLayoutRowDynamic(height = labelHeight, cols = 1)
          try:
            if haveAmmo:
              colorLabel(str = itemsList[playerShip.cargo[
                  ammoIndex].protoIndex].name, color = theme.colors[goldenColor])
          except:
            dialog = setError(message = "Can't check for the ammo.")
            return
          if not haveAmmo:
            var mAmount: Natural = 0
            for index, item in itemsList:
              try:
                if item.itemType == itemsTypesList[modulesList[
                    module.protoIndex].value - 1]:
                  colorLabel(str = item.name, color = theme.colors[(if findItem(
                      inventory = playerShip.cargo, protoIndex = index,
                      itemQuality = any, craftBonus = any, craftMalus = any) >
                      -1: goldenColor else: redColor)])
                  mAmount.inc
              except:
                dialog = setError(message = "Can't find ammo.")
                return
        group(title = "ammoButton", flags = {windowNoScrollbar}):
          setLayoutRowDynamic(height = buttonHeight, cols = 1)
          for index, item in playerShip.cargo:
            try:
              if itemsList[item.protoIndex].itemType == itemsTypesList[
                  modulesList[module.protoIndex].value - 1] and index != ammoIndex:
                imageLabelButton(image = images[assignAmmoIcon],
                    label = "     Assign",
                        tooltip = "Assing an ammo to the gun."):
                  setDialog(y = gameSettings.windowHeight.float / 10)
                  dialog = assignAmmoDialog
                break
            except:
              dialog = setError(message = "Can't set gun's ammo button.")
              return
        # Show information about gun's fire rate
        if module.mType == ModuleType2.gun:
          setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
              col1.cfloat, col2a])
          label(str = "Max fire rate:")
          try:
            colorLabel(str = (if modulesList[module.protoIndex].speed >
                0: $modulesList[module.protoIndex].speed &
                " each turn" else: "1 every " & $(modulesList[
                module.protoIndex].speed.abs) & " turns"), color = theme.colors[goldenColor])
          except:
            dialog = setError(message = "Can't show the info about fire rate.")
            return
      # Show information about turrets
      of turret:
        label(str = "Weapon:")
        colorLabel(str = (if module.gunIndex > -1: playerShip.modules[
            module.gunIndex].name else: "none"), color = theme.colors[goldenColor])
      # Show information about workshops
      of workshop:
        # Show information about workshop owners
        addOwnersInfo(module = module, ownersName = "Worker",
            addButton = module.craftingIndex.len > 0, dialog = dialog)
        # Show information about workshop order
        let recipeName: string = try:
            getWorkshopRecipeName(workshop = moduleIndex)
          except:
            dialog = setError(message = "Can't get the recipe name.")
            return
        if recipeName.len > 0:
          setLayoutRowStatic2(height = (labelHeight.int * 4), cols = 3,
              ratio = [col1.cfloat, col2b, 100])
          label(str = "Order:")
          colorLabel(str = recipeName, color = theme.colors[goldenColor])
          setButtonStyle(field = textNormal, color = theme.colors[redColor])
          imageLabelButton(image = images[cancelIcon],
              tooltip = "Cancel the current crafting order",
                  label = "     Cancel"):
            try:
              cancelCraftOrder(moduleIndex = moduleIndex)
            except CrewOrderError, CrewNoSpaceError:
              dialog = setMessage(message = getCurrentExceptionMsg(),
                  title = "Can't cancel the order")
              return
            except:
              dialog = setError(message = "Can't cancel the order.")
              return
          restoreButtonStyle()
          setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
              col1.cfloat, col2a])
          label(str = "Finish order in:")
          colorLabel(str = $module.craftingTime & " mins", color = theme.colors[goldenColor])
        else:
          setLayoutRowStatic2(height = buttonHeight.int, cols = 2, ratio = [
              col1.cfloat, col2a])
          label(str = "Order:")
          colorLabel(str = "not set", color = theme.colors[goldenColor])
      # Show information about medical rooms
      of medicalRoom:
        var hasHealingTool: bool = false
        for member in playerShip.crew:
          try:
            if member.health < 100 and findItem(inventory = playerShip.cargo,
                itemType = factionsList[playerShip.crew[
                0].faction].healingTools, itemQuality = any, craftBonus = any,
                craftMalus = any) > -1:
              hasHealingTool = true
              break
          except:
            dialog = setError(message = "Can't find wounded crew members.")
            return
        addOwnersInfo(module = module, ownersName = "Medic",
            addButton = hasHealingTool, dialog = dialog)
      # Show information about training rooms
      of trainingRoom:
        # Show information about trainees
        addOwnersInfo(module = module, ownersName = "Trainee",
            addButton = module.trainedSkill > 0, dialog = dialog)
        # Show information about trained skill
        let trainText: string = try:
            (if module.trainedSkill > 0: skillsList[
              module.trainedSkill].name else: "not set")
          except:
            dialog = setError(message = "Can't set trainText.")
            return
        setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
            col1.cfloat, col2b, 100])
        label(str = "Trained skill:")
        colorLabel(str = trainText, color = theme.colors[goldenColor])
        imageLabelButton(image = images[assignCrewIcon],
            tooltip = "Assign a skill which will be trained in the training room.",
                label = "     Assign"):
          setDialog(y = gameSettings.windowHeight / 10,
              x = gameSettings.windowWidth / 10)
          dialog = assignSkillDialog
      # Show information about battering rams
      of batteringRam:
        let moduleMaxValue2: int = try:
            (modulesList[module.protoIndex].maxValue.float * 1.5).int
          except:
            dialog = setError(message = "Can't count the battering ram max value.")
            return
        if module.damage2 < moduleMaxValue2:
          setLayoutRowStatic2(height = buttonHeight.int, cols = 3, ratio = [
              col1.cfloat, col2b, 100])
        else:
          setLayoutRowStatic2(height = labelHeight.int, cols = 2, ratio = [
              col1.cfloat, col2a])
        label(str = "Strength:")
        colorLabel(str = $module.damage2 & (if module.damage2 ==
            moduleMaxValue2: " (max upgrade)" else: ""), color = theme.colors[goldenColor])
        if module.damage2 < moduleMaxValue2:
          addUpgradeButton(upgradeType = maxValue,
              buttonTooltip = "damage of battering ram", module = module,
              dialog = dialog)
      else:
        discard
      setLayoutRowDynamic(height = labelHeight * 3, cols = 1)
      try:
        if modulesList[module.protoIndex].description.len > 0:
          wrapLabel(str = "\n" & modulesList[module.protoIndex].description)
      except:
        dialog = setError(message = "Can't show the description.")
        return
    setLayoutRowDynamic(height = buttonHeight, cols = 1)
    addCloseButton(dialog = dialog, isPopup = false)

  windowSetFocus(name = windowName)

var xOffset: Natural = 0

proc showModulesInfo*(dialog: var GameDialog; height: float) {.raises: [],
    tags: [RootEffect], contractual.} =
  ## Show the list of the player's ship's modules
  ##
  ## * dialog - the current in-game dialog displayed on the screen
  ## * height - the height of the cargo table
  ##
  ## Returns the modified parameter dialog. It is modified if any error
  ## happened.
  # Show the list of modules
  const
    headers: array[3, HeaderData[ModulesSortOrders]] = [
      HeaderData[ModulesSortOrders](label: "Name", sortAsc: nameAsc,
          sortDesc: nameDesc),
      HeaderData[ModulesSortOrders](label: "Durability", sortAsc: damageAsc,
          sortDesc: damageDesc),
      HeaderData[ModulesSortOrders](label: "Additional info", sortAsc: infoAsc,
          sortDesc: infoDesc)]
    ratio: array[3, cfloat] = [300.cfloat, 200, 500]

  table(name = "ModulesTable", xScroll = xOffset, headers = headers,
      ratio = ratio, tableTooltip = "modules", tableHeight = height - 9,
      headerCode = sortModules):
    for index in modulesIndexes:
      if not isStartingRow():
        continue
      addButton(label = playerShip.modules[index].name,
          tooltip = "Show the module's info", data = index,
              code = setModuleInfo,
          dialog = dialog)
      addProgressBar(tooltip = "Show the module's info",
          value = playerShip.modules[index].durability,
          maxValue = playerShip.modules[index].maxDurability, data = index,
          code = setModuleInfo, dialog = dialog)
      addButton(label = getModuleInfo(moduleIndex = index),
          tooltip = "Show the module's info", data = index,
              code = setModuleInfo,
          dialog = dialog)
      if isLastRow():
        break
