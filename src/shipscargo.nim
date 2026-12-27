# Copyright 2022-2026 Bartek thindil Jasicki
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

## Provides code related to ships' cargo, like adding or removing items from
## it, counting free space or getting items amount.

import std/tables
import contracts, nimalyzer
import config, game, types

proc updateCargo*(ship: var ShipRecord; protoIndex: Natural = 0; amount: int;
    durability: ItemsDurability = defaultItemDurability; cargoIndex: int = -1;
    price: Natural = 0; quality: ObjectQuality; craftBonus: CraftBonuses;
    craftMalus: CraftMaluses) {.raises: [], tags: [], contractual.} =
  ## Updated the selected ship cargo, add or remove items to it
  ##
  ## * ship          - The ship which cargo will be updated
  ## * protoIndex    - The prototype index of the item which will be modified. Can
  ##                   be empty if cargoIndex is set
  ## * amount        - The amount of the item to add or delete from the cargo
  ## * durability    - The durability of the item to modify. Can be empty
  ## * cargoIndex    - The ship cargo index of the item which will be modified. Can
  ##                   be empty if protoIndex is set
  ## * price         - The price of the item which will be modified
  ## * quality       - The quality of the item which will be modified
  ## * craftBonus    - The crafting bonus for the item
  ## * craftMalus    - The crafting malus for the item
  ##
  ## Returns the modified ship parameter
  require:
    cargoIndex < ship.cargo.len
  body:
    var itemIndex: ExtendedNatural = -1
    if protoIndex > 0 and cargoIndex < 0:
      for index, item in ship.cargo:
        if item.protoIndex == protoIndex and item.durability == durability and
            item.quality == quality and item.craftBonus == craftBonus and
            item.craftMalus == craftMalus:
          itemIndex = index
          break
    else:
      itemIndex = cargoIndex
    if itemIndex == -1 and (protoIndex == 0 or amount < 0):
      return
    if itemIndex == -1:
      ship.cargo.add(y = initInventoryData(protoIndex = protoIndex,
          amount = amount, name = "", durability = durability, price = price,
          quality = quality,
          craftBonus = craftBonus, craftMalus = craftMalus))
      return
    {.ruleOff: "varDeclared".}
    let newAmount: int = ship.cargo[itemIndex].amount + amount
    {.ruleOn: "varDeclared".}
    if newAmount < 1:
      {.warning[UnsafeSetLen]: off.}
      ship.cargo.delete(i = itemIndex)
      {.warning[UnsafeSetLen]: on.}
      for module in ship.modules.mitems:
        if module.mType == ModuleType2.gun:
          if module.ammoIndex > itemIndex:
            {.ruleOff: "assignments".}
            module.ammoIndex = module.ammoIndex - 1
            {.ruleOn: "assignments".}
          elif module.ammoIndex == itemIndex:
            module.ammoIndex = -1
      return
    ship.cargo[itemIndex].amount = newAmount
    ship.cargo[itemIndex].price = price

proc getItemWeight*(item: InventoryData | BaseCargo): Positive {.raises: [
    KeyError], tags: [], contractual.} =
  ## Get the weight of the selected item
  ##
  ## * item - the item which weight will be get
  ##
  ## Returns the weight of the item
  if item.craftBonus != lighter and item.craftMalus != heavier:
    return itemsList[item.protoIndex].weight
  var weight: Natural = 0
  if item.craftBonus == lighter:
    weight = (itemsList[item.protoIndex].weight.float * 0.8).Natural
    if weight == 0:
      weight = 1
  if item.craftMalus == heavier:
    weight = (itemsList[item.protoIndex].weight.float * 1.2).Natural
  return weight

proc freeCargo*(amount: int; ship: ShipRecord = playerShip): int {.raises: [
    KeyError], tags: [], contractual.} =
  ## Get the amount of free space in the selected ship's cargo
  ##
  ## * amount - the amount of space which will be taken or add from the current cargo
  ## * ship   - the ship in which the free space will be check
  ##
  ## Returns the amount of free space after adding or removing the amount
  ## parameter.
  result = 0
  for module in ship.modules:
    if module.mType == cargoRoom and module.durability > 0:
      result += modulesList[module.protoIndex].maxValue
  for item in ship.cargo:
    result -= (getItemWeight(item = item) * item.amount)
  result += amount

proc getItemAmount*(itemType: string): Natural {.raises: [KeyError],
    tags: [], contractual.} =
  ## Get the amount of items of the selected type in the player's ship's cargo
  ##
  ## * itemType - the type of items which amount will be get
  ##
  ## Returns the amount of items of the selected type in the players's ship's
  ## cargo.
  require:
    itemType.len > 0
  body:
    result = 0
    for item in playerShip.cargo:
      if itemsList[item.protoIndex].itemType == itemType:
        result += item.amount

proc getItemsAmount*(iType: string): ExtendedNatural {.raises: [KeyError],
    tags: [], contractual.} =
  ## Get the amount of selected consumable items in the player's ship's cargo
  ##
  ## * iType - the type of consumables to check, should be Drinks or Food
  ##
  ## Returns the amount of the selected consumable items in the player's ships'
  ## cargo. If the player's ship's crew members don't need the selected type of
  ## item, return -1.
  require:
    iType.len > 0
  body:
    if iType == "Drinks":
      for member in playerShip.crew:
        let faction: FactionData = factionsList[member.faction]
        if faction.drinksTypes.len == 0:
          result = -1
        else:
          result = 0
          for drinkType in faction.drinksTypes:
            result += getItemAmount(itemType = drinkType)
          if result < gameSettings.lowDrinks:
            break
    else:
      for member in playerShip.crew:
        let faction: FactionData = factionsList[member.faction]
        if faction.foodTypes.len == 0:
          result = -1
        else:
          result = 0
          for foodType in faction.foodTypes:
            result += getItemAmount(itemType = foodType)
          if result < gameSettings.lowFood:
            break
