# Copyright 2023-2026 Bartek thindil Jasicki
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

## Provides code related to trading with NPC, in bases and ships like buying or
## selling items.

import std/[math, strutils, tables]
import contracts, nimalyzer
import bases, basescargo, basestypes, crewinventory, game, game2, items, maps,
  messages, ships, shipscargo, shipscrew, types, utils

proc generateTraderCargo*(protoIndex: Positive) {.raises: [
    KeyError], tags: [], contractual.} =
  ## Generate the list of items for trade.
  ##
  ## * protoIndex - the index of the ship's prototype from which the cargo will
  ##                be generated
  require:
    protoShipsList.hasKey(key = protoIndex)
  body:
    var traderShip: ShipRecord = createShip(protoIndex = protoIndex, name = "",
          x = playerShip.skyX, y = playerShip.skyY, speed = fullStop)
    traderCargo = @[]
    for item in traderShip.cargo:
      traderCargo.add(y = initBaseCargo(protoIndex = item.protoIndex,
          amount = item.amount, durability = defaultItemDurability,
          price = itemsList[item.protoIndex].price, quality = getQuality(),
          craftBonus = none, craftMalus = none))
    var cargoAmount: Natural = if traderShip.crew.len < 5: getRandom(min = 1, max = 3)
        elif traderShip.crew.len < 10: getRandom(min = 1, max = 5)
        else: getRandom(min = 1, max = 10)
    while cargoAmount > 0:
      var
        itemAmount: Positive = if traderShip.crew.len < 5: getRandom(min = 1, max = 100)
          elif traderShip.crew.len < 10: getRandom(min = 1, max = 500)
          else: getRandom(min = 1, max = 1000)
        itemIndex: Natural = getRandom(min = 1, max = itemsList.len)
        newItemIndex: Natural = 0
      for i in 1..itemsList.len:
        itemIndex.dec
        if itemIndex == 0:
          newItemIndex = i
          break
      let
        quality: ObjectQuality = getQuality()
        cargoItemIndex: ExtendedNatural = findItem(inventory = traderShip.cargo,
          protoIndex = newItemIndex, itemQuality = quality, craftBonus = none,
          craftMalus = none)
      if cargoItemIndex > -1:
        {.ruleOff: "assignments".}
        traderCargo[cargoItemIndex].amount = traderCargo[cargoItemIndex].amount + itemAmount
        traderShip.cargo[cargoItemIndex].amount = traderShip.cargo[cargoItemIndex].amount + itemAmount
        {.ruleOn: "assignments".}
      else:
        if freeCargo(amount = 0 - (itemsList[newItemIndex].weight *
            itemAmount)) > -1:
          traderCargo.add(y = initBaseCargo(protoIndex = newItemIndex,
            amount = itemAmount, durability = defaultItemDurability,
            price = itemsList[ newItemIndex].price, quality = quality))
          traderShip.cargo.add(y = initInventoryData(protoIndex = newItemIndex,
              amount = itemAmount, durability = defaultItemDurability, name = "",
              price = 0, quality = quality))
        else:
          cargoAmount = 1
      cargoAmount.dec

type
  GainAmount = range[-100_000..100_000]

proc sellItems*(itemIndex: Natural; amount: string) {.raises: [
    NoTraderError, NoFreeCargoError, NoMoneyInBaseError, KeyError, ValueError,
    IOError, Exception], tags: [WriteIOEffect, RootEffect], contractual.} =
  ## Sell the selected item from the player's ship cargo to the trader
  ##
  ## * itemIndex - the index of the item in the player's ship cargo
  ## * amount    - the amount of the item to sell
  require:
    itemIndex < playerShip.cargo.len
  body:
    let traderIndex: ExtendedNatural = findMember(order = talk)
    if traderIndex == -1:
      raise newException(exceptn = NoTraderError, message = "")
    let
      baseIndex: ExtendedBasesRange = skyMap[playerShip.skyX][playerShip.skyY].baseIndex
      protoIndex: Natural = playerShip.cargo[itemIndex].protoIndex
      playerItem: InventoryData = playerShip.cargo[itemIndex]
    var baseItemIndex: ExtendedNatural = -1
    if baseIndex > 0:
      baseItemIndex = findBaseCargo(protoIndex = protoIndex,
          quality = playerItem.quality, craftBonus = playerItem.craftBonus,
          craftMalus = playerItem.craftMalus)
    else:
      for index, item in traderCargo:
        if item.protoIndex == protoIndex:
          baseItemIndex = index
          break
    var price: Natural = 0
    if baseItemIndex == -1:
      price = getPrice(baseType = skyBases[baseIndex].baseType,
          itemIndex = protoIndex, quality = normal)
    else:
      price = if baseIndex > 0:
          skyBases[baseIndex].cargo[baseItemIndex].price
        else:
          traderCargo[baseItemIndex].price
    let eventIndex: ExtendedNatural = skyMap[playerShip.skyX][playerShip.skyY].eventIndex
    if eventIndex > -1 and eventsList[eventIndex].eType == doublePrice and
        eventsList[eventIndex].itemIndex == protoIndex:
      price *= 2
    let sellAmount: Positive = amount.parseInt
    var profit: Natural = price * sellAmount
    if playerShip.cargo[itemIndex].durability < getItemMaxDurability(item = playerShip.cargo[itemIndex]):
      profit = (profit.float * (playerItem.durability.float / 100.0)).int
    countPrice(price = profit, traderIndex = traderIndex, reduce = false)
    for index, member in playerShip.crew:
      if member.payment[2] == 0:
        continue
      if profit < 1:
        updateMorale(ship = playerShip, memberIndex = index, value = getRandom(
            min = -25, max = -5))
        addMessage(message = member.name &
            " is sad because doesn't get own part of profit.",
            mType = tradeMessage, color = red)
        profit = 0
        continue
      profit -= (profit.float * (member.payment[2].float / 100.0)).int
      if profit < 1:
        if profit < 0:
          updateMorale(ship = playerShip, memberIndex = index,
              value = getRandom(min = -12, max = -2))
          addMessage(message = member.name &
              " is sad because doesn't get own part of profit.",
              mType = tradeMessage, color = red)
        profit = 0
    if freeCargo(amount = itemsList[protoIndex].weight * sellAmount) - profit < 0:
      raise newException(exceptn = NoFreeCargoError, message = "")
    let itemName: ObjectName = itemsList[protoIndex].name
    if baseIndex > 0:
      if profit > skyBases[baseIndex].cargo[0].amount:
        raise newException(exceptn = NoMoneyInBaseError, message = itemName)
      updateBaseCargo(protoIndex = protoIndex, amount = sellAmount,
        durability = playerItem.durability, quality = playerItem.quality,
        craftBonus = playerItem.craftBonus, craftMalus = playerItem.craftMalus)
    else:
      if profit > traderCargo[0].amount:
        raise newException(exceptn = NoMoneyInBaseError, message = itemName)
      var cargoAdded: bool = false
      for item in traderCargo.mitems:
        if item.protoIndex == protoIndex and item.durability ==
            playerItem.durability and item.quality == playerItem.quality and
            item.craftBonus == playerItem.craftBonus and
            item.craftMalus == playerItem.craftMalus:
          {.ruleOff: "assignments".}
          item.amount = item.amount + sellAmount
          {.ruleOn: "assignments".}
          cargoAdded = true
          break
      if not cargoAdded:
        traderCargo.add(y = initBaseCargo(protoIndex = protoIndex,
          amount = sellAmount,
          durability = playerItem.durability,
          price = itemsList[protoIndex].price,
          quality = playerItem.quality,
          craftBonus = playerItem.craftBonus,
          craftMalus = playerItem.craftMalus))
    updateCargo(ship = playerShip, cargoIndex = itemIndex, amount = -sellAmount,
        price = playerItem.price, quality = playerItem.quality,
        craftBonus = playerItem.craftBonus, craftMalus = playerItem.craftMalus)
    updateMoney(memberIndex = -1, amount = profit, quality = normal)
    if baseIndex > 0:
      updateBaseCargo(protoIndex = moneyIndex, amount = -profit, quality = normal,
        craftBonus = none, craftMalus = none)
      gainRep(baseIndex = baseIndex, points = 1)
      if itemsList[protoIndex].reputation > skyBases[
          baseIndex].reputation.level:
        gainRep(baseIndex = baseIndex, points = 1)
    else:
      {.ruleOff: "assignments".}
      traderCargo[0].amount = traderCargo[0].amount - profit
      {.ruleOn: "assignments".}
    gainExp(amount = 1, skillNumber = talkingSkill, crewIndex = traderIndex)
    let gain: GainAmount = profit - (sellAmount * price)
    addMessage(message = "You sold " & $sellAmount & " " & itemName & " for " &
        $profit & " " & moneyName & "." & (if gain == 0: "" else: " You " & (
        if gain > 0: "gain " else: "lost ") & $(gain.abs) & " " & moneyName &
        " compared to the base price."), mType = tradeMessage)
    if baseIndex > 0 and eventIndex > -1:
      {.ruleOff: "assignments".}
      eventsList[eventIndex].time = eventsList[eventIndex].time + 5
      {.ruleOn: "assignments".}
    updateGame(minutes = 5)

proc buyItems*(baseItemIndex: Natural; amount: string) {.raises: [
    NoTraderError, NoFreeCargoError, NoMoneyError, NotEnoughMoneyError,
    KeyError, ValueError, IOError, Exception], tags: [WriteIOEffect,
    RootEffect], contractual.} =
  ## Buy the selected item from the trader
  ##
  ## * baseItemIndex - the index of the item to buy in the trader's cargo
  ## * amount        - the amount of the item to buy
  let traderIndex: ExtendedNatural = findMember(order = talk)
  if traderIndex == -1:
    raise newException(exceptn = NoTraderError, message = "")
  let
    baseIndex: ExtendedBasesRange = skyMap[playerShip.skyX][playerShip.skyY].baseIndex
    eventIndex: ExtendedNatural = skyMap[playerShip.skyX][playerShip.skyY].eventIndex
  var
    itemIndex, price: Natural = 0
    itemName: ObjectName = ""
  if baseIndex > 0:
    itemIndex = skyBases[baseIndex].cargo[baseItemIndex].protoIndex
    itemName = itemsList[itemIndex].name
    price = skyBases[baseIndex].cargo[baseItemIndex].price
    if eventIndex > -1 and eventsList[eventIndex].eType == doublePrice and
        eventsList[eventIndex].itemIndex == itemIndex:
      price *= 2
  else:
    itemIndex = traderCargo[baseItemIndex].protoIndex
    itemName = itemsList[itemIndex].name
    price = traderCargo[baseItemIndex].price
  let buyAmount: Positive = amount.parseInt
  var cost: Natural = buyAmount * price
  countPrice(price = cost, traderIndex = traderIndex)
  if freeCargo(amount = cost - (itemsList[itemIndex].weight * buyAmount)) < 0:
    raise newException(exceptn = NoFreeCargoError, message = "")
  let moneyAmount: Natural = moneyAmount(inventory = playerShip.cargo)
  if moneyAmount == 0:
    raise newException(exceptn = NoMoneyError, message = itemName)
  if cost > moneyAmount:
    raise newException(exceptn = NotEnoughMoneyError, message = itemName)
  updateMoney(memberIndex = -1, amount = -cost, quality = any)
  if baseIndex > 0:
    updateBaseCargo(protoIndex = moneyIndex, amount = cost, quality = normal,
      craftBonus = none, craftMalus = none)
  else:
    {.ruleOff: "assignments".}
    traderCargo[0].amount = traderCargo[0].amount + cost
    {.ruleOn: "assignments".}
  if baseIndex > 0:
    let item: BaseCargo = skyBases[baseIndex].cargo[baseItemIndex]
    updateCargo(ship = playerShip, protoIndex = itemIndex, amount = buyAmount,
        durability = item.durability, price = price, quality = item.quality,
        craftBonus = item.craftBonus, craftMalus = item.craftMalus)
    updateBaseCargo(cargoIndex = baseItemIndex.cint, amount = -buyAmount,
        durability = item.durability, quality = item.quality,
        craftBonus = item.craftBonus, craftMalus = item.craftMalus)
    gainRep(baseIndex = baseIndex, points = 1)
  else:
    let item: BaseCargo = traderCargo[baseItemIndex]
    updateCargo(ship = playerShip, protoIndex = itemIndex, amount = buyAmount,
        durability = item.durability, price = price, quality = item.quality,
        craftBonus = item.craftBonus, craftMalus = item.craftMalus)
    {.ruleOff: "assignments".}
    traderCargo[baseItemIndex].amount = traderCargo[baseItemIndex].amount - buyAmount
    if traderCargo[baseItemIndex].amount == 0:
      traderCargo.delete(i = baseItemIndex)
    {.ruleOn: "assignments".}
  gainExp(amount = 1, skillNumber = talkingSkill, crewIndex = traderIndex)
  let gain: GainAmount = (buyAmount * price) - cost
  addMessage(message = "You bought " & $buyAmount & " " & itemName & " for " &
      $cost & " " & moneyName & "." & (if gain == 0: "" else: " You " & (
      if gain > 0: "gain " else: "lost ") & $(gain.abs) & " " & moneyName &
      " compared to the base price."), mType = tradeMessage)
  if baseIndex == 0 and eventIndex > -1:
    {.ruleOff: "assignments".}
    eventsList[eventIndex].time = eventsList[eventIndex].time + 5
    {.ruleOn: "assignments".}
  updateGame(minutes = 5)

type
  TradeData = tuple
    protoIndex, maxSellAmount, maxBuyAmount, price: int
    quality: ObjectQuality
    maxDurability: ItemsDurability
    weight: Natural

proc countBuyAmount(data: var TradeData; baseCargoIndex, baseIndex: int;
    baseType: string) {.raises: [KeyError], tags: [], contractual.} =
  ## Count the maximum amount of an item to buy from a trader or a base
  ##
  ## * data           - all information related to the trade transaction
  ## * baseCargoIndex - the index of the item in the base's cargo
  ## * baseIndex      - the index of the base on the map, 0 means a trader ship
  ## * baseType       - the type of the base
  ##
  ## Returns modified parameter data
  let moneyAmount: Natural = moneyAmount(inventory = playerShip.cargo)
  if baseCargoIndex > -1 and moneyAmount > 0 and ((baseIndex > -1 and
      isBuyable(baseType = baseType, itemIndex = data.protoIndex)) or
          baseIndex == 0):
    data.maxBuyAmount = (moneyAmount / data.price).int
    var maxPrice: Natural = data.maxBuyAmount * data.price
    if data.maxBuyAmount > 0:
      countPrice(price = maxPrice, traderIndex = findMember(order = talk))
      if maxPrice < data.maxBuyAmount * data.price:
        data.maxBuyAmount = (data.maxBuyAmount.float * ((data.maxBuyAmount.float *
            data.price.float) / maxPrice.float)).floor.int
      if baseIndex > 0 and data.maxBuyAmount > skyBases[baseIndex].cargo[
          baseCargoIndex].amount:
        data.maxBuyAmount = skyBases[baseIndex].cargo[baseCargoIndex].amount
      elif baseIndex == 0 and data.maxBuyAmount > traderCargo[
          baseCargoIndex].amount:
        data.maxBuyAmount = traderCargo[baseCargoIndex].amount
      maxPrice = data.maxBuyAmount * data.price
      countPrice(price = maxPrice, traderIndex = findMember(order = talk))
      {.ruleOff: "varDeclared".}
      var weight: int = freeCargo(amount = maxPrice - (itemsList[
          data.protoIndex].weight * data.maxBuyAmount))
      {.ruleOn: "varDeclared".}
      while weight < 0:
        data.maxBuyAmount = data.maxBuyAmount + (weight / itemsList[
            data.protoIndex].weight).int - 1
        if data.maxBuyAmount < 0:
          data.maxBuyAmount = 0
        if data.maxBuyAmount == 0:
          break
        maxPrice = data.maxBuyAmount * data.price
        countPrice(price = maxPrice, traderIndex = findMember(order = talk))
        weight = freeCargo(amount = maxPrice - (itemsList[
            data.protoIndex].weight * data.maxBuyAmount))

proc getTradeData*(iIndex: int): TradeData {.raises: [KeyError], tags: [],
    contractual.} =
  ## Get the data related to the item during trading
  ##
  ## * iIndex - the index of the item which data will be get. If positive, the
  ##            item is in the player's ship's cargo, negative in the trader's
  ##            cargo.
  ##
  ## Returns tuple with trade data: proto index of the item, max amount of item
  ## to sell, max amount item to buy, its price and quality
  result = (-1, 0, 0, 0, normal, defaultItemDurability, 0)
  var baseCargoIndex, cargoIndex: ExtendedNatural = -1
  if iIndex < 0:
    baseCargoIndex = iIndex.abs
  else:
    cargoIndex = iIndex
  if cargoIndex > playerShip.cargo.high:
    return
  let baseIndex: ExtendedBasesRange = skyMap[playerShip.skyX][playerShip.skyY].baseIndex
  if baseIndex == 0 and baseCargoIndex > traderCargo.high:
    return
  elif baseIndex > 0 and baseCargoIndex > skyBases[baseIndex].cargo.high:
    return
  if iIndex < 0:
    if baseIndex == 0:
      result.quality = getItemQuality(item = traderCargo[baseCargoIndex])
    else:
      result.quality = getItemQuality(item = skyBases[baseIndex].cargo[baseCargoIndex])
  else:
      result.quality = getItemQuality(item = playerShip.cargo[cargoIndex])
  if iIndex < 0:
    if baseIndex == 0:
      result.maxDurability = getItemMaxDurability(item = traderCargo[baseCargoIndex])
    else:
      result.maxDurability = getItemMaxDurability(item = skyBases[baseIndex].cargo[baseCargoIndex])
  else:
      result.maxDurability = getItemMaxDurability(item = playerShip.cargo[cargoIndex])
  if iIndex < 0:
    if baseIndex == 0:
      result.weight = getItemWeight(item = traderCargo[baseCargoIndex])
    else:
      result.weight = getItemWeight(item = skyBases[baseIndex].cargo[baseCargoIndex])
  else:
      result.weight = getItemWeight(item = playerShip.cargo[cargoIndex])
  {.ruleOff: "varDeclared".}
  var itemIndex: int = iIndex
  {.ruleOn: "varDeclared".}
  if cargoIndex > -1:
    result.protoIndex = playerShip.cargo[cargoIndex].protoIndex
  else:
    result.protoIndex = (if baseIndex == 0: traderCargo[
        baseCargoIndex].protoIndex else: skyBases[baseIndex].cargo[
        baseCargoIndex].protoIndex)
  let baseType: BaseType = (if baseIndex > 0: skyBases[baseIndex].baseType else: "0")
  if iIndex > -1:
    baseCargoIndex = findBaseCargo(protoIndex = result.protoIndex,
      durability = playerShip.cargo[cargoIndex].durability,
      quality = result.quality,
      craftBonus = playerShip.cargo[cargoIndex].craftBonus,
      craftMalus = playerShip.cargo[cargoIndex].craftMalus)
    if baseCargoIndex > -1:
      result.price = (if baseIndex > 0: skyBases[baseIndex].cargo[
          baseCargoIndex].price else: traderCargo[baseCargoIndex].price)
    else:
      result.price = getPrice(baseType = baseType, itemIndex = result.protoIndex, quality = result.quality)
  else:
    let item: BaseCargo = (if baseIndex > 0: skyBases[baseIndex].cargo[baseCargoIndex]
        else: traderCargo[baseCargoIndex])
    itemIndex = findItem(inventory = playerShip.cargo, protoIndex = result.protoIndex,
        durability = item.durability, itemQuality = result.quality,
        craftBonus = item.craftBonus, craftMalus = item.craftMalus)
    result.price = (if baseIndex > 0: skyBases[baseIndex].cargo[
        baseCargoIndex].price else: traderCargo[baseCargoIndex].price)
  if itemIndex > -1:
    result.maxSellAmount = playerShip.cargo[itemIndex].amount
    var maxPrice: Natural = result.maxSellAmount * result.price
    countPrice(price = maxPrice, traderIndex = findMember(order = talk),
        reduce = false)
    if baseIndex > 0 and maxPrice > skyBases[baseIndex].cargo[0].amount:
      result.maxSellAmount = (result.maxSellAmount.float * (skyBases[baseIndex].cargo[
          0].amount.float / maxPrice.float)).floor.int
    elif baseIndex == 0 and maxPrice > traderCargo[0].amount:
      result.maxSellAmount = (result.maxSellAmount.float * (traderCargo[0].amount.float /
          maxPrice.float)).floor.int
    maxPrice = result.maxSellAmount * result.price
    if maxPrice > 0:
      countPrice(price = maxPrice, traderIndex = findMember(order = talk),
          reduce = false)
    {.ruleOff: "varDeclared".}
    var weight: int = freeCargo(amount = (itemsList[result.protoIndex].weight * result.maxSellAmount) - maxPrice)
    {.ruleOn: "varDeclared".}
    while weight < 0:
      result.maxSellAmount = (result.maxSellAmount.float * ((maxPrice + weight).float /
          maxPrice.float)).floor.int
      if result.maxSellAmount < 1:
        break
      maxPrice = result.maxSellAmount * result.price
      countPrice(price = maxPrice, traderIndex = findMember(order = talk),
          reduce = false)
      weight = freeCargo(amount = (itemsList[result.protoIndex].weight * result.maxSellAmount) - maxPrice)
    if baseIndex > 0 and countFreeCargo(baseIndex = baseIndex) == 0 and baseCargoIndex == -1:
      result.maxSellAmount = 0
  countBuyAmount(data = result, baseCargoIndex = baseCargoIndex, baseIndex = baseIndex, baseType = baseType)
