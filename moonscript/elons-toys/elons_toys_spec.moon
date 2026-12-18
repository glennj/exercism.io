RemoteControlCar = require 'elons_toys'

contains = (value, target, seen = {}) ->
  return true if value == target
  return false if type(value) != 'table' or seen[value]
  seen[value] = true
  for _, v in pairs value
    return true if contains v, target, seen
  false

describe 'elons-toys', ->
  describe '1. Build a car', ->
    it 'stores the name', ->
      car = RemoteControlCar 'Zippy'
      assert.are.equal 'Zippy', car.name

    it 'starts with a full battery', ->
      car = RemoteControlCar 'Zippy'
      assert.are.equal 100, car.battery

    it 'starts with no distance driven', ->
      car = RemoteControlCar 'Zippy'
      assert.are.equal 0, car.distance

    it 'creates independent cars', ->
      first = RemoteControlCar 'First'
      second = RemoteControlCar 'Second'
      assert.are.equal 'First', first.name
      assert.are.equal 'Second', second.name

  describe '2. Drive the car', ->
    it 'moves 20 metres and uses 1 percent of the battery', ->
      car = RemoteControlCar 'Zippy'
      car\drive!
      assert.are.equal 20, car.distance
      assert.are.equal 99, car.battery

    it 'adds up repeated drives', ->
      car = RemoteControlCar 'Zippy'
      for _ = 1, 5
        car\drive!
      assert.are.equal 100, car.distance
      assert.are.equal 95, car.battery

    it 'does not affect other cars', ->
      first = RemoteControlCar 'First'
      second = RemoteControlCar 'Second'
      first\drive!
      assert.are.equal 0, second.distance
      assert.are.equal 100, second.battery

    it 'stops when the battery is empty', ->
      car = RemoteControlCar 'Zippy'
      for _ = 1, 105
        car\drive!
      assert.are.equal 2000, car.distance
      assert.are.equal 0, car.battery

  describe '3. Read the displays', ->
    it 'shows the distance of a new car', ->
      car = RemoteControlCar 'Zippy'
      assert.are.equal 'Driven 0 metres', car\display_distance!

    it 'shows the distance after driving', ->
      car = RemoteControlCar 'Zippy'
      car\drive!
      car\drive!
      assert.are.equal 'Driven 40 metres', car\display_distance!

    it 'shows the battery level', ->
      car = RemoteControlCar 'Zippy'
      car\drive!
      assert.are.equal 'Battery at 99%', car\display_battery!

    it 'says when the battery is empty', ->
      car = RemoteControlCar 'Zippy'
      for _ = 1, 100
        car\drive!
      assert.are.equal 'Battery empty', car\display_battery!

  describe '4. Customize a car', ->
    it 'uses the given speed and drain', ->
      car = RemoteControlCar 'Bolt', {speed: 50, drain: 4}
      car\drive!
      assert.are.equal 50, car.distance
      assert.are.equal 96, car.battery

    it 'defaults the speed and drain', ->
      car = RemoteControlCar 'Plain'
      assert.are.equal 20, car.speed
      assert.are.equal 1, car.drain

    it 'defaults the drain when only the speed is given', ->
      car = RemoteControlCar 'Swift', {speed: 35}
      assert.are.equal 35, car.speed
      assert.are.equal 1, car.drain

    it 'defaults the speed when only the drain is given', ->
      car = RemoteControlCar 'Thirsty', {drain: 10}
      assert.are.equal 20, car.speed
      assert.are.equal 10, car.drain

    it 'does not drive without enough battery for a whole drive', ->
      car = RemoteControlCar 'Thirsty', {drain: 30}
      for _ = 1, 4
        car\drive!
      assert.are.equal 60, car.distance
      assert.are.equal 10, car.battery

    it 'can use up exactly the last of the battery', ->
      car = RemoteControlCar 'Half', {drain: 50}
      car\drive!
      car\drive!
      assert.are.equal 40, car.distance
      assert.are.equal 0, car.battery

    it 'shows the charge left when it is too low to drive', ->
      car = RemoteControlCar 'Thirsty', {drain: 30}
      for _ = 1, 4
        car\drive!
      assert.are.equal 'Battery at 10%', car\display_battery!

  describe '5. Count the cars', ->
    it 'starts the count at zero', ->
      package.loaded.elons_toys = nil
      FreshCar = require 'elons_toys'
      assert.are.equal 0, FreshCar.cars_built

    it 'counts each car as it is built', ->
      before = RemoteControlCar.cars_built
      RemoteControlCar 'One'
      RemoteControlCar 'Two'
      assert.are.equal before + 2, RemoteControlCar.cars_built

    it 'numbers the cars in order', ->
      before = RemoteControlCar.cars_built
      first = RemoteControlCar 'First'
      second = RemoteControlCar 'Second'
      assert.are.equal before + 1, first.serial
      assert.are.equal before + 2, second.serial

    it 'knows which car is the newest', ->
      first = RemoteControlCar 'First'
      assert.is_true first\is_newest!
      second = RemoteControlCar 'Second'
      assert.is_false first\is_newest!
      assert.is_true second\is_newest!

  describe '6. Protect the car with a PIN', ->
    it 'unlocks with the right PIN', ->
      car = RemoteControlCar 'Zippy'
      car\set_pin '1234'
      assert.is_true car\unlock '1234'

    it 'stays locked with the wrong PIN', ->
      car = RemoteControlCar 'Zippy'
      car\set_pin '1234'
      assert.is_false car\unlock '0000'

    it 'stays locked when no PIN has been set', ->
      car = RemoteControlCar 'Zippy'
      assert.is_false car\unlock '1234'
      assert.is_false car\unlock nil

    it 'keeps a separate PIN for each car', ->
      first = RemoteControlCar 'First'
      second = RemoteControlCar 'Second'
      first\set_pin '1111'
      second\set_pin '2222'
      assert.is_true first\unlock '1111'
      assert.is_false first\unlock '2222'

    it 'does not store the PIN in the car or the class', ->
      car = RemoteControlCar 'Zippy'
      car\set_pin 'secret-pin'
      assert.is_true car\unlock 'secret-pin'
      assert.is_false contains car, 'secret-pin'
      assert.is_false contains RemoteControlCar, 'secret-pin'

  describe '7. Hand out a remote button', ->
    it 'returns a function', ->
      car = RemoteControlCar 'Zippy'
      assert.is_function car\button!

    it 'drives the car when pressed', ->
      car = RemoteControlCar 'Zippy'
      press = car\button!
      press!
      press!
      assert.are.equal 40, car.distance

    it 'drives only its own car', ->
      first = RemoteControlCar 'First'
      second = RemoteControlCar 'Second'
      press = second\button!
      press!
      assert.are.equal 0, first.distance
      assert.are.equal 20, second.distance
