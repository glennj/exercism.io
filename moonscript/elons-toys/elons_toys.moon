class RemoteControlCar
  -- Task 5: add the cars_built class property.
  @cars_built = 0
  pins = {}

  -- Task 6: add private storage for the PINs.

  -- Task 1: take the car's name and set up its fields.
  -- Task 4: also take an optional table of settings.
  -- Task 5: give the car a serial number.
  -- new: (@name, {:speed, :drain} = {}) =>
  new: (@name, {:speed, :drain} = {}) =>
    @battery = 100
    @distance = 0
    @speed = speed or 20
    @drain = drain or 1
    @@cars_built += 1
    @serial = @@cars_built

  -- Task 2: Drive the car
  drive: =>
    if @battery >= @drain
      @distance += @speed
      @battery -= @drain

  -- Task 3: Read the displays
  display_distance: =>
    "Driven #{@distance} metres"

  display_battery: =>
    if @battery > 0
      "Battery at #{@battery}%"
    else
      "Battery empty"

  -- Task 5: Count the cars
  is_newest: =>
    @serial == @@cars_built

  -- Task 6: Protect the car with a PIN
  set_pin: (pin) =>
    pins[@] = pin

  unlock: (guess) =>
    not not (pins[@] and pins[@] == guess)

  -- Task 7: Hand out a remote button
  button: => @\drive
