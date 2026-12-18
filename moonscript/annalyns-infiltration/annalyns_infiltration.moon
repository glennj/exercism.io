-- Define the five Annalyn's Infiltration functions below and export them
-- in the module table returned at the bottom of this file.

-- 1. can_fast_attack (takes knight_is_awake)
can_fast_attack = (knight_is_awake) -> not knight_is_awake

-- 2. can_spy (takes knight_is_awake, archer_is_awake, prisoner_is_awake)
can_spy = (knight_is_awake, archer_is_awake, prisoner_is_awake) ->
  knight_is_awake or archer_is_awake or prisoner_is_awake

-- 3. can_signal_prisoner (takes archer_is_awake, prisoner_is_awake)
can_signal_prisoner = (archer_is_awake, prisoner_is_awake) ->
  prisoner_is_awake and not archer_is_awake

-- 4. can_free_prisoner (takes knight_is_awake, archer_is_awake, prisoner_is_awake, pet_dog_is_present)
can_free_prisoner = ( knight_is_awake,
                      archer_is_awake,
                      prisoner_is_awake,
                      pet_dog_is_present ) ->
  (not archer_is_awake) and (
    pet_dog_is_present or (prisoner_is_awake and not knight_is_awake)
  )

-- 5. mission_codename (takes codename)
mission_codename = (codename) -> codename or "Operation Dawn"

{
  :can_fast_attack
  :can_spy
  :can_signal_prisoner
  :can_free_prisoner
  :mission_codename
}
