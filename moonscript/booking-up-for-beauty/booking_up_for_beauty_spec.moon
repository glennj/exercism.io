BookingUpForBeauty = require 'booking_up_for_beauty'

describe 'booking-up-for-beauty', ->
  describe '1. Parse the appointment date', ->
    it 'parses a date and time', ->
      assert.are.equal 1564062300, BookingUpForBeauty.schedule '2019-07-25 13:45:00'

    it 'parses the start of the epoch', ->
      assert.are.equal 0, BookingUpForBeauty.schedule '1970-01-01 00:00:00'

    it 'parses a leap day', ->
      assert.are.equal 951868799, BookingUpForBeauty.schedule '2000-02-29 23:59:59'

    it 'parses numbers with leading zeros', ->
      assert.are.equal 1735632309, BookingUpForBeauty.schedule '2024-12-31 08:05:09'

  describe '2. Check if an appointment has passed', ->
    it 'has passed one second ago', ->
      assert.is_true BookingUpForBeauty.has_passed 1564062300, 1564062301

    it 'has passed long ago', ->
      assert.is_true BookingUpForBeauty.has_passed 0, 1564062300

    it 'has not passed when it is in the future', ->
      assert.is_false BookingUpForBeauty.has_passed 1564062301, 1564062300

    it 'has not passed when it is right now', ->
      assert.is_false BookingUpForBeauty.has_passed 1564062300, 1564062300

  describe '3. Check if an appointment is in the afternoon', ->
    it 'is not in the afternoon at midnight', ->
      assert.is_false BookingUpForBeauty.is_afternoon 1564012800

    it 'is not in the afternoon just before noon', ->
      assert.is_false BookingUpForBeauty.is_afternoon 1564055999

    it 'is in the afternoon at noon', ->
      assert.is_true BookingUpForBeauty.is_afternoon 1564056000

    it 'is in the afternoon at 13:45', ->
      assert.is_true BookingUpForBeauty.is_afternoon 1564062300

    it 'is in the afternoon just before 18:00', ->
      assert.is_true BookingUpForBeauty.is_afternoon 1564077599

    it 'is not in the afternoon at 18:00', ->
      assert.is_false BookingUpForBeauty.is_afternoon 1564077600

  describe '4. Describe the time and date of the appointment', ->
    it 'describes an appointment', ->
      assert.are.equal 'You have an appointment on Thursday, July 25, 2019 at 13:45.',
        BookingUpForBeauty.describe 1564062300

    it 'pads the day and the hour', ->
      assert.are.equal 'You have an appointment on Sunday, March 03, 2024 at 08:05.',
        BookingUpForBeauty.describe 1709453100

    it 'describes the start of the epoch', ->
      assert.are.equal 'You have an appointment on Thursday, January 01, 1970 at 00:00.',
        BookingUpForBeauty.describe 0

  describe '5. Return the anniversary date', ->
    it 'returns the anniversary in 2019', ->
      assert.are.equal 1568505600, BookingUpForBeauty.anniversary 2019

    it 'returns the anniversary in a leap year', ->
      assert.are.equal 1726358400, BookingUpForBeauty.anniversary 2024

  describe "6. Confirm in the client's time zone", ->
    it 'confirms in New York in the summer', ->
      assert.are.equal 'Your appointment is on Thursday, July 25, 2019 at 09:45 EDT.',
        BookingUpForBeauty.confirmation 1564062300, 'America/New_York'

    it 'confirms in New York in the winter', ->
      assert.are.equal 'Your appointment is on Wednesday, December 25, 2019 at 10:30 EST.',
        BookingUpForBeauty.confirmation 1577287800, 'America/New_York'

    it 'confirms in Zurich', ->
      assert.are.equal 'Your appointment is on Thursday, July 25, 2019 at 15:45 CEST.',
        BookingUpForBeauty.confirmation 1564062300, 'Europe/Zurich'

    it 'confirms in a zone that is not on the hour', ->
      assert.are.equal 'Your appointment is on Thursday, July 25, 2019 at 19:15 IST.',
        BookingUpForBeauty.confirmation 1564062300, 'Asia/Kolkata'

    it 'confirms in UTC', ->
      assert.are.equal 'Your appointment is on Thursday, July 25, 2019 at 13:45 UTC.',
        BookingUpForBeauty.confirmation 1564062300, 'UTC'

    it 'confirms on the next day', ->
      assert.are.equal 'Your appointment is on Friday, July 26, 2019 at 08:30 JST.',
        BookingUpForBeauty.confirmation 1564097400, 'Asia/Tokyo'

  describe '7. Reschedule by days', ->
    it 'moves by one day in UTC', ->
      assert.are.equal 1564148700, BookingUpForBeauty.reschedule 1564062300, 'UTC', 1

    it 'moves by no days', ->
      assert.are.equal 1564062300, BookingUpForBeauty.reschedule 1564062300, 'UTC', 0

    it 'moves to an earlier day', ->
      assert.are.equal 1563975900, BookingUpForBeauty.reschedule 1564062300, 'UTC', -1

    it 'moves by a week in a zone without daylight saving time', ->
      assert.are.equal 1564667100, BookingUpForBeauty.reschedule 1564062300, 'Asia/Tokyo', 7

    it 'moves into the next year', ->
      assert.are.equal 1578124800, BookingUpForBeauty.reschedule 1577692800, 'Europe/Zurich', 5

    it 'keeps the clock time when the clocks go forward', ->
      assert.are.equal 1710165600, BookingUpForBeauty.reschedule 1709996400, 'America/New_York', 2

    it 'keeps the clock time when the clocks go back', ->
      assert.are.equal 1730732400, BookingUpForBeauty.reschedule 1730556000, 'America/New_York', 2

    it 'keeps the clock time when moving back over a change', ->
      assert.are.equal 1709996400, BookingUpForBeauty.reschedule 1710165600, 'America/New_York', -2
