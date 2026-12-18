Money = require 'currency_value'

describe 'currency-value', ->
  describe '1. Create and show amounts', ->
    it 'stores the amount and the currency', ->
      price = Money 15, 'USD'
      assert.are.equal 15, price.amount
      assert.are.equal 'USD', price.currency

    it 'converts to a string', ->
      assert.are.equal '15 USD', tostring Money 15, 'USD'

    it 'converts a negative amount to a string', ->
      assert.are.equal '-3 EUR', tostring Money -3, 'EUR'

    it 'converts zero to a string', ->
      assert.are.equal '0 GBP', tostring Money 0, 'GBP'

    it 'converts inside string interpolation', ->
      assert.are.equal 'Total: 7 EUR', "Total: #{Money 7, 'EUR'}"

  describe '2. Compare amounts for equality', ->
    it 'is equal with the same amount and currency', ->
      assert.is_true Money(5, 'USD') == Money(5, 'USD')

    it 'is not equal with a different amount', ->
      assert.is_false Money(5, 'USD') == Money(6, 'USD')

    it 'is not equal with a different currency', ->
      assert.is_false Money(5, 'USD') == Money(5, 'EUR')

    it 'supports not equal', ->
      assert.is_true Money(5, 'USD') ~= Money(7, 'USD')
      assert.is_false Money(5, 'USD') ~= Money(5, 'USD')

    it 'is not equal to a plain number', ->
      assert.is_false Money(5, 'USD') == 5

  describe '3. Add, subtract, and negate', ->
    it 'adds amounts', ->
      total = Money(5, 'USD') + Money(3, 'USD')
      assert.are.equal '8 USD', tostring total

    it 'subtracts amounts', ->
      difference = Money(5, 'USD') - Money(8, 'USD')
      assert.are.equal '-3 USD', tostring difference

    it 'negates an amount', ->
      assert.are.equal '-5 USD', tostring -Money 5, 'USD'
      assert.are.equal '5 USD', tostring -Money -5, 'USD'

    it 'chains operations', ->
      total = Money(1, 'EUR') + Money(2, 'EUR') + Money(3, 'EUR') - Money(4, 'EUR')
      assert.are.equal '2 EUR', tostring total

    it 'returns a new value and leaves the operands unchanged', ->
      a = Money 5, 'USD'
      b = Money 3, 'USD'
      total = a + b
      assert.are_not.equal a, total
      assert.are.equal 5, a.amount
      assert.are.equal 3, b.amount

    it 'does not change the operand when negating', ->
      a = Money 5, 'USD'
      b = -a
      assert.are.equal 5, a.amount
      assert.are.equal -5, b.amount

    it 'cannot add different currencies', ->
      assert.has.errors (-> Money(5, 'USD') + Money(3, 'EUR')), 'currency mismatch'

    it 'cannot subtract different currencies', ->
      assert.has.errors (-> Money(5, 'USD') - Money(3, 'EUR')), 'currency mismatch'

  describe '4. Scale an amount', ->
    it 'multiplies by a number', ->
      assert.are.equal '15 USD', tostring Money(5, 'USD') * 3

    it 'multiplies by zero', ->
      assert.are.equal '0 EUR', tostring Money(5, 'EUR') * 0

    it 'multiplies by a negative number', ->
      assert.are.equal '-10 EUR', tostring Money(5, 'EUR') * -2

    it 'keeps the currency', ->
      assert.are.equal 'GBP', (Money(5, 'GBP') * 2).currency

    it 'returns a new value and leaves the original unchanged', ->
      original = Money 5, 'USD'
      doubled = original * 2
      assert.are.equal 5, original.amount
      assert.are.equal 10, doubled.amount

  describe '5. Order amounts', ->
    it 'supports less than', ->
      assert.is_true Money(5, 'USD') < Money(8, 'USD')
      assert.is_false Money(8, 'USD') < Money(5, 'USD')
      assert.is_false Money(5, 'USD') < Money(5, 'USD')

    it 'supports less than or equal', ->
      assert.is_true Money(5, 'USD') <= Money(8, 'USD')
      assert.is_true Money(8, 'USD') <= Money(8, 'USD')
      assert.is_false Money(9, 'USD') <= Money(8, 'USD')

    it 'supports greater than', ->
      assert.is_true Money(8, 'USD') > Money(5, 'USD')
      assert.is_false Money(5, 'USD') > Money(5, 'USD')

    it 'supports greater than or equal', ->
      assert.is_true Money(8, 'USD') >= Money(8, 'USD')
      assert.is_false Money(5, 'USD') >= Money(8, 'USD')

    it 'cannot order different currencies', ->
      assert.has.errors (-> Money(5, 'USD') < Money(8, 'EUR')), 'currency mismatch'
      assert.has.errors (-> Money(5, 'USD') <= Money(8, 'EUR')), 'currency mismatch'
      assert.has.errors (-> Money(5, 'USD') > Money(8, 'EUR')), 'currency mismatch'
      assert.has.errors (-> Money(5, 'USD') >= Money(8, 'EUR')), 'currency mismatch'

    it 'sorts a list', ->
      prices = {Money(30, 'USD'), Money(10, 'USD'), Money(20, 'USD')}
      table.sort prices
      assert.are.same {10, 20, 30}, [price.amount for price in *prices]

  describe '6. Convert to another currency', ->
    it 'is callable', ->
      dollars = Money 10, 'USD'
      assert.are.equal '9 EUR', tostring dollars 0.9, 'EUR'

    it 'multiplies by a whole number rate', ->
      assert.are.equal '30 CAD', tostring Money(10, 'USD') 3, 'CAD'

    it 'rounds down below one half', ->
      assert.are.equal '2 GBP', tostring Money(10, 'USD') 0.24, 'GBP'

    it 'rounds halves up', ->
      assert.are.equal '3 GBP', tostring Money(10, 'USD') 0.25, 'GBP'

    it 'rounds up above one half', ->
      assert.are.equal '3 GBP', tostring Money(10, 'USD') 0.26, 'GBP'

    it 'gives a whole number', ->
      converted = Money(10, 'USD') 0.9, 'EUR'
      assert.are.equal 'integer', math.type converted.amount

    it 'returns a new value and leaves the original unchanged', ->
      dollars = Money 10, 'USD'
      euros = dollars 2, 'EUR'
      assert.are.equal 10, dollars.amount
      assert.are.equal 'USD', dollars.currency
      assert.are.equal 20, euros.amount
      assert.are.equal 'EUR', euros.currency
