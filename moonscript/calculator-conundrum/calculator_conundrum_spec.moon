calculator = require 'calculator_conundrum'

describe 'calculator-conundrum', ->
  describe '1. Calculate with validation', ->
    it 'adds two numbers', ->
      assert.are.equal 19, calculator.calculate 16, 3, '+'

    it 'subtracts two numbers', ->
      assert.are.equal 13, calculator.calculate 16, 3, '-'

    it 'multiplies two numbers', ->
      assert.are.equal 48, calculator.calculate 16, 3, '*'

    it 'divides two numbers', ->
      assert.is.near 8.0, calculator.calculate(16, 2, '/'), 1e-6

    it 'divides zero by a non-zero number', ->
      assert.is.near 0.0, calculator.calculate(0, 5, '/'), 1e-6

    it 'raises an error when operand1 is not a number', ->
      assert.has.errors (-> calculator.calculate '16', 3, '+'), 'operands must be numbers'

    it 'raises an error when operand2 is not a number', ->
      assert.has.errors (-> calculator.calculate 16, '3', '+'), 'operands must be numbers'

    it 'raises an error when an operand is nil', ->
      assert.has.errors (-> calculator.calculate nil, 3, '+'), 'operands must be numbers'

    it 'raises an error when operation is nil', ->
      assert.has.errors (-> calculator.calculate 16, 3, nil), 'operation cannot be nil'

    it 'validates operand types before checking operation', ->
      assert.has.errors (-> calculator.calculate '16', 3, nil), 'operands must be numbers'

    it 'raises an error for an unsupported operation', ->
      assert.has.errors (-> calculator.calculate 16, 3, '**'), 'unsupported operation'

    it 'raises an error when operation is an empty string', ->
      assert.has.errors (-> calculator.calculate 16, 3, ''), 'unsupported operation'

    it 'raises an error when dividing by zero', ->
      assert.has.errors (-> calculator.calculate 16, 0, '/'), 'division by zero'

  describe '2. Recover from failures with pcall', ->
    it 'returns the numeric result on success', ->
      result, err = calculator.safe_calculate 10, 2, '/'
      assert.is.near 5.0, result, 1e-6
      assert.is_nil err

    it 'returns nil and an error message on division by zero', ->
      result, err = calculator.safe_calculate 10, 0, '/'
      assert.is_nil result
      assert.are.equal 'division by zero', err

    it 'returns nil and an error message for an unsupported operation', ->
      result, err = calculator.safe_calculate 10, 2, '%'
      assert.is_nil result
      assert.are.equal 'unsupported operation', err

    it 'returns nil and an error message when operation is nil', ->
      result, err = calculator.safe_calculate 10, 2, nil
      assert.is_nil result
      assert.are.equal 'operation cannot be nil', err

    it 'returns nil and an error message when an operand is not a number', ->
      result, err = calculator.safe_calculate '10', 2, '+'
      assert.is_nil result
      assert.are.equal 'operands must be numbers', err

  describe '3. Unwrap safe results with assert', ->
    it 'returns the numeric result when safe_calculate succeeds', ->
      assert.are.equal 42, calculator.require_valid_result 6, 7, '*'

    it 'raises the division by zero error when safe_calculate fails', ->
      assert.has.errors (-> calculator.require_valid_result 10, 0, '/'), 'division by zero'

    it 'raises the unsupported operation error when safe_calculate fails', ->
      assert.has.errors (-> calculator.require_valid_result 10, 2, '^'), 'unsupported operation'

    it 'raises the operands must be numbers error when safe_calculate fails', ->
      assert.has.errors (-> calculator.require_valid_result '10', 2, '+'), 'operands must be numbers'

    it 'raises the operation cannot be nil error when safe_calculate fails', ->
      assert.has.errors (-> calculator.require_valid_result 10, 2, nil), 'operation cannot be nil'
