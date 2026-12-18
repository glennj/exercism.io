-- Define the three calculator functions below and export them
-- in the module table returned at the bottom of this file.

-- 1. calculate (takes operand1, operand2, operation; returns numeric result or raises an exact error)
calculate = (operand1, operand2, operation) ->
  if type(operand1) != "number" or type(operand2) != "number"
    error "operands must be numbers", 0
    
  if operation == nil
    error "operation cannot be nil", 0

  switch operation 
    when "+" then operand1 + operand2
    when "-" then operand1 - operand2
    when "*" then operand1 * operand2
    when "/"
      if operand2 == 0
        error "division by zero", 0
      else
        operand1 / operand2
    else
      error "unsupported operation", 0

-- 2. safe_calculate (takes operand1, operand2, operation; returns result on success or nil, err on failure)
safe_calculate = (operand1, operand2, operation) ->
  ok, result = pcall calculate, operand1, operand2, operation
  if ok
    result
  else
    nil, result
  
-- 3. require_valid_result (takes operand1, operand2, operation; returns result or raises the error from safe_calculate)
require_valid_result = (operand1, operand2, operation) ->
  assert safe_calculate operand1, operand2, operation

{
  :calculate
  :safe_calculate
  :require_valid_result
}
