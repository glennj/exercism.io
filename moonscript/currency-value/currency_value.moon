-- Task 1: Create and show amounts
class Money
  new: (@amount, @currency) =>

  -- Show the value as "<amount> <currency>".
  __tostring: => "#{@amount} #{@currency}"

  validate_currency: (other) =>
    error "currency mismatch" unless @currency == other.currency
    
  -- Task 2: Compare amounts for equality
  __eq: (other) =>
    @validate_currency
    @amount == other.amount and @currency == other.currency

  -- Task 3: Add, subtract, and negate
  __add: (other) =>
    @validate_currency other
    @@ (@amount + other.amount), @currency
    
  __sub: (other) =>
    @validate_currency other
    @@ (@amount - other.amount), @currency

  __unm: => @@ (-@amount), @currency

  -- Task 4: Scale an amount
  __mul: (factor) =>
    error "need a number to factor a #{@@.__name}" unless type(factor) == "number"
    @@ (@amount * factor), @currency

  -- Task 5: Order amounts
  __lt: (other) =>
    @validate_currency other
    @amount < other.amount
    
  __le: (other) => @ < other or @ == other

  -- Task 6: Convert to another currency
  __call: (exchange_rate, to_currency) =>
    @@ math.floor(0.5 + @amount * exchange_rate), to_currency

Money
