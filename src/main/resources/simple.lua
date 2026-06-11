-- ============================================================================
-- 1. Comments
-- ============================================================================
-- Standard single-line comment
--[[ Standard multi-line comment ]]
--[=[ 
    Multi-line comment with depth 1. 
    Can contain nested [[ brackets ]] safely.
]=]
--[===[ Multi-line comment with depth 3 ]===]

-- ============================================================================
-- 2. Variable Declarations and Attributes (Lua 5.4+)
-- ============================================================================
local a, b, c = 1, 2, 3
local d <const> = 42
local e <close> = setmetatable({}, { __close = function() end })
global_var = "I am global"

-- ============================================================================
-- 3. Literals & Tokens
-- ============================================================================
local b_true, b_false, v_nil = true, false, nil

-- Numbers (Integers, Floats, Scientific, Hex, Hex-Floats)
local n_int = 12345
local n_float = 3.14159265
local n_float_bare = .5
local n_sci = 1.2e-5
local n_sci_caps = 3E+10
local n_hex = 0xdeadBEEF
local n_hex_float = 0x1.921fb54442d18p+1  -- Lua 5.2+ hex float
local n_hex_p = 0XabcP-3

-- Strings (Short, Long, Escapes, Unicode)
local s_single = 'Single quotes with \' escape'
local s_double = "Double quotes\nwith\twhitespace\x41\u{1F600}" -- 5.3+ Unicode
local s_gap = "String with \z
               ignored whitespace gap"
local s_long1 = [[Long string literal]]
local s_long2 = [==[
    Long string literal starting with a newline (which is ignored).
]==]

-- ============================================================================
-- 4. Table Constructors
-- ============================================================================
local t_empty = {}
local t_array = { 1, 2, 3, "four", }               -- Trailing comma allowed
local t_record = { x = 10, y = 20; z = 30; }       -- Semicolons and commas mixed
local t_mixed = {
    100, 200;                                      -- Array part
    ["complex key!"] = "value",                    -- Expression key
    [1 + 2] = 3,
    nested = { a = 1, [0] = 0, [{}] = false }      -- Table as a key
}

-- ============================================================================
-- 5. Operators and Expressions
-- ============================================================================
-- Arithmetic (Precedence test)
local op_arith = 1 + 2 - 3 * 4 / 5 ^ 6 % 7 // 8    -- '//' is 5.3+ floor division

-- Relational & Logical (Short-circuiting test)
local op_rel = (1 < 2) and (3 > 4) or (5 <= 6) and (7 >= 8) or (9 == 10) or (11 ~= 12)
local op_logic = not true and false or v_nil

-- Bitwise (Lua 5.3+)
local op_bit = (0xFF & 0x0F) | 0x100 ~ 0x01 << 2 >> 1
local op_unary_bit = ~0x00

-- String Concatenation & Length Unary
local op_concat = "foo" .. ' ' .. s_single .. s_double
local op_len = #t_array + -n_int

-- ============================================================================
-- 6. Control Structures
-- ============================================================================
do
    local scoped = true
    ;;; -- Multiple empty statements (edge case testing)
end

if op_rel then
    a = a + 1
elseif op_logic then
    b = b - 1
else
    c = c * 2
end

while a < 10 do
    a = a + 1
    if a == 5 then break end
end

repeat
    b = b + 1
until b >= 10

-- Numeric For
for i = 1, 10, 2 do
    c = c + i
end

-- Generic For
for k, v in pairs(t_mixed) do
    _ = k
end

-- Labels and Goto (Lua 5.2+)
local counter = 0
::my_label::
counter = counter + 1
if counter < 3 then
    goto my_label
end

-- ============================================================================
-- 7. Functions & Scope
-- ============================================================================
-- Local function
local function local_func(arg1, arg2)
    return arg1 + arg2
end

-- Global function with varargs
function global_func(...)
    local args = {...}
    return args[1], #args; -- Semicolon is a valid optional statement terminator
end

-- Method definition and 'self'
local obj = { value = 10 }
function obj.nested_namespace() end
function obj:method(x, y)
    return self.value + x + y
end

-- Anonymous functions & closures
local anon_func = function(x) return function(y) return x * y end end

-- ============================================================================
-- 8. Syntactic Sugar & Parser Edge Cases
-- ============================================================================
-- Standard calls
local_func(1, 2)
obj:method(3, 4)

-- Call syntactic sugar (omitting parentheses for single string or table args)
print "Hello, World"
print [[Multiline
string argument]]
type {}
local_func { a = 1, b = 2 }

-- Multiple assignments & chain swaps
local x1, x2, x3 = 1, 2
x1, x2 = x2, x1

-- Deeply nested member expressions
t_mixed.nested["a"] = obj:method(1, 2) + local_func(3, 4)
local tricky = t_mixed[ t_mixed[1 + 2] ]

-- The "Ambiguous Parenthesis" Edge Case
-- Without the semicolon on the previous line, the parser would attempt to 
-- parse `y(local_func)` as a function call, causing a syntax error.
local x = 1
local y = 2
x = y;
(local_func)(x, y)

-- Chained function calls returning functions
anon_func(2)(3)

return 0, "Success", {}