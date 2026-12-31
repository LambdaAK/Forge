# The standard library

All of this is there without importing anything. Its source, with a comment on each function, is
[`prelude/prelude.forge`](../prelude/prelude.forge). The reference manual has an example of each.

## Input and output

- `print : String -> Unit` - print a string without a newline
- `println : a -> Unit` (for any `a` with a `Show` instance) - print `show x` followed by a newline
- `show : a -> String` (from the trait `Show`) - instances for `Int`, `Float`, `Bool`, `Char`, `String`, `Unit`, `Ordering`, lists, `Option`, `Result`, `Map`, `Set`, `Array` and tuples; write `deriving Show` after a type declaration to get one for your own type (`Eq` and `Ord` can be derived too: `deriving Show, Eq, Ord`)
- `eprint`, `eprintln` - the same on the standard error
- `read_line : Unit -> Option<String>`, `read_lines : Unit -> List<String>` - the standard input
- `read_file : String -> Option<String>`, `write_file`, `append_file : String -> String -> Bool`
- `run_command : String -> List<String> -> Int` - run a program with arguments (no shell); its exit status
- `args : Unit -> List<String>`, `exit : Int -> Unit`
- `get_env : String -> Option<String>` - an environment variable
- `list_dir : String -> Option<List<String>>` - the names in a folder, sorted
- `now : Unit -> Float` - seconds since 1970

## Conversions

- `int_to_str : Int -> String`
- `int_to_float : Int -> Float`
- `float_to_int : Float -> Int` (truncates toward zero)
- `float_to_str : Float -> String` (shortest form that reads back: `0.1`, `3.0`)
- `sqrt`, `exp`, `log : Float -> Float`
- `char_to_int : Char -> Int`, `int_to_char : Int -> Char` (codes 0–255), `string_of_list : List<Char> -> String`, `str_to_int : String -> Option<Int>`
- `char_to_str : Char -> String`
- `string_to_list : String -> List<Char>`

## Strings

- `str_length : String -> Int` - length of string
- `str_slice : String -> Int -> Int -> String` - substring (start, length)
- `split`, `join`, `words`, `lines`, `trim`, `replace`, `starts_with`, `ends_with`, `str_contains`, `str_find`, `to_upper`, `to_lower`

## Lists

- `list_length : List<a> -> Int` - length of list
- `list_head : List<a> -> a` - first element (fails on empty)
- `list_tail : List<a> -> List<a>` - all but first element
- `list_nth : List<a> -> Int -> a` - nth element (0-indexed)
- `reverse`, `sort`, `sort_by`, `sum`, `product`, `concat`, `flat_map`, `for_each`, `take`, `drop`, `take_while`, `drop_while`, `zip`, `zip_with`, `enumerate`, `replicate`, `any`, `all`, `find`, `contains`, `partition`, `maximum`, `minimum`

## Maps

`Map<k, v>`, for keys with an `Ord` instance.

- `Map.empty`, `Map.from_list`, `Map.get`, `Map.has`, `Map.insert`, `Map.remove`, `Map.update`, `Map.size`, `Map.keys`, `Map.values`, `Map.to_list`, `Map.map_values`, `Map.fold`

## Arrays

`Array<a>` has a fixed length, and each element read and replaced in constant time.

- `Array.make : Int -> a -> Array<a>`, `Array.init : Int -> (Int -> a) -> Array<a>`, `Array.empty`, `Array.from_list`, `Array.to_list`, `Array.length`, `Array.copy`
- `Array.get : Array<a> -> Int -> a`, `Array.set : Array<a> -> Int -> a -> Unit` - an index outside the array is a run-time error
- `Array.map`, `Array.fold`, `Array.for_each`, `Array.sort`, `Array.sort_by` (in place)

## Sets

`Set<a>`, for elements with an `Ord` instance.

- `Set.empty`, `Set.from_list`, `Set.to_list`, `Set.has`, `Set.insert`, `Set.remove`, `Set.size`, `Set.fold`, `Set.union`, `Set.intersection`, `Set.difference`, `Set.is_subset`

## Random numbers

- `Random.int n` (from 0 to `n - 1`), `Random.float ()` (from 0 to 1), `Random.choice`, `Random.shuffle`, and `Random.seed n` to get the same numbers in each run

## Numbers, booleans and options

- `min`, `max : a -> a -> a`, `abs : Int -> Int`, `not : Bool -> Bool`
- `with_default : a -> Option<a> -> a` - what is in the option, or the first argument if there is nothing

## Results

`Result<e, a>` is `Ok` with a value of type `a`, or `Err` with an error of type `e`. `>>=` goes on while there is no error.

- `Result.map`, `Result.map_error` - apply a function to the value, or to the error
- `Result.with_default : a -> Result<e, a> -> a`
- `Result.from_option : e -> Option<a> -> Result<e, a>`, `Result.to_option : Result<e, a> -> Option<a>`
- `Result.all : List<Result<e, a>> -> Result<e, List<a>>` - all the values, or the first error

## Pairs

- `tuple_fst : (a, b) -> a` - first element of pair
- `tuple_snd : (a, b) -> b` - second element of pair

## Functions on lists that take a function

- `map : (a -> b) -> List<a> -> List<b>`
- `filter : (a -> Bool) -> List<a> -> List<a>`
- `reduce_left : (a -> b -> a) -> a -> List<b> -> a`
- `reduce_right : (a -> b -> b) -> List<a> -> b -> b`

## Operators

Each is also a function when written in parentheses: `(+)`, `(::)`.

**Arithmetic**: `+`, `-`, `*`, `/`, `%` on `Int`; `+.`, `-.`, `*.`, `/.` on `Float` (same precedence as `+` and `*`)

**Strings**: `^` (concatenation)

**Comparison**: `==`, `!=`, `<`, `>`, `<=`, `>=` — on values of any type except functions: with the type's own `impl` of `Eq` or `Ord` if it has one, else structural (records field by field, constructors in declaration order)

**Logical**: `&&`, `||`; the right side is evaluated only when needed

**List**: `::` (cons)

**Passing on**: `x |> f` is `f x`; `m >>= f` goes on with what is inside an `Option`, a `Result`, a list or another `Monad`

**References**: `ref x` makes a mutable place, `!r` is what it holds, `r := x` replaces it
