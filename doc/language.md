# The Stitch Language

Stitch is a language designed for configuring and implementing flow-based programs.

## Goals
The goal for Stitch is to provide a concise language for defining the graph used by the flow-based program.

More specific goals:

* Provide an easy to learn syntax for building flows.
* Provide enough flexibility to build up reusable constructs.

### Implementation Status

- [x] Variables
  - [x] `let` statements
- [ ] Primitives
  - [x] Integer
  - [ ] Float
  - [x] Bool
  - [x] String
  - [ ] Function
  - [x] List
  - [ ] Node
- [ ] Functions
  - [ ] Definition Syntax
  - [ ] Function Expression / Lambdas
  - [ ] Function Calls
- [ ] Node Implementation
  - [ ] Syntax Decided
- [ ] Control Flow
  - [x] `if` / `else`
  - [ ] `switch`
  - [ ] Pattern Matching
  - [ ] Foreach
- [ ] Lists
  - [ ] Syntax Decided
- [ ] Metadata
- [ ] Field Names
- [ ] Internals
- [ ] Modifiers
- [ ] Error Handling
- [ ] Type System

### Syntax

#### Data Types
Stitch supports a few basic data types:

 - String
 - Integer (i8, i16, i32, i64, u8, u16, u32, u64)
 - Float (f16, f32, f64)
 - Boolean
 - List
 - Map (Associative Array)

#### Variables and 'let' statements
A variable can be defined using a `let` statement:

```
let x = 5;
```
This assigns the value 5 to the variable `x`.

#### Literals: List
A list literal consists of a series of values seperated by commas, starting with a `[` and ending with a `]`.
For example:
```
[1, 2, 3, 4]
```
Would be a list containing the integer values `1`, `2`, `3`, and `4`.

#### Literals: Map
A map literal consists of a series of key/value pairs separated by commas, starting with a `{` and ending with a `}`. Each
pair consists of a 
For example:
```
{"foo": 10, "bar": 20}
```
For now, maps can only have string keys, but the value can be any stitch type. This means we can have maps, with map values.

When accessing a map's value, it follows a familiar syntax:
```
let x = {"foo": 1, "bar": 2};
let y = x["foo"]; # y == 1
```

#### Control Flow

##### `if` / `else`
Stitch supports typical branching via `if` and `else` statements:
```
if x > 10 {
   # x is greater than 10
} else if x < 10 {
   # x is less than 10
} else {
   # x is equal to 10
}
```
`if`-statements are not just statements, but also expressions. If an `if` or `else` block ends with a value and no semicolon
is used, the value becomes the returned value for the block. This works the same as languages like rust, where the last statement
in a block can end in a semi-colon and not provide a value for the block.

##### foreach
Stitch provides only one mechanism for looping, and that is the `foreach` loop.

A foreach loop works just like other implementations in popular languages, the syntax looks like this:
```
foreach x in [1, 2, 3, 4] {
   # x contains a value from the provided list, starting with 1, then 2, 3, and finally 4.
}
```
The block attached to the foreach loop will be evaluated for each item in the provided collection. Another form that the loop
can take is for enumerating all of the key/value pairs in a map. This form looks slightly different, but is still recognizable
to anyone used to rust, or other languages:
```
foreach  (name, value) in {"foo": 10, "bar": 20} {
   # name and value contain "foo", 10.. then "bar" and 20.
}
```
Once all values in the list have been enumerated the loop ends.

#### Functions

