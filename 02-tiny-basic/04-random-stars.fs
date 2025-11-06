// ----------------------------------------------------------------------------
// 04 - Random function and (not quite correct) POKE
// ----------------------------------------------------------------------------
module TinyBASIC
open System

type Value =
  | StringValue of string
  | NumberValue of int
  | BoolValue of bool

type Expression = 
  | Const of Value
  | Function of string * Expression list
  | Variable of string

type Command = 
  | Print of Expression
  | Run 
  | Goto of int
  | Assign of string * Expression
  | If of Expression * Command
  // NOTE: Clear clears the screen and Poke(x, y, e) puts a string 'e' at 
  // the console location (x, y). In C64, the actual POKE writes to a given
  // memory location, but we only use it for screen access here.
  | Clear
  | Poke of Expression * Expression * Expression

type State = 
  {
    Program : list<int * Command> 
    Context : Map<string, Value> 
    Generator: Random
  }

// ----------------------------------------------------------------------------
// Utilities
// ----------------------------------------------------------------------------

let printValue value = 
  match value with
  | StringValue s -> printf "%s" s
  | NumberValue n -> printf "%d" n
  | BoolValue b   -> printf "%b" b

let getLine state line =
  List.tryFind (fun x -> fst x = line) state.Program

let addLine state (line, cmd) = 
  let newProgram = 
    state.Program |>
    List.filter (fun x -> fst x <> line) |>
    List.append [(line, cmd)] |>
    List.sortBy fst
  {state with Program = newProgram}

// ----------------------------------------------------------------------------
// Evaluator
// ----------------------------------------------------------------------------

// NOTE: Helper function that makes it easier to implement '>' and '<' operators
// (takes a function 'int -> int -> bool' and "lifts" it into 'Value -> Value -> Value')
let binaryRelOp f args = 
  match args with 
  | [NumberValue a; NumberValue b] -> BoolValue(f a b)
  | _ -> failwith "expected two numerical arguments"

let rec evalExpression state expr = 
  // TODO: Add support for 'RND(N)' which returns a random number in range 0..N-1
  // and for binary operators ||, <, > (and the ones you have already, i.e., - and =).
  // To add < and >, you can use the 'binaryRelOp' helper above. You can similarly
  // add helpers for numerical operators and binary Boolean operators to make
  // your code a bit nicer.
  match expr with
  | Const x -> x
  | Variable v -> match Map.tryFind v state.Context with
                  | Some value -> value
                  | _ -> failwith "Unknown variable"
  | Function(str, exprList) ->
    match str, List.map (evalExpression state) exprList with
    | "=", [a; b] ->
      BoolValue (a = b)
    | "-", [NumberValue a; NumberValue b] -> NumberValue (a - b)
    | "RND", [NumberValue n] -> NumberValue (state.Generator.Next n)
    | ">", exprs -> binaryRelOp (>) exprs
    | "<", exprs -> binaryRelOp (<) exprs
    | "||", [BoolValue a; BoolValue b] -> BoolValue (a || b)
    | _ -> failwith "Unknown operator"

let rec runCommand state (line, cmd) =
  match cmd with 
  | Run ->
      let first = List.head state.Program    
      runCommand state first
  | Print(expr) ->
      let value = evalExpression state expr
      printValue value
      runNextLine state line
  | Goto(line) ->
      match getLine state line with
      | Some nextLine -> runCommand state nextLine
      | None -> failwith "GOTO: Unknown line"
  | Assign (name, expr) ->
    let value = evalExpression state expr
    let newState = { state with Context = Map.add name value state.Context }
    runNextLine newState line
  | If (expr, cmd) ->
    match evalExpression state expr with
    | BoolValue true ->
      match cmd with
      | Goto _ -> runCommand state (line, cmd)
      | _ ->
        let newState = runCommand state (line, cmd)
        runNextLine newState line
    | BoolValue false -> runNextLine state line
    | _ -> failwith "Non-bool expression in IF"
  | Clear ->
    Console.Clear()
    runNextLine state line
  | Poke(x, y, e) ->
    match List.map (evalExpression state) [x; y; e] with
    | [NumberValue x; NumberValue y; StringValue s] ->
      Console.SetCursorPosition(x, y)
      printf "%s" s
      runNextLine state line
    | _ -> failwith "Poke expects int, int, string"

and runNextLine state line = 
  match List.tryFind (fun x -> fst x > line) state.Program with
  | Some l -> runCommand state l
  | None -> state

// ----------------------------------------------------------------------------
// Interactive program editing
// ----------------------------------------------------------------------------

let runInput state (line, cmd) =
  match line with
  | Some ln -> addLine state (ln, cmd)
  | None -> runCommand state (System.Int32.MaxValue, cmd)

let runInputs state cmds =
  List.fold runInput state cmds

// ----------------------------------------------------------------------------
// Test cases
// ----------------------------------------------------------------------------

// NOTE: Writing all the BASIC expressions is quite tedious, so this is a 
// very basic (and terribly elegant) trick to make our task a bit easier.
// We define a couple of shortcuts and custom operators to construct expressions.
// With these, we can write e.g.: 
//  'Function("RND", [Const(NumberValue 100)])' as '"RND" @ [num 100]' or 
//  'Function("-", [Variable("I"); Const(NumberValue 1)])' as 'var "I" .- num 1'
let num v = Const(NumberValue v)
let str v = Const(StringValue v)
let var n = Variable n
let (.||) a b = Function("||", [a; b])
let (.<) a b = Function("<", [a; b])
let (.>) a b = Function(">", [a; b])
let (.-) a b = Function("-", [a; b])
let (.=) a b = Function("=", [a; b])
let (@) s args = Function(s, args)

let empty = { Program = []; Context = Map.empty; Generator = new Random() } // TODO: Add random number generator!

// NOTE: Random stars generation. This has hard-coded max width and height (60x20)
// but you could use 'System.Console.WindowWidth'/'Height' here to make it nicer.
let stars = 
  [ Some 10, Clear
    Some 20, Poke("RND" @ [num 60], "RND" @ [num 20], str "*")
    Some 30, Assign("I", num 100)
    Some 40, Poke("RND" @ [num 60], "RND" @ [num 20], str " ")
    Some 50, Assign("I", var "I" .- num 1)
    Some 60, If(var "I" .> num 1, Goto(40)) 
    Some 100, Goto(20)
    None, Run
  ]

// NOTE: Make the cursor invisible to get a nicer stars animation
System.Console.CursorVisible <- false
runInputs empty stars |> ignore
