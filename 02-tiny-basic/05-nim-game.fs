// ----------------------------------------------------------------------------
// 05 - A few more functions and operators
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
  | Run 
  | Goto of int
  | Assign of string * Expression
  | If of Expression * Command
  | Clear
  | Poke of Expression * Expression * Expression
  // NOTE: Input("X") reads a number from console and assigns it to X;
  // Stop terminates the program; I also modified Print to take a list of
  // expressions instead of just one (which is what C64 supports too).
  | Print of Expression list
  | Input of string 
  | Stop

type State = 
  { 
    Program : list<int * Command> 
    Context : Map<string, Value> 
    Generator : System.Random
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

let binaryRelOp f args = 
  match args with 
  | [NumberValue a; NumberValue b] -> BoolValue(f a b)
  | _ -> failwith "expected two numerical arguments"

let rec evalExpression state expr = 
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
    | "MIN", [NumberValue a; NumberValue b] -> NumberValue (min a b)
    | _ -> failwith "Unknown operator"

let rec runCommand state (line, cmd) =
  match cmd with 
  | Run ->
      let first = List.head state.Program    
      runCommand state first
  | Print(expr) ->
      let values = List.map (evalExpression state) expr
      List.iter printValue values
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

  // TODO: Input("X") should read a number from the console using Console.ReadLine
  // and parse it as a number using Int32.TryParse (retry if the input is wrong)
  // Stop terminates the execution (you can just return the 'state'.)
  | Input var ->
      let mutable num = 0
      while not (Int32.TryParse(Console.ReadLine(), &num)) do
        printf "Try again: "
      let newState = {state with Context = Map.add var (NumberValue(num)) state.Context}
      runNextLine newState line
  | Stop -> state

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

let num v = Const(NumberValue v)
let str v = Const(StringValue v)
let var n = Variable n
let (.||) a b = Function("||", [a; b])
let (.<) a b = Function("<", [a; b])
let (.>) a b = Function(">", [a; b])
let (.-) a b = Function("-", [a; b])
let (.=) a b = Function("=", [a; b])
let (@) s args = Function(s, args)

let empty = { Program = []; Context = Map.empty; Generator = System.Random() }

// NOTE: A simple game you should be able to run now! :-)
let nim = 
  [ Some 10, Assign("M", num 20)
    Some 20, Print [ str "THERE ARE "; var "M"; str " MATCHES LEFT\n" ]
    Some 30, Print [ str "PLAYER 1: YOU CAN TAKE BETWEEN 1 AND "; 
      "MIN" @ [num 5; var "M"]; str " MATCHES\n" ]
    Some 40, Print [ str "HOW MANY MATCHES DO YOU TAKE?\n" ]
    Some 50, Input("P")
    Some 60, If((var "P" .< num 1) .|| (var "P" .> num 5) .|| (var "P" .> var "M"), Goto 40)
    Some 70, Assign("M", var "M" .- var "P")
    Some 80, If(var "M" .= num 0, Goto 200)
    Some 90, Print [ str "THERE ARE "; var "M"; str " MATCHES LEFT\n" ]
    Some 100, Print [ str "PLAYER 2: YOU CAN TAKE BETWEEN 1 AND "; 
      "MIN" @ [num 5; var "M"]; str " MATCHES\n" ]
    Some 110, Print [ str "HOW MANY MATCHES DO YOU TAKE?\n" ]
    Some 120, Input("P")
    Some 130, If((var "P" .< num 1) .|| (var "P" .> num 5) .|| (var "P" .> var "M"), Goto 110)
    Some 140, Assign("M", var "M" .- var "P")
    Some 150, If(var "M" .= num 0, Goto 220)
    Some 160, Goto 20
    Some 200, Print [str "PLAYER 1 WINS!"]
    Some 210, Stop
    Some 220, Print [str "PLAYER 2 WINS!"]
    Some 230, Stop
    None, Run
  ]

runInputs empty nim |> ignore
