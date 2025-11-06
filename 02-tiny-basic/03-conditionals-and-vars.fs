// ----------------------------------------------------------------------------
// 03 - Add variables, conditionals and integer values
// ----------------------------------------------------------------------------
module TinyBASIC

type Value =
  | StringValue of string
  // NOTE: Added numerical and Boolean values
  | NumberValue of int
  | BoolValue of bool

type Expression = 
  | Const of Value
  // NOTE: Added functions and variables. Functions  are used for both 
  // functions (later) and binary operators (in this step). We use only
  // 'Function("-", [e1; e2])' and 'Function("=", [e1; e2])' in the demo.
  | Function of string * Expression list
  | Variable of string

type Command = 
  | Print of Expression
  | Run 
  | Goto of int
  // NOTE: Assign expression to a given variable and conditional that 
  // runs a given Command only if the expression evaluates to 'BoolValue(true)'
  | Assign of string * Expression
  | If of Expression * Command

type State = 
  { 
    Program : list<int * Command>
    Context: Map<string, Value>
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

let rec evalExpression state expr = 
  // TODO: Add support for 'Function' and 'Variable'. For now, handle just the two
  // functions we need, i.e. "-" (takes two numbers & returns a number) and "="
  // (takes two values and returns Boolean). Note that you can test if two
  // F# values are the same using '='. It works on values of type 'Value' too.
  //
  // HINT: You will need to pass the program state to 'evalExpression' 
  // in order to be able to handle variables!
  match expr with
  | Const x -> x
  | Variable v -> match Map.tryFind v state.Context with
                  | Some value -> value
                  | _ -> failwith "Unknown variable"
  | Function(str, exprList) ->
    match str, exprList with
    | "=", [a; b] ->
      BoolValue (evalExpression state a = evalExpression state b)
    | "-", [a; b] ->
      match evalExpression state a, evalExpression state b with
      | NumberValue (val_a), NumberValue (val_b) -> NumberValue (val_a - val_b)
      | _ -> failwith "'-' expected two numbers!"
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
      | Goto ln -> runCommand state (line, cmd)
      | _ ->
        let newState = runCommand state (line, cmd)
        runNextLine newState line
    | BoolValue false -> runNextLine state line
    | _ -> failwith "Non-bool expression in IF"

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

let empty = {
  Program = []
  Context = Map.empty
  }

let helloOnce = 
  [ Some 10, Print (Const (StringValue "HELLO WORLD\n")) 
    Some 10, Print (Const (StringValue "HELLO NPRG077\n")) 
    None, Run ]

let helloInf = 
  [ Some 20, Goto 10
    Some 10, Print (Const (StringValue "HELLO WORLD\n")) 
    Some 10, Print (Const (StringValue "HELLO NPRG077\n")) 
    None, Run ]

let testVariables = 
  [ Some 10, Assign("S", Const(StringValue "HELLO WORLD\n")) 
    Some 20, Assign("I", Const(NumberValue 1))
    Some 30, Assign("B", Function("=", [Variable("I"); Const(NumberValue 1)]))
    Some 40, Print(Variable "S") 
    Some 50, Print(Variable "I") 
    Some 60, Print(Variable "B")
    None, Run ]

// NOTE: Simpler test program without 'If" (just variables and '=' function) 
// runInputs empty testVariables |> ignore

let helloTen = 
  [ Some 10, Assign("I", Const(NumberValue 10))
    Some 20, If(Function("=", [Variable("I"); Const(NumberValue 1)]), Goto(60))
    Some 30, Print (Const(StringValue "HELLO WORLD\n")) 
    Some 40, Assign("I", Function("-", [ Variable("I"); Const(NumberValue 1) ]))
    Some 50, Goto 20
    Some 60, Print (Const(StringValue "")) 
    None, Run ]

// NOTE: Prints hello world ten times using conditionals
runInputs empty helloTen |> ignore
