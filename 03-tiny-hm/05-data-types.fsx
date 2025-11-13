// ----------------------------------------------------------------------------
// Adding simple data types
// ----------------------------------------------------------------------------

type Expression = 
  | Constant of int
  | Binary of string * Expression * Expression
  | If of Expression * Expression * Expression
  | Variable of string
  | Application of Expression * Expression
  | Lambda of string * Expression
  | Let of string * Expression * Expression
  // NOTE: Added two types of expression for working with tuples
  | Tuple of Expression * Expression
  | TupleGet of bool * Expression

type Type = 
  | TyVariable of string
  | TyBool 
  | TyNumber 
  | TyList of Type
  | TyFunction of Type * Type
  // NOTE: Added type for tuples
  | TyTuple of Type * Type

// ----------------------------------------------------------------------------
// Constraint solving
// ----------------------------------------------------------------------------

let rec occursCheck vcheck ty = 
  // TODO: Add case for 'TyTuple' (same as 'TyFunction')
  match ty with
  | TyVariable name -> if vcheck = name then true else false
  | TyList ty -> occursCheck vcheck ty
  | TyFunction(argType, returnType) -> occursCheck vcheck argType || occursCheck vcheck returnType
  | TyTuple(t1, t2) -> occursCheck vcheck t1 || occursCheck vcheck t2
  | _ -> false

let rec substType (subst:Map<_, _>) t1 = 
  // TODO: Add case for 'TyTuple' (same as 'TyFunction')
  match t1 with
  | TyVariable name ->
    match Map.tryFind name subst with
    | Some v -> v
    | _ -> t1
  | TyList ty -> TyList( substType subst ty )
  | TyTuple(t1, t2) ->
    let t1Sub = substType subst t1
    let t2Sub = substType subst t2
    TyTuple(t1Sub, t2Sub)
  | TyFunction(t1, t2) ->
    let t1Sub = substType subst t1
    let t2Sub = substType subst t2
    TyFunction(t1Sub, t2Sub)
  | x -> x

let substConstrs subst cs = 
  List.unzip cs ||>
  List.map2 (fun l r -> substType subst l, substType subst r)
 
let rec solve constraints =
  // TODO: Add case for 'TyTuple' (same as 'TyFunction')
  match constraints with 
  | [] -> []
  | (TyNumber, TyNumber)::cs -> solve cs
  | (TyBool, TyBool)::cs -> solve cs
  | (TyList l, TyList r)::cs -> solve ((l, r)::cs)
  | (TyVariable a, TyVariable b)::cs when a = b -> solve cs
  | (n, TyVariable v)::cs
  | (TyVariable v, n)::cs ->
    if occursCheck v n then failwith "Cannot be solved (occurs check)"
    let to_subst = Map.ofList [v, n]
    let constraints = substConstrs to_subst cs
    let subst = solve constraints
    let n = substType (Map.ofList subst) n
    (v, n)::subst
  | (TyTuple(ta1, tb1), TyTuple(ta2, tb2))::cs
  | (TyFunction(ta1, tb1), TyFunction(ta2, tb2))::cs ->
    let funcs = solve ([ta1, ta2 ; tb1, tb2] @ cs)
    let rest = solve cs
    funcs @ rest
  | (l, r)::cs -> failwith (sprintf "Cannot be solved (general): %A, %A" l r)


// ----------------------------------------------------------------------------
// Constraint generation & inference
// ----------------------------------------------------------------------------

type TypingContext = Map<string, Type>

let newTyVariable = 
  let mutable n = 0
  fun () -> n <- n + 1; TyVariable(sprintf "_a%d" n)

let rec generate (ctx:TypingContext) e = 
  match e with 
  | Constant _ -> 
      TyNumber, []

  | Binary("+", e1, e2) ->
      let t1, s1 = generate ctx e1
      let t2, s2 = generate ctx e2
      TyNumber, s1 @ s2 @ [ t1, TyNumber; t2, TyNumber ]

  | Binary("*", e1, e2) ->
      let t1, s1 = generate ctx e1
      let t2, s2 = generate ctx e2
      TyNumber, s1 @ s2 @ [ t1, TyNumber; t2, TyNumber ]

  | Binary("=", e1, e2) ->
      let t1, s1 = generate ctx e1
      let t2, s2 = generate ctx e2
      TyBool, s1 @ s2 @ [ t1, TyNumber; t2, TyNumber ]

  | Binary(op, _, _) ->
      failwithf "Binary operator '%s' not supported." op

  | Variable v -> 
      Map.find v ctx, []

  | If(econd, etrue, efalse) ->
      let tcond, scond = generate ctx econd
      let ttrue, strue = generate ctx etrue
      let tfalse, sfalse = generate ctx efalse

      ttrue, scond @ strue @ sfalse @ [ tcond, TyBool; ttrue, tfalse ]

  | Let(v, e1, e2) ->
      let t1, c1 = generate ctx e1
      let new_ctx = Map.add v t1 ctx
      let t2, c2 = generate new_ctx e2

      t2, c1 @ c2
  
  | Lambda(v, e) ->
      let targ = newTyVariable()
      let new_ctx = Map.add v targ ctx
      let t1, c1 = generate new_ctx e

      TyFunction(targ, t1), c1

  | Application(e1, e2) ->
      let newVar = newTyVariable()
      let t1, c1 = generate ctx e1
      let t2, c2 = generate ctx e2
      
      newVar, c1 @ c2 @ [ t1, TyFunction(t2, newVar) ]

  | Tuple(e1, e2) ->
      let t1, c1 = generate ctx e1
      let t2, c2 = generate ctx e2

      TyTuple(t1, t2), c1 @ c2

  | TupleGet(b, e) ->
      let newVar1 = newTyVariable()
      let newVar2 = newTyVariable()
      let t, c = generate ctx e
      
      (if b then newVar1 else newVar2), c @ [t, TyTuple(newVar1, newVar2)]


  

// ----------------------------------------------------------------------------
// Putting it together & test cases
// ----------------------------------------------------------------------------

let infer e = 
  let typ, constraints = generate Map.empty e 
  let subst = solve constraints
  let typ = substType (Map.ofList subst) typ
  typ

// Basic tuple examples:
// * (2 = 21, 123)
// * (2 = 21, 123)#1
// * (2 = 21, 123)#2
let etup = Tuple(Binary("=", Constant(2), Constant(21)), Constant(123))
etup |> infer
TupleGet(true, etup) |> infer
TupleGet(false, etup) |> infer

// Interesting case with a nested tuple ('a * ('b * 'c) -> 'a * 'b)
// * fun x -> x#1, x#2#1
Lambda("x", Tuple(TupleGet(true, Variable "x"), 
  TupleGet(true, TupleGet(false, Variable "x"))))
|> infer

// Does not type check - 'int' is not a tuple!
// * (1+2)#1
TupleGet(true, Binary("+", Constant 1, Constant 2)) |> infer


// Combining functions and tuples ('b -> (('b -> 'a) -> ('b * 'a)))
// * fun x f -> (x, f x)   
Lambda("x", Lambda("f", 
  Tuple(Variable "x", 
    Application(Variable "f", Variable "x"))))
|> infer
