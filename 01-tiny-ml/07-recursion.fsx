// ----------------------------------------------------------------------------
// 07 - Add support for recursion
// ----------------------------------------------------------------------------

type Value = 
  | ValNum of int 
  | ValClosure of string * Expression * VariableContext
  | ValTuple of Value * Value
  | ValCase of bool * Value

and Expression = 
  | Constant of int
  | Binary of string * Expression * Expression
  | Variable of string
  | Unary of string * Expression 
  | If of Expression * Expression * Expression
  | Application of Expression * Expression
  | Lambda of string * Expression
  | Let of string * Expression * Expression
  | Tuple of Expression * Expression
  | TupleGet of bool * Expression
  | Case of bool * Expression
  | Match of Expression * string * Expression * Expression
  // NOTE: A recursive definition. You can think of 
  // 'Let(v, e1, e2)' as 'let rec v = e1 in e2'. 
  | Recursive of string * Expression * Expression

and VariableContext = 
  // NOTE: For recursive calls, we need to add the function
  // being defined to the variable context when defining it.
  // This can be done using 'let rec', but we need to store
  // the variables as lazy values.
  Map<string, Lazy<Value>>

// ----------------------------------------------------------------------------
// Evaluator
// ----------------------------------------------------------------------------

let rec evaluate (ctx:VariableContext) e =
  match e with 
  | Constant n -> ValNum n
  | Binary(op, e1, e2) ->
      let v1 = evaluate ctx e1
      let v2 = evaluate ctx e2
      match v1, v2 with 
      | ValNum n1, ValNum n2 -> 
          match op with 
          | "+" -> ValNum(n1 + n2)
          | "*" -> ValNum(n1 * n2)
          | _ -> failwith "unsupported binary operator"
      | _ -> failwith "invalid argument of binary operator"
  | Variable(v) ->
      match ctx.TryFind v with 
      | Some res ->
          // NOTE: As 'res' is now 'Lazy<Value>' we need to get its value here.
          res.Value
      | _ -> failwith ("unbound variable: " + v)

  | Unary(op, e) ->
    match op with 
    | "-" ->
      match evaluate ctx e with
      | ValNum n -> ValNum(-n)
      | _ -> failwith "unsupported"
    | _ -> failwith "unsupported unary operator"
  | If(eCond, eThen, eElse) ->
    match evaluate ctx eCond with
    | ValNum(1) -> evaluate ctx eThen
    | _ -> evaluate ctx eElse
  
  | Lambda(v, e) ->
      ValClosure(v,  e, ctx)

  | Application(e1, e2) ->
      match evaluate ctx e1, evaluate ctx e2 with
      |   ValClosure(s, e, fctx), v ->
          let fctxv = Map.add s (lazy v) fctx
          evaluate fctxv e
      | _ -> failwith "unsupported"

  | Let(v, e1, e2) ->
    let desugared = Application(Lambda(v, e2), e1)
    evaluate ctx desugared

  | Tuple(e1, e2) ->
      ValTuple(evaluate ctx e1, evaluate ctx e2)
  | TupleGet(b, e) ->
      match b, evaluate ctx e with
      | true, ValTuple(v1, _) -> v1
      | false, ValTuple(_, v2) -> v2
      | _ -> failwith "unsupported"

  | Match(e, v, e1, e2) ->
      match e with
      | Case(true, ec) ->
        let nctx = Map.add v (lazy evaluate ctx ec) ctx
        evaluate nctx e1
      | Case(false, ec) ->
        let nctx = Map.add v (lazy evaluate ctx ec) ctx
        evaluate nctx e2
      | _ -> failwith "unsupported"

  | Case(b, e) ->
      ValCase(b, evaluate ctx e)

  | Recursive(v, e1, e2) ->
      // TODO: Implement recursion for 'let rec v = e1 in e2'.
      // (In reality, this will only work if 'e1' is a function
      // but the case can be implemented without assuming that).
      
      failwith "not implemented"

// ----------------------------------------------------------------------------
// Test cases
// ----------------------------------------------------------------------------

// Recursion and conditionals - implementing factorial!
//   let rec factorial = fun x -> 
//     if x then 1 else x*(factorial (-1 + x))
//   in factorial 5
let er = 
  Recursive("factorial", 
    Lambda("x", If(
      Variable("x"),
      Constant(1),
      Binary(
        "*", Variable("x"), 
        Application(Variable("factorial"), 
          Binary("+", Constant(-1), Variable("x")))
      )
    )),  
    Application(Variable "factorial", Constant 5)
  )
evaluate Map.empty er
