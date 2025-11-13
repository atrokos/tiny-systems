// ----------------------------------------------------------------------------
// 01 - Complete the simple numerical constraint solver
// ----------------------------------------------------------------------------

type Number =
  | Zero
  | Succ of Number
  | Variable of string


let rec occursCheck (v:string) (n:Number) = 
  match n with
  | Zero -> false
  | Succ(num) -> occursCheck v num
  | Variable(name) -> if name = v then true else false

let rec substitute (v:string) (subst:Number) (n:Number) =
  match n with
  | Zero -> Zero
  | Succ(num) -> Succ(substitute v subst num)
  | Variable(name) -> if name = v then subst else Variable(name)

let substituteConstraints (v:string) (subst:Number) (constraints:list<Number * Number>) = 
  List.unzip constraints ||>
  List.map2 (fun l r -> substitute v subst l, substitute v subst r)

let substituteAll (subst:list<string * Number>) (n:Number) =
  List.fold (fun n (v, subst) -> substitute v subst n) n subst

let rec solve constraints = 
  match constraints with 
  | [] -> []
  | (Succ n1, Succ n2)::constraints ->
      solve ((n1, n2)::constraints)
  | (Zero, Zero)::constraints -> solve constraints
  | (Succ _, Zero)::_ | (Zero, Succ _)::_ -> 
      failwith "Cannot be solved"
  | (n, Variable v)::constraints 
  | (Variable v, n)::constraints ->
      if occursCheck v n then failwith "Cannot be solved (occurs check)"
      let constraints = substituteConstraints v n constraints
      let subst = solve constraints
      let n = substituteAll subst n
      (v, n)::subst

// Should work: x = Zero
solve 
  [ Succ(Variable "x"), Succ(Zero) ]

// Should faild: S(Z) <> Z
solve 
  [ Succ(Succ(Zero)), Succ(Zero) ]

// Should fail: No 'x' such that S(S(x)) = S(Z)
solve 
  [ Succ(Succ(Variable "x")), Succ(Zero) ]

// Not done: Need to substitute x/Z in S(x)
solve 
  [ Succ(Variable "x"), Succ(Zero)
    Variable "y", Succ(Variable "x") ]

// Not done: Need to substitute z/Z in S(S(z))
solve 
  [ Variable "x", Succ(Succ(Variable "z"))
    Succ(Variable "z"), Succ(Zero) ]

// Not done: Need occurs check
solve
  [ Variable "x", Succ(Variable "x") ]
