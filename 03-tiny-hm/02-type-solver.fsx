// ----------------------------------------------------------------------------
// 02 - Solving type constraints with numbers and Booleans
// ----------------------------------------------------------------------------

// NOTE: We will only need lists later, but to make this exercise 
// a bit more interesting, we will implement constraint resolution 
// for lists here already. This will help you in the next steps!
type Type = 
  | TyVariable of string
  | TyBool 
  | TyNumber 
  | TyList of Type

let rec occursCheck vcheck ty =
  // TODO: Return true of type 'ty' contains variable 'vcheck'
  match ty with
  | TyVariable name -> if vcheck = name then true else false
  | TyList ty -> occursCheck vcheck ty
  | _ -> false

let rec substType (subst:Map<string, Type>) ty = 
  // TODO: Apply all the specified substitutions to the type 'ty'
  // (that is, replace all occurrences of 'v' in 'ty' with 'subst.[v]')
  match ty with
  | TyVariable name ->
    match Map.tryFind name subst with
    | Some v -> v
    | _ -> ty
  | TyList ty -> TyList( substType subst ty )
  | x -> x

let substConstrs (subst:Map<string, Type>) (cs:list<Type * Type>) = 
  // TODO: Apply substitution 'subst' to all types in constraints 'cs'
  List.unzip cs ||>
  List.map2 (fun l r -> substType subst l, substType subst r)

let rec solve cs =
  match cs with 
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
  | (l, r)::cs -> failwith (sprintf "Cannot be solved (general): %A, %A" l r)


// ----------------------------------------------------------------------------
// Constraint solving tests
// ----------------------------------------------------------------------------

// Can be solved ('a = number, 'b = list<number>)
solve  
  [ TyList(TyVariable("a")), TyList(TyNumber)
    TyVariable("b"), TyList(TyVariable("a")) ]

// Cannot be solved (list<'a> <> bool)
solve  
  [ TyList(TyVariable("a")), TyVariable("b")
    TyVariable("b"), TyBool ]

// Can be solved ('a = number, 'b = list<number>)
solve  
  [ TyList(TyVariable("a")), TyVariable("b")
    TyVariable("b"), TyList(TyNumber) ]

// Cannot be solved ('a <> list<'a>)
solve  
  [ TyList(TyVariable("a")), TyVariable("a") ]
