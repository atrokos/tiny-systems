// ----------------------------------------------------------------------------
// 04 - Generating and solving goals recursively
// ----------------------------------------------------------------------------

type Term = 
  | Atom of string
  | Variable of string
  | Predicate of string * Term list

type Clause =
  { Head : Term
    Body : Term list }

type Program = Clause list

let fact p = { Head = p; Body = [] }

let rule p b = { Head = p; Body = b }

// ----------------------------------------------------------------------------
// Substitutions and unification of terms
// ----------------------------------------------------------------------------

let rec substitute (subst:Map<string, Term>) term = 
  match term with
  | Atom x -> term
  | Variable x ->
      Option.defaultValue term (Map.tryFind x subst)
  | Predicate(name, terms) ->
      let substituted = List.map (substitute subst) terms
      Predicate(name, substituted)


let substituteSubst (newSubst:Map<string, Term>) (subst:list<string * Term>) = 
  List.map (fun (n, t) -> n, substitute newSubst t) subst


let substituteTerms (subst:Map<string, Term>) (terms:list<Term>) = 
  List.map (substitute subst) terms


let rec unifyLists l1 l2 : option<list<string * Term>> =
  match l1, l2 with 
  | [], [] -> Some []
  | h1::t1, h2::t2 ->
      match unify h1 h2 with
      | Some s1 ->
          let subst = Map.ofList s1
          let t1subst = substituteTerms subst t1
          let t2subst = substituteTerms subst t2
          match unifyLists t1subst t2subst with
          | Some s2 ->
              let newSubst = Map.ofList s2
              Some (substituteSubst newSubst s1 @ s2)
          | _ -> None
      | _ -> None
  | _ -> None


and unify t1 t2 : option<list<string * Term>> = 
  match t1, t2 with
  | Atom(a), Atom(b) ->
      if a = b then Some [] else None
  | Predicate(p1, p1body), Predicate(p2, p2body) ->
      if p1 = p2 then unifyLists p1body p2body else None
  | term, Variable(x)
  | Variable(x), term ->
      Some [x, term]
  | _ -> None

// ----------------------------------------------------------------------------
// Searching the program (database) and variable renaming
// ----------------------------------------------------------------------------

let nextNumber = 
  let mutable n = 0
  fun () -> n <- n + 1; n

let rec freeVariables term =
  match term with
  | Predicate(name, terms) -> List.collect freeVariables terms
  | Variable x -> [x]
  | _ -> []

let withFreshVariables (clause:Clause) : Clause =
  let headVars = freeVariables clause.Head
  let bodyVars = List.collect freeVariables clause.Body
  let distinct = List.distinct (headVars @ bodyVars)
  
  let n = nextNumber()
  let subst = 
    distinct 
    |> List.map (fun var -> var, Variable(var + string n))
    |> Map.ofList
  
  { Head = substitute subst clause.Head
    Body = List.map (substitute subst) clause.Body }

let query (program:list<Clause>) (query:Term) 
    : list<Clause * list<string * Term>> =
  program
  |> List.choose (fun clause ->
      let freshClause = withFreshVariables clause
      match unify freshClause.Head query with
      | Some subst -> Some (freshClause, subst)
      | None -> None)

let rec solve program subst goals = 
  match goals with 
  | g::goals -> 
      // TODO: We need to solve the goal (term) 'g'. To do so, find all 
      // matching clauses in the 'program' using 'query' and iterate over
      // the returned list using 'for clause, newSubst in matches do'.
      // For each possible solution, we need to add the 'clause.Body' to 
      // the list of 'goals' and apply the substitution 'newSubst' to the
      // new concatentated list of 'goals'. Then we need to apply the 
      // substitution 'newSubst' to the substitution 'subst' we have so far,
      // append the two and call 'solve' recursively with this new substitution
      // to solve the new goals.
      let matches = query program g
      for clause, newSubst in matches do
        let newGoals = goals @ clause.Body
        let newSubstMap = Map.ofList newSubst
        solve program (substituteSubst newSubstMap subst @ newSubst) (substituteTerms newSubstMap newGoals)

  | [] -> 
    // TODO: We solved all goals, which means 'subst' is a possible solution!
    // Print 'subst' (either using printfn "%A" or in some nicer way).
      printfn "%A" subst


// ----------------------------------------------------------------------------
// Querying the British royal family 
// ----------------------------------------------------------------------------

// Some information about the British royal family 
let family = [ 
  fact (Predicate("male", [Atom("William")]))
  fact (Predicate("female", [Atom("Diana")]))
  fact (Predicate("male", [Atom("Charles")]))
  fact (Predicate("male", [Atom("George")]))
  fact (Predicate("parent", [Atom("Diana"); Atom("William")]))
  fact (Predicate("parent", [Atom("Charles"); Atom("William")]))
  fact (Predicate("parent", [Atom("William"); Atom("George")]))
  rule (Predicate("father", [Variable("X"); Variable("Y")])) [
    Predicate("parent", [Variable("X"); Variable("Y")])
    Predicate("male", [Variable("X")])
  ]
]

// Query: father(X, William)
// Result #1: [ X -> Charles, ... ]
solve family [] [ Predicate("father", [Variable("X"); Atom("William")]) ]

// Query: father(X, Y)
// Result #1: [ X -> Charles, Y -> William, ... ]
// Result #2: [ X -> William, Y -> George, ... ]
solve family [] [ Predicate("father", [Variable("X"); Variable("Y")]) ]

