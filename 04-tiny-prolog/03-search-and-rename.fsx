// ----------------------------------------------------------------------------
// 03 - Searching for clauses & variable renaming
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
  // TODO: Return a list of all variables that appear in 'term'
  // (this may contain duplicates, we will eliminate them below)
  // HINT: Use List.collect: ('a -> list<'b>) -> list<'a> -> list<'b>
  match term with
  | Predicate(name, terms) -> List.collect freeVariables terms
  | Variable x -> [x]
  | _ -> []


let withFreshVariables (clause:Clause) : Clause =
  // TODO: Get a list of distinct variables in the clause (using 
  // 'freeVariables' and 'List.distinct'), generate a substitution 
  // that append a number 'n' obtained by 'nextNumber()' to the end
  // of all the variable names, and apply the substitutions to the 
  // head and body of the clause.
  //
  // For example, 'grandparent(X,Y) :- parent(X,Z), parent(Z,Y)' may
  // become 'grandparent(X3,Y3) :- parent(X3,Z3), parent(Z3,Y3)'
  //
  // This may not be correct if the user-provided names of variables
  // had numbers in them in a certain format, but that's OK for now! 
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
  // TODO: Return all clauses from 'program' whose 'Head' can be
  // unified with the specified 'query' and return the resulting
  // substitutions. Before unifying, rename variables in the program
  // rule using 'withFreshVariables'. You can do this using 'List.choose' 
  // or by using list comprehension.
  // 
  // The return type of this is a list of tuples consisting of the matching
  // clause and a substitution (list<string * Term>). Calling 'unify'
  // gives you 'option<list<string * Term>>', so you need to pattern match
  // on this and if it is 'Some(subst)' return 'Some(clause, subst)'.
  program
  |> List.choose (fun clause ->
      let freshClause = withFreshVariables clause
      match unify freshClause.Head query with
      | Some subst -> Some (freshClause, subst)
      | None -> None)


// ----------------------------------------------------------------------------
// Querying the British royal family 
// ----------------------------------------------------------------------------

// Generating fresh variables - repeated calls
// should append new number to all variable names
rule (Predicate("grandparent", [Variable("X"); Variable("Y")])) [
  Predicate("parent", [Variable("X"); Variable("Z")])
  Predicate("parent", [Variable("Z"); Variable("Y")]) ]
|> withFreshVariables

// Some information about the British royal family 
let family = [ 
  fact (Predicate("male", [Atom("William")]))
  fact (Predicate("male", [Atom("Charles")]))
  fact (Predicate("male", [Atom("George")]))
  fact (Predicate("female", [Atom("Diana")]))
  fact (Predicate("parent", [Atom("Diana"); Atom("William")]))
  fact (Predicate("parent", [Atom("Charles"); Atom("William")]))
  fact (Predicate("parent", [Atom("William"); Atom("George")]))
  rule (Predicate("father", [Variable("X"); Variable("Y")])) [
    Predicate("parent", [Variable("X"); Variable("Y")])
    Predicate("male", [Variable("X")])
  ]
]

// Query: male(X)
// Match #1: male(William)
// Match #2: male(Charles)
// Match #3: male(George)
query family (Predicate("male", [Variable("X")]))

// Query: father(X, William)
// Match #1: father(X, Y) :- parent(X, Y), male(X)
query family (Predicate("father", [Variable("X"); Atom("William")]))
