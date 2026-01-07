// ----------------------------------------------------------------------------
// 05 - Pretty printing & adding numbers to TinyProlog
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
// Pretty printing terms
// ----------------------------------------------------------------------------

let rec (|Number|_|) term = 
  match term with 
  | Atom("zero") -> Some(0)
  | Predicate("succ", [n]) ->
      match (|Number|_|) n with
      | Some num -> Some(num + 1)
      | _ -> None
  | _ -> None


let rec formatTerm term = 
  match term with 
  // Simple cases for number, atom and variable are done already...
  | Number n -> string n
  | Atom s -> s
  | Variable v -> v
  | Predicate(p, items) ->
      // TODO: format all arguments recursively using 'formatTerm'
      // You can then concatenate the arguments using 'String.concat'
      p + "(" + (List.map formatTerm items |> String.concat ", ") + ")"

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


  // TODO: When printing the computed substitution 'subst', print
  // the terms nicely using 'formatTerm'. You can use 'for' loop like:
  // 'for var, term in subst do printfn ...'
let rec solve program subst goals = 
  match goals with 
  | g::goals ->
      let matches = query program g
      for clause, newSubst in matches do
        let newGoals = goals @ clause.Body
        let newSubstMap = Map.ofList newSubst
        solve program (substituteSubst newSubstMap subst @ newSubst) (substituteTerms newSubstMap newGoals)

  | [] -> 
      for var, term in subst do
        printfn "%s = %s" var (formatTerm term)


// ----------------------------------------------------------------------------
// Querying the British royal family 
// ----------------------------------------------------------------------------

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

// Queries from previous step (now with readable output)
solve family [] [ Predicate("father", [Variable("X"); Atom("William")]) ]
solve family [] [ Predicate("father", [Variable("X"); Variable("Y")]) ]


// ----------------------------------------------------------------------------
// Calculating with numbers
// ----------------------------------------------------------------------------

// Helper that generates a term representing a number
let rec num n = 
  match n with
  | x when x < 0 -> failwith "A number has to be positive!"
  | 0 -> Atom("zero")
  | n -> Predicate("succ", [num (n-1)])


// Addition and equality testing for Peano arithmetic
// $ add(zero, X, X)
// $ add(succ(X), Y, succ(Z)) :- add(X, Y, Z)
// $ eq(X, X)
let nums = [
  fact (Predicate("add", [Atom("zero"); Variable("X"); Variable("X")]))
  rule (Predicate("add", [Predicate("succ", [ Variable("X") ]); Variable("Y"); Predicate("succ", [ Variable("Z")]) ])) [
    Predicate("add", [Variable("X"); Variable("Y"); Variable("Z")])
  ]
  fact (Predicate("eq", [Variable("X"); Variable("X")]))
]


// Query: add(2, 3, X)
// Output should include: 'X = 5' 
//   (and other variables resulting from recursive calls)
solve nums [] [ Predicate("add", [num 2; num 3; Variable("X")]) ]

// Query: add(2, X, 5)
// Output should include: 'X = 3' 
//   (we can use 'add' to calculate subtraction too!)
solve nums [] [ Predicate("add", [num 2; Variable("X"); num 5]) ]

// Query: add(2, Y, X)
// Output should include: 'Y = Z??' and 'X = succ(succ(Z??))' 
//   (with some number for ?? - indicating that this can be any term)
solve nums [] [ Predicate("add", [num 2; Variable("Y"); Variable("X")]) ]
