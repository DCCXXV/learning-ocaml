(* lesson *)

(* fold_left: processes list from left to right *)
let rec fold_left fn acc list =
    match list with
    | [] -> acc
    | head :: tail -> fold_left fn (fn acc head) tail;;

let (>>) f g x = g (f x);; (* pipe forward *)
let (<<) f g x = f (g x);; (* compose *)

(* ex *)
let add_one x = x + 1;;
let double x = x * 2;;

let process = add_one >> double;; (* first add then double *)


(* custom types *)

type color = Red | Green | Blue;;

type shape =
    | Circle of float
    | Rectangle of float * float
    | Triangle of float * float * float;;

let area s =
    match s with
    | Circle r -> 3.14 *. r *. r
    | Rectangle (w, h) -> w *. h
    | Triangle (a, b, c) ->
        let s = (a +. b +. c) /. 2.0 in (* heron's formula *)
        sqrt(s *. (s -. a) *. (s -. b) *. (s -. c));;


(* record types *)

type person = {
    name: string;
    age: int;
    email: string;
}

let alice = { name = "Alice"; age = 30; email = "alice@example.com"};;
let birthday p = {p with age = p.age + 1};;


(* trees *)

type 'a tree = (* Tree<T> 'a, 'b === T *)
    | Empty
    | Node of 'a * 'a tree * 'a tree;;

let rec tree_size t =
    match t with
    | Empty -> 0
    | Node (_, left, right) -> 1 + tree_size left + tree_size right;;


(* tail recursion *)

(* non-tail recursive *)
let rec sum list =
    match list with
    | [] -> 0
    | head :: tail -> head + sum tail;;

(* tail recursive *)
let sum list =
    let rec aux acc list =
        match list with
        | [] -> acc
        | head :: tail -> aux (acc + head) tail
    in aux 0 list;;


(* polymorphism *)

type 'a option =
    | None
    | Some of 'a;;

(* problems *)

(* 6. Implement fold_right which processes a list from right to left *)
let rec fold_right fn list acc =
    match list with
    | [] -> acc
    | head :: tail -> fn head (fold_right fn tail acc);;

(* 7. Write a function that flattens a list of lists into a single list *)
(*let rec flatten a' list =;;*)

let rec flatten ll =
    match ll with
    | [] -> []
    | head :: tail -> head @ flatten tail;;

(* 8. Write functions:
    tree_map: Apply a function to every node
    tree_height: Find the height of the tree
    tree_sum: Sum all values in an int tree
*)

let rec tree_map fn t =
    match t with
    | Empty -> Empty
    | Node (head, left, right) -> Node (fn head, tree_map fn left, tree_map fn right);;

let rec tree_height t =
    match t with
    | Empty -> 0
    | Node (_, left, right) -> 1 + max (tree_height left) (tree_height right);;

let rec tree_sum t =
    match t with
    | Empty -> 0
    | Node (head, left, right) -> head + tree_sum left + tree_sum right;;

(* 9. implement: *)
(* map_option: applies function if Some, returns None otherwise *)
(* Example: map_option (fun x -> x * 2) (Some 5) returns Some 10 *)

let rec map_option fn o =
    match o with
    | None -> None
    | Some a-> Some (fn a);;

(* bind_option: chains optional computations *)
(* Example: bind_option (Some 5) (fun x -> if x > 0 then Some x else None) *)

let bind_option o fn =
    match o with
    | None -> None
    | Some a -> fn a;;

(* 10. implement: my_length, my_append, my_reverse *)

type 'a mylist =
  | Nil
  | Cons of 'a * 'a mylist;;

let rec my_lenght my =
    match my with
    | Nil -> 0
    | Cons (head, tail) -> 1 + my_lenght(tail);;

let my_append my x =
    match my with
    | Nil -> Cons (x, Nil)
    | Cons (head, tail) -> Cons (x, my);;

let rec my_reverse my =
    match my with
    | Nil -> Nil
    | Cons (head, tail) -> my_append (my_reverse tail) head;;
