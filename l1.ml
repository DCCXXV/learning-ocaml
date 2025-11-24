(* lesson *)

let x = 42;;
let y = 3.14;;
let name = "Alice";;
let flag = true;;

let square x = x * x;;

let add x y = x + y;;

let double = fun x -> x * 2;;

let greet(name: string) : string =
    "Hello, " ^ name;;

let describe_number n =
    match n with
    | 0 -> "zero"
    | 1 -> "one"
    | _ -> "many";;

let nums = [1; 2; 3; 4];;

let more = 0 :: nums;;

let combined = [1; 2] @ [3; 4];;

let rec sum list =
    match list with
    | [] -> 0
    | head :: tail -> head + sum tail;;


let pair = (10, "hello")
let (x, y) = pair;;

let find_even n =
    if n mod 2 = 0 then Some n
    else None;;

let rec factorial n =
    if n <= 1 then 1
    else n * factorial (n-1);;

(* problems *)

(* 1. Write a recursive function length that returns the length of a list *)

let rec lenght list =
    match list with
    | [] -> 0
    | head :: tails -> 1 + lenght tails;;

(* 2. Write a function reverse that reverses a list *)

let rec reverse list =
    match list with
    | [] -> []
    | head :: tails -> reverse tails @ [head];;

(* 3. Write a function filter_positive that keeps only positive numbers from a list *)

let rec filter_positive list =
    match list with
    | [] -> []
    | head :: tails -> if head >= 0 then head :: filter_positive tails else filter_positive tails;;

(* 4. Write a recursive function fib that computes the nth Fibonacci number. *)

let rec fib n =
    match n with
    | 0 -> 0
    | 1 -> 1
    | _ -> fib (n-1) + fib (n-2);; (* fib n-1  --->  fib (n) - 1  !!*)

(* 5. Implement your own map function that applies a function to each element of a list *)

let rec map fn list =
    match list with
    | [] -> []
    | head :: tails -> fn(head) :: map fn tails;;
