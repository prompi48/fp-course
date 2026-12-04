let a= 10
let b= a + 10
a + b
//highligh (คลุมดำ) + alt&enter = run with fsi

let rate = 7;;
let addTax amount = amount + amount * rate / 100;;
let rate = 10;;
addTax 100;;// addTax use first rate because it call rate before the change
let addTax amount = amount + amount * rate / 100;;
addTax 100;;



let rate = 7
let addTax amount = amount + amount * rate / 100
let rate = 10
addTax 100

let totalCost unitPrice quantity = unitPrice * float quantity
let order = totalCost 19.5 4

let rec digitSum n =
    match n with
    | n when n < 10 -> n
    | n -> n % 10 + digitSum (n / 10)
digitSum 58635

let rec fib n =
    match n with
    | 0 -> 0
    | 1 -> 1
    | n -> fib (n - 1) + fib (n - 2)
1  fib 8->
2  fib 7+fib 6->
4  fib 6+fib 5+fib 5+fib 4->
8  fib 5+fib 4+fib 4+fib 3+fib 4+fib 3+fib 3+fib 2
16 fib 4+fib 3+fib 3+fib 2+fib 3+fib 2+fib 2+fib 1+fib 3+fib 2+fib 2+fib 1+fib 2+fib 1+fib 1+fib 0
32-5  fib 3+fib 2+fib 2+fib 1+fib 2+fib 1+fib 1+fib 0+fib 2+fib 1+fib 1+fib 0+fib 1+fib 0+1+fib 2+fib 1+fib 1+fib 0+fib 1+fib 0+1+fib 1+fib 0+1+1+1
2  fib 2+fib 1+fib 1+fib 0+fib 1+fib 0
1

let abosolute n =
    match n with
    | n when n < 0 -> -n
    | _ -> n
abosolute -99

let rec repeat (a: string) (n:int) =
    match n with
    | 0 -> ""
    | n -> a + repeat a (n-1)
repeat "D" 5

let rec binary n =
    match n with
    | 0 -> "0"
    | 1 -> "1"
    | n -> binary (n / 2) + string (n % 2)

let rec countdown n =
    match n with
    | 0 -> "liftoff"
    | n -> string n + " " + countdown (n - 2)
countdown 15

let rec countdown n =
    match n with
    | 0 -> "liftoff"
    | n -> string n + " " + countdown (n - 1)
countdown 15

let rec digitSum n =
    match n with
    | 0 -> 0
    | n -> n % 10 + digitSum(n / 10)
digitSum 5555

let g x y = x * y + 0.5
let weird x = failwith "no"
let apply f x = f x

let rec fib n =
    match n with
    | 0 -> 0
    | 1 -> 1
    | n -> fib (n - 1) + fib (n - 2)
fib 100

let rec repeat s n =
    match n with
    | 0 -> ""
    | n -> s + repeat s (n - 1)

let rec power x n =
    match n with
    | 0 -> 1.0
    | n -> x * power x (n - 1)

let add x y = x + y
let twice f x = f (f x)

let laugh = repeat "ha"
power 10.0
twice twice (add 1) 0