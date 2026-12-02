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