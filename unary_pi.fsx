#load "unary.fs"
open Unary

let one   = fs "1"
let two   = fs "11"
let four  = fs "1111"
let zero  = fs ""
let limit = fs "11111111"

let mutable switch = one
let mutable pi = zero

let rec loop i =
    let cmp = compareUnits i.Num limit.Num
    if isLess cmp then

        let denom = two * i + one
        let term = four / denom
        
        if switch = one then
            pi <- simplify (pi + term)
            switch <- zero
        else
            pi <- simplify (pi - term)
            switch <- one

        loop (i + one)

let sw = System.Diagnostics.Stopwatch.StartNew()
loop zero
sw.Stop()
printfn "Time: %d ms" sw.ElapsedMilliseconds

let sw1 = System.Diagnostics.Stopwatch.StartNew()
// save "pi.txt" pi
saveCompressed "pi_com.txt" pi
sw1.Stop()
printfn "Time saving: %d ms" sw1.ElapsedMilliseconds

// let sw2 = System.Diagnostics.Stopwatch.StartNew()
// printfn "π ≈ %s" (show pi)
// sw2.Stop()
// printfn "Time print pi: %d ms" sw2.ElapsedMilliseconds

let sw3 = System.Diagnostics.Stopwatch.StartNew()
printDecimal pi
sw3.Stop()
printfn "Time printDecimal: %d ms" sw3.ElapsedMilliseconds