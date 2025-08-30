module Unary

type Sign = Positive | Negative

type Unary = {
    Sign: Sign
    Num: unit list
    Den: unit list
}

let rec buildUnits n =
    if n <= 0 then [] else () :: buildUnits (n - 1)

let rec stringToUnits (s: string) =
    if s = "" then [] 
    else match s.[0] with
         | '1' -> () :: stringToUnits s.[1..]
         | _   -> stringToUnits s.[1..]

let fs (s: string) =
    let s = s.Trim()
    let numStr, denStr =
        if s.Contains "/" then
            let parts = s.Split '/'
            parts.[0], parts.[1]
        else s, "1"
    let sign, cleanNum =
        if numStr.StartsWith "-" then Negative, numStr.Substring(1)
        else Positive, numStr
    {
        Sign = sign
        Num = stringToUnits cleanNum
        Den = stringToUnits denStr
    }

let showUnits units =
    let rec loop u acc =
        match u with
        | [] -> acc
        | _::t -> loop t (acc + "1")
    loop units ""


let show x =
    let numStr =
        match x.Sign with
        | Positive -> showUnits x.Num
        | Negative -> "-" + showUnits x.Num
    if x.Den = buildUnits 1 then
        numStr
    else
        numStr + "/" + showUnits x.Den

let save (filename: string) (u: Unary) =
    System.IO.File.WriteAllText(filename, show u)


let countUnits units =
    let rec loop lst acc =
        match lst with
        | [] -> acc
        | _::tail -> loop tail (acc + 1)
    loop units 0

let saveCompressed filename u =
    let n = countUnits u.Num
    let m = countUnits u.Den
    let s = sprintf "%d/%d" n m
    System.IO.File.WriteAllText(filename, s)


let printDecimal u =
    let n = float (countUnits u.Num)
    let d = float (countUnits u.Den)
    let v = n / d
    let result = if u.Sign = Negative then -v else v
    printfn "%f" result



let rec compareUnits u1 u2 =
    match u1, u2 with
    | [], [] -> fs "0"
    | [], _  -> fs "-1"
    | _, []  -> fs "1"
    | _::t1, _::t2 -> compareUnits t1 t2

let isZero cmp = cmp = fs "0"
let isLess cmp = cmp = fs "-1"
let isGreater cmp = cmp = fs "1"

let addUnits u1 u2 = u1 @ u2

let rec subtractUnits u1 u2 =
    match u1, u2 with
    | us, [] -> us
    | [], _  -> []
    | _::t1, _::t2 -> subtractUnits t1 t2

let multiplyUnits u1 u2 =
    let rec loop acc lst =
        match lst with
        | [] -> acc
        | _::t -> loop (acc @ u1) t
    loop [] u2

let negate u = { u with Sign = if u.Sign = Positive then Negative else Positive }

let add a b =
    let aN = { Sign = a.Sign; Num = multiplyUnits a.Num b.Den; Den = buildUnits 1 }
    let bN = { Sign = b.Sign; Num = multiplyUnits b.Num a.Den; Den = buildUnits 1 }
    let cmp = compareUnits aN.Num bN.Num
    let newNum =
        if aN.Sign = bN.Sign then
            { Sign = aN.Sign; Num = addUnits aN.Num bN.Num; Den = buildUnits 1 }
        elif isZero cmp then
            { Sign = Positive; Num = []; Den = buildUnits 1 }
        elif isGreater cmp then
            { Sign = aN.Sign; Num = subtractUnits aN.Num bN.Num; Den = buildUnits 1 }
        else
            { Sign = bN.Sign; Num = subtractUnits bN.Num aN.Num; Den = buildUnits 1 }
    {
        Sign = newNum.Sign
        Num = newNum.Num
        Den = multiplyUnits a.Den b.Den
    }

let subtract a b = add a (negate b)

let multiply a b =
    {
        Sign = if a.Sign = b.Sign then Positive else Negative
        Num = multiplyUnits a.Num b.Num
        Den = multiplyUnits a.Den b.Den
    }

let gcdUnits a b =
    let rec loop a b =
        match a, b with
        | [], _ -> b
        | _, [] -> a
        | _ ->
            let cmp = compareUnits a b
            if isZero cmp then a
            elif isGreater cmp then loop (subtractUnits a b) b
            else loop a (subtractUnits b a)
    loop a b

let divUnits dividend divisor =
    let rec loop dividend acc =
        if isLess (compareUnits dividend divisor) then List.rev acc
        else loop (subtractUnits dividend divisor) ( () :: acc )
    loop dividend []

let simplify u =
    let g = gcdUnits u.Num u.Den
    {
        u with
            Num = divUnits u.Num g
            Den = divUnits u.Den g
    }

let divide a b =
    {
        Sign = if a.Sign = b.Sign then Positive else Negative
        Num = multiplyUnits a.Num b.Den
        Den = multiplyUnits a.Den b.Num
    }

let inline ( + ) a b = add a b
let inline ( - ) a b = subtract a b
let inline ( * ) a b = multiply a b
let inline ( / ) a b = divide a b

let (==) a b = a = b

//let (==) a b = a = b

// let a     = fromInt 3
// let b     = fromInt 2
// let c     = fromInt 6
// let zero  = fromInt 0

// let sum    = a + b
// let diff1  = a - b
// let diff2  = b - a
// let prod   = a * b
// let divRes = c / b
// let negA   = zero - a

// printfn "a = %s"             (show a)
// printfn "b = %s"             (show b)
// printfn "c = %s"             (show c)
// printfn "zero = %s"          (show zero)
// printfn "a + b = %s"         (show sum)
// printfn "a - b = %s"         (show diff1)
// printfn "b - a = %s"         (show diff2)
// printfn "a * b = %s"         (show prod)
// printfn "c / b = %s"         (show divRes)
// printfn "-a = %s"            (show negA)