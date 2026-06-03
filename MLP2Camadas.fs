(*
module MLP2Camadas

let sigmoid x =
    1.0 / (1.0 + exp(-x))

let derivSigmoid x =
    sigmoid x * (1.0 - sigmoid x)

let erro obtido esperado =
    0.5 * (esperado - obtido) ** 2.0

let delta obt esp =
    (obt - esp) * derivSigmoid obt

let valorAtualizar w ni d x =
    w - ni*d*x

let z w x = 
    Array.map2(fun w x -> w * x) w x

let s x =
    Array.map(fun x -> sigmoid x)

let mutable h1 = [| 0.1 ; 0.3 ; -0.1 |] // peso 1; peso 2; viés
let mutable h2 = [| 0.2 ; 0.4 ; 0.2 |]
let mutable f  = [| 0.05 ; 0.1 ; -0.1 |]

let entrada =[| [| 0.0 ; 1.0 ; 1.0 |] // valor 1 ; valor 2; peso do viés
                [| 1.0 ; 0.0 ; 1.0 |]
                [| 1.0 ; 1.0 ; 1.0 |]
                [| 0.0 ; 0.0 ; 1.0 |]
             |]

let esperados = [| 1.0 ; 1.0 ; 0.0; 0.0 |]

let f1 entradas pesos =
    let mutable final = [||]
    for i in entradas do
    //    let tmp = Array.map2(fun x y -> x * y) i pesos
    //    final <- Array.append final [| Array.sum tmp |] 
        let tmp = Array.fold2(fun acc x y -> acc + (x * y)) 0.0 i pesos
        final <- Array.append final [| tmp |]
    Array.map(sigmoid) final

let f2 entrada pesos1 pesos2 =
    let resultados_h1 = f1 entrada pesos1
    let resultados_h2 = f1 entrada pesos2
    (resultados_h1 , resultados_h2)



let f3 entrada pesos1 pesos2 pesos3 =
    let resultado = f2 entrada pesos1 pesos2
    let first = fst resultado
    let second = snd resultado

    let mutable v = [||]
    let total = first.Length - 1
    for i = 0 to total do
        v <- Array.append v [| [|first[i];second[i];1.0|] |]
    
    //let resultadoFinal = f1 v f
    f1 v f
    //printfn "Resultado final: %A" resultadoFinal
    //let erro = Array.map2(fun x y -> erro x y) resultadoFinal esperados
    //printfn "Erro quadrático: %A" erro
    //resultadoFinal

let f4 r =
    printfn "valor recebido: %A" r
    let erro = Array.map2(fun x y -> erro x y) r esperados
    printfn "Erro quadrático: %A" erro
    let delta0 = Array.map2(fun x y -> delta x y) r esperados
    printfn "Delta 0: %A" delta0
    delta0

let f5 h1_ h2_ f_ (delta:float[]) =
    printfn "Valores antigos:"
    printfn "h1: %A" h1
    printfn "h2: %A" h2
    printfn "f: %A" f
    for i = 0 to 2 do
        h1 <- Array.map(fun x -> x + (-0.5 * delta[i] * x)) h1_
        h2 <- Array.map(fun x -> x + (-0.5 * delta[i] * x)) h2_
        f <- Array.map(fun x -> x + (-0.5 * delta[i] * x)) f_
    printfn "Novos valores:"
    printfn "h1: %A" h1
    printfn "h2: %A" h2
    printfn "f: %A" f


*)