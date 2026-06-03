module _or

type MeuPerceptron(w0, w1, w2) =
    member val A = w0 with get, set
    member val B = w1 with get, set
    member val C = w2 with get, set

let p = new MeuPerceptron(0.2, -0.1, 0.3)

// Função degrau com valores de saída 0 e 1
let fi f =
    let x = 
        match f with
        | f when f >= 0.0 -> 1
        | _ -> 0
    x

let z (x:MeuPerceptron) bias x1 x2 =
    x.A*bias + x.B*x1 + x.C*x2

let erro esperado obtido =
    esperado - obtido

let atualizar (x:MeuPerceptron) (learnRate:float) err bias x1 x2 =
    x.A <- x.A + learnRate * err * bias
    x.B <- x.B + learnRate * err * x1
    x.C <- x.C + learnRate * err * x2
    printfn "w0 = %.3f, w1 = %.3f, w2 = %.3f" x.A x.B x.C

let treinar (x:MeuPerceptron) taxaAprendizagem bias y1 y2 esp =
    let net = z x bias y1 y2  // Saída líquida (antes da ativação)
    let obt = fi net          // Saída após função de ativação
    printfn "Entradas: bias=%A, x1=%A, x2=%A | Net=%.3f | Obtido=%A | Esperado=%A" bias y1 y2 net obt esp
    let er = erro esp obt
    printfn "Erro = %A" er
    
    // CORREÇÃO: Passar as entradas corretas para atualização
    if er <> 0 then
        atualizar x taxaAprendizagem er bias y1 y2
    printfn ""

let executarPerceptron(x:MeuPerceptron) =
    printfn "=== TREINANDO PERCEPTRON PARA PORTA OR ==="
    printfn "Pesos iniciais: w0=%.3f, w1=%.3f, w2=%.3f" x.A x.B x.C
    printfn ""
    
    for i in 1..6 do  // Aumentei para ver convergência
        printfn "Época %A" i
        printfn "----------------"
        
        // Tabela verdade da porta OR
        // bias, x1, x2, esperado
        treinar x 0.1 1.0 0.0 0.0 0  // 0 OR 0 = 0
        treinar x 0.1 1.0 0.0 1.0 1  // 0 OR 1 = 1
        treinar x 0.1 1.0 1.0 0.0 1  // 1 OR 0 = 1
        treinar x 0.1 1.0 1.0 1.0 1  // 1 OR 1 = 1
        
        printfn ""

executarPerceptron p

// Teste final
printfn "\n=== TESTE FINAL ==="
printfn "Testando porta OR:"
printfn "0 OR 0 = %d" (z p 1.0 0.0 0.0 |> fi)
printfn "0 OR 1 = %d" (z p 1.0 0.0 1.0 |> fi)
printfn "1 OR 0 = %d" (z p 1.0 1.0 0.0 |> fi)
printfn "1 OR 1 = %d" (z p 1.0 1.0 1.0 |> fi)

printfn "\nOs pesos foram: %A , %A , %A" p.A p.B p.C

