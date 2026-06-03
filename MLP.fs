module MLP

type MeuPerceptron(w0, w1, w2) =
    member val BiasWeight = w0 with get, set
    member val Weight1 = w1 with get, set
    member val Weight2 = w2 with get, set

let h1 = new MeuPerceptron(0.1, 0.3, -0.1)  // Neurônio oculto 1
let h2 = new MeuPerceptron(0.2, 0.4, 0.2)   // Neurônio oculto 2
let output = new MeuPerceptron(0.05, 0.1, -0.1)  // Neurônio de saída

let sigmoid x =
    1.0 / (1.0 + exp(-x))

let derivSigmoid x =
    let s = sigmoid x
    s * (1.0 - s)

let forward (p: MeuPerceptron) bias x1 x2 =
    let net = p.BiasWeight * bias + p.Weight1 * x1 + p.Weight2 * x2
    let activation = sigmoid net
    (net, activation)

let treinar taxaAprendizagem x1 x2 target =
    // Forward propagation para camada oculta
    let (net_h1, out_h1) = forward h1 1.0 x1 x2
    let (net_h2, out_h2) = forward h2 1.0 x1 x2
    
    // Forward propagation para camada de saída
    let (net_output, out_output) = forward output 1.0 out_h1 out_h2
    
    // Cálculo do erro
    let error = 0.5 * (target - out_output) ** 2.0
//    printfn "Entradas: [%A, %A] | Saída: %.3f | Esperado: %A | Erro: %.4f" x1 x2 out_output target error
    
    // Backpropagation
    // Delta para neurônio de saída
    let delta_output = (target - out_output) * derivSigmoid net_output
    
    // Deltas para neurônios ocultos (usando a regra da cadeia)
    let delta_h1 = delta_output * output.Weight1 * derivSigmoid net_h1
    let delta_h2 = delta_output * output.Weight2 * derivSigmoid net_h2
    
    // Atualizar pesos do neurônio de saída
    output.BiasWeight <- output.BiasWeight + taxaAprendizagem * delta_output * 1.0
    output.Weight1 <- output.Weight1 + taxaAprendizagem * delta_output * out_h1
    output.Weight2 <- output.Weight2 + taxaAprendizagem * delta_output * out_h2
    
    // Atualizar pesos dos neurônios ocultos
    h1.BiasWeight <- h1.BiasWeight + taxaAprendizagem * delta_h1 * 1.0
    h1.Weight1 <- h1.Weight1 + taxaAprendizagem * delta_h1 * x1
    h1.Weight2 <- h1.Weight2 + taxaAprendizagem * delta_h1 * x2
    
    h2.BiasWeight <- h2.BiasWeight + taxaAprendizagem * delta_h2 * 1.0
    h2.Weight1 <- h2.Weight1 + taxaAprendizagem * delta_h2 * x1
    h2.Weight2 <- h2.Weight2 + taxaAprendizagem * delta_h2 * x2
    
    error

let executarTreinamento() =
    printfn "=== TREINANDO MLP PARA PORTA XOR ==="
    printfn "Pesos iniciais h1: bias=%.3f, w1=%.3f, w2=%.3f" h1.BiasWeight h1.Weight1 h1.Weight2
    printfn "Pesos iniciais h2: bias=%.3f, w1=%.3f, w2=%.3f" h2.BiasWeight h2.Weight1 h2.Weight2
    printfn "Pesos iniciais output: bias=%.3f, w1=%.3f, w2=%.3f" output.BiasWeight output.Weight1 output.Weight2
    printfn ""
    
    let taxaAprendizagem = 0.5  // Taxa maior para XOR
    let epocas = 10000
    
    for epoca in 1..epocas do
        let mutable totalError = 0.0
        
        // Tabela verdade da porta XOR
        totalError <- totalError + treinar taxaAprendizagem 0.0 0.0 0.0
        totalError <- totalError + treinar taxaAprendizagem 0.0 1.0 1.0
        totalError <- totalError + treinar taxaAprendizagem 1.0 0.0 1.0
        totalError <- totalError + treinar taxaAprendizagem 1.0 1.0 0.0
        
        if epoca % 1000 = 0 then
            printfn "Época %d - Erro médio: %.6f" epoca (totalError / 4.0)

    // Testar após treinamento
    printfn "\n=== TESTE APÓS TREINAMENTO ==="
    let testar x1 x2 =
        let (_, out_h1) = forward h1 1.0 x1 x2
        let (_, out_h2) = forward h2 1.0 x1 x2
        let (_, output) = forward output 1.0 out_h1 out_h2
        printfn "Entrada [%A, %A] -> Saída: %.3f (Arredondado: %d)" x1 x2 output (if output > 0.5 then 1 else 0)
    
    testar 0.0 0.0
    testar 0.0 1.0
    testar 1.0 0.0
    testar 1.0 1.0

