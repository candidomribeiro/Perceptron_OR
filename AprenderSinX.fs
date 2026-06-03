module AprenderSinX

type MeuPerceptron(w0, w1, w2) =
    member val BiasWeight = w0 with get, set
    member val Weight1 = w1 with get, set
    member val Weight2 = w2 with get, set

let h1 = new MeuPerceptron(0.1, 0.3, -0.1)
let h2 = new MeuPerceptron(0.2, 0.4, 0.2)
let output = new MeuPerceptron(0.05, 0.1, -0.1)

let sigmoid x = 1.0 / (1.0 + exp(-x))
let derivSigmoid x = 
    let s = sigmoid x
    s * (1.0 - s)

let forward (p: MeuPerceptron) bias x1 x2 =
    let net = p.BiasWeight * bias + p.Weight1 * x1 + p.Weight2 * x2
    let activation = sigmoid net
    (net, activation)

let treinar taxaAprendizagem x target =
    // Aqui usamos apenas uma entrada (x) e bias
    let (net_h1, out_h1) = forward h1 1.0 x 0.0
    let (net_h2, out_h2) = forward h2 1.0 x 0.0
    let (net_output, out_output) = forward output 1.0 out_h1 out_h2
    
    let error = 0.5 * (target - out_output) ** 2.0
    
    // Backpropagation
    let delta_output = (target - out_output) * derivSigmoid net_output
    let delta_h1 = delta_output * output.Weight1 * derivSigmoid net_h1
    let delta_h2 = delta_output * output.Weight2 * derivSigmoid net_h2
    
    // Atualizar pesos
    output.BiasWeight <- output.BiasWeight + taxaAprendizagem * delta_output * 1.0
    output.Weight1 <- output.Weight1 + taxaAprendizagem * delta_output * out_h1
    output.Weight2 <- output.Weight2 + taxaAprendizagem * delta_output * out_h2
    
    h1.BiasWeight <- h1.BiasWeight + taxaAprendizagem * delta_h1 * 1.0
    h1.Weight1 <- h1.Weight1 + taxaAprendizagem * delta_h1 * x
    h1.Weight2 <- h1.Weight2 + taxaAprendizagem * delta_h1 * 0.0
    
    h2.BiasWeight <- h2.BiasWeight + taxaAprendizagem * delta_h2 * 1.0
    h2.Weight1 <- h2.Weight1 + taxaAprendizagem * delta_h2 * x
    h2.Weight2 <- h2.Weight2 + taxaAprendizagem * delta_h2 * 0.0
    
    error

let treinarSin() =
    printfn "=== TREINANDO PARA APRENDER sin(x) ==="
    printfn "Intervalo: x ∈ [-π/2, π/2]"
    
    let taxaAprendizagem = 0.1
    let epocas = 10000
    
    // Gerar dados de treino
    let dadosTreino = 
        [| for i in -10 .. 10 do
            let x = float i * System.Math.PI / 20.0  // x ∈ [-π/2, π/2]
            let y = sin x
            (x, y) |]
    
    for epoca in 1..epocas do
        let mutable totalError = 0.0
        
        for (x, target) in dadosTreino do
            totalError <- totalError + treinar taxaAprendizagem x target
        
        if epoca % 1000 = 0 then
            printfn "Época %d - Erro médio: %.6f" epoca (totalError / float dadosTreino.Length)
    
    // Testar
    printfn "\n=== TESTE sin(x) ==="
    let testarPontos = [| -1.5; -1.0; -0.5; 0.0; 0.5; 1.0; 1.5 |]
    
    for x in testarPontos do
        let (_, out_h1) = forward h1 1.0 x 0.0
        let (_, out_h2) = forward h2 1.0 x 0.0
        let (_, predicao) = forward output 1.0 out_h1 out_h2
        let real = sin x
        printfn "sin(%.2f) = Rede: %.6f | Real: %.6f | Erro: %.6f" 
            x predicao real (abs(predicao - real))

//treinarSin()
