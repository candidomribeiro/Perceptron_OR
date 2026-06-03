module SVM

open MathNet.Numerics
open MathNet.Numerics.LinearAlgebra

let pontos = matrix [|[|2.0 ; 3.0|]
                      [|3.0 ; 2.0|]
                      [|1.0 ; 1.0|]
                      [|2.0 ; 1.0|]|]

let restrição = vector [|1.0 ; 1.0 ; -1.0 ; -1.0|]

let m = matrix [| [|1.0|]
                  [|1.0|]
                  [|-1.0|]
                  [|-1.0|] |]

let c = m.Append m

let coluna = Matrix<float>.Build.Dense(4, 1, 1.0)
let vec = vector [|1.0 ; 0.0 ; 1.0 ; 1.0|]

let hadamard (a:Matrix<float>)(b:Matrix<float>) =
    let g p s = p * s
    a.Map2(g, b)

let matrizDosCoeficientes(x:Matrix<float>) =
    let matrizDosPontos = hadamard c x
    matrizDosPontos * matrizDosPontos.Transpose()

let substituirLinha(a:Matrix<float>)(v:Vector<float>) l =
    a.SetRow(l, v)
    a

let substituirLinha2(a:Matrix<float>)(v:float[]) l =
    a.SetRow(l, v)
    a

//let A = matrix  [[ 3.0; 4.0; -1.0; 0.0 ]
//                 [ 4.0; 5.0; 0.0; -1.0 ]
//                 [ 5.0; 6.0; 0.0; 0.0; ]
//                 [ 6.0; 7.0; 0.0; 0.0 ]]

//let b = vector [| 0.0; 0.0; 20.0; 0.0 |]
//let col = vector [| 1.0; 1.0; 0.0; 1.0 |]
//let x = A.Solve(b) // -140; 120; 60; 40

let calcular() =
    //printfn "solução do exemplo:\n%A" x
    let r = matrizDosCoeficientes pontos
    let s = substituirLinha r restrição 2
    let sc = substituirLinha2 coluna  [|0.0|] 2
    printfn "Matriz s:%A" s
    printfn "Matriz sc:%A" sc
    //let mt = r.Stack restrição
    //printfn "Matriz mt %A" mt
    //let matrizTriangular = s.LU()
    // printfn "Matriz triangular superior %A" matrizTriangular.U
    // printfn "Matriz triangular inferior %A" matrizTriangular.L
    // printfn "Matriz das constantes %A" coluna
    printfn "A matriz dos coeficientes é:%A" r
    printfn "A matriz coluna é:%A" coluna    
    let resultado = s.Solve sc
    //let resultado = A.Solve b
    //printfn "C:\n%A" c
    
    printfn "O resultado do sistema linear é:%A" resultado