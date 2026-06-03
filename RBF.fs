module RBF

open MathNet.Numerics.LinearAlgebra

type MinhasMatrizes(g0:Matrix<float>, w0:Matrix<float>) =
    member val G = g0 with get, set
    member val w = w0 with get, set

let mMatrizes = new MinhasMatrizes(Matrix.Build.Dense(4,3), 
                                   Matrix.Build.Dense(3,1))

let x  = matrix [| [|1.0 ; 1.0|]
                   [|0.0 ; 1.0|] 
                   [|0.0 ; 0.0|]
                   [|1.0 ; 0.0|] |]

let d  = matrix [| [| 0.0; 1.0; 0.0; 1.0 |] |]  // XOR
//let d  = matrix [| [| 1.0; 0.0; 0.0; 0.0 |] |] // AND
//let d  = matrix [| [| 0.0; 1.0; 1.0; 1.0 |] |] // NAND
//let d  = matrix [| [| 1.0; 1.0; 0.0; 1.0 |] |] // OR
//let d  = matrix [| [| 0.0; 0.0; 1.0; 0.0 |] |] // NOR
//let d  = matrix [| [| 1.0; 0.0; 1.0; 0.0 |] |] // XNOR

let t1 = vector [|1.0 ; 1.0 |]
let t2 = vector [|0.0 ; 0.0 |]

let e (x:float) = exp -(x**2.0)

let calculaMatrixG (m:Matrix<float>)(t1:Vector<float>)(t2:Vector<float>) =
    let mutable G = Matrix.Build.Dense(4, 3, 1.0)
    let rc = m.RowCount - 1
    for i = 0 to rc do
        let row = m.Row(i)
        let vec = Vector.norm(row - t1)
        let vec2 = Vector.norm(row - t2)
        let r1 = e vec
        let r2 = e vec2
        G.At(i, 0, r1)
        G.At(i, 1, r2)
    G


let treinar() = 
    mMatrizes.G <- calculaMatrixG x t1 t2
    let psdInv = mMatrizes.G.PseudoInverse()
    let dt = d.Transpose()
    mMatrizes.w <- psdInv * dt
    printfn "matriz G\n%A " mMatrizes.G
    printfn "pseudo inversa\n%A " psdInv 
    printfn "matriz d transposta\n%A" dt
    printfn "matriz w\n%A" mMatrizes.w

let avaliar() =
    mMatrizes.G * mMatrizes.w

let retificar (m:Matrix<float>) =
    let retifica x =
        let r = match x with
                | x when x < 0.5 -> 0.0
                | _ -> 1.0
        r
    m.Map(fun x -> retifica x)

// No arquivo Program.fs adicionar as seguintes linhas:

(*

open RBF

treinar()
let resultado = avaliar()
let resultadoRetificado = retificar resultado

printfn "Teste final:\n%A" resultado
printfn "Resultado retificado:\n%A" resultadoRetificado

*)