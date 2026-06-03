(*
module MLP_xor
open MathNet.Numerics.LinearAlgebra

(* Definição das funções úteis para o treinamento *)

let addToEachRow (matrix:Matrix<float>)(vector:Vector<float>) =
    let mutable result = matrix.Clone()
    for i = 0 to matrix.RowCount do
        result.SetRow(i, result.Row(i) + vector)
    result

let sigmoid x =
    1.0 / (1.0 + exp(-x))

let derivSigmoid x =
    sigmoid x * (1.0 - sigmoid x)

let erro obtido esperado =
    0.5 * (esperado - obtido) ** 2.0

let delta obt esp =
    (obt - esp) * derivSigmoid obt

let atualizar w ni d x =
    w - ni*d*x

let z w x = 
    w * x

let atualizarMatrix (w:Matrix<float>) ni (x:Matrix<float>) (d:Matrix<float>) =
    w - ni*x*d

let sigmoidMatrix (m:Matrix<float>) = m.Map(sigmoid)

let derivSigmoidMatrix (m:Matrix<float>) = m.Map(derivSigmoid)

let erroMatrix (obtido:Matrix<float>)(esperado:Matrix<float>) =
    let m = esperado - obtido
    m.Map(fun x -> x ** 2.0) * 0.5

let derivErroMatrix (obtido:Matrix<float>)(esperado:Matrix<float>) =
    esperado - obtido

let deltaMatrix (obtido:Matrix<float>)(esperado:Matrix<float>)(m:Matrix<float>) =
    (derivErroMatrix obtido esperado) * derivSigmoidMatrix m

(* Nas linhas abaixo começa o nosso treinamento.

   Configuração dos dados de entrada e pesos: *)

let mutable pesos1 = matrix [[ 0.1 ; -0.2]
                             [ 0.3 ;  0.4]
                             [-0.1 ;  0.2]]

let mutable pesos2 = matrix [[ 0.05]
                             [ 0.1]
                             [-0.1]]

let entrada1 = matrix [[0.0 ; 1.0 ; 1.0]]
let entrada2 = matrix [[1.0 ; 0.0 ; 1.0]]
let entrada3 = matrix [[1.0 ; 1.0 ; 1.0]]
let entrada4 = matrix [[0.0 ; 0.0 ; 1.0]]

let vcorretos = matrix [[1.0 ; 1.0 ; 0.0 ; 0.0]]

let entradas = [|entrada1 ; entrada2 ; entrada3; entrada4|]

//let treinar p1 p2 m e =
//    let column = matrix [[1.0]]
//    let h = z p1 m
//    let s = sigmoidMatrix(z)
//    let sf = s.Append(column)
//    let saída = z p2 sf |> sigmoidMatrix
//    let final = saída.At(0,0)
//    let delta0 = delta final e

*)