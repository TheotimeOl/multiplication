(*Représentation en base k (à determiner) avec un tableau*)

let grands_nombres = int Array

(*nombre de bit par case*)
let base_b = 10
(*valeur de la base, borne sup de la valeur d'une case*)
let base = 1 lsl base_b
(*pour calculer la retenue durant la conversion*)
let mask = base -1

(*normaliser le nombres*)
let normalise i = 
    let n = ref (Array.length i) in
    while !n>0 && i.(!n) = 0 do
        decr n;
    done;
    Array.sub i 0 (!n+1)



