(*Représentation en base k (à determiner) avec un tableau*)
type grands_nombres = int array

(*nombre de bit par case*)
let base_b = 10
(*valeur de la base, borne sup de la valeur d'une case*)
let base = 1 lsl base_b
(*pour calculer la retenue durant la conversion*)
let mask = base -1

(*normaliser le nombres*)
let normalise i =
  let len = Array.length i in
  if len = 0 then [| 0 |]
  else
    let n = ref (len - 1) in
    while !n > 0 && i.(!n) = 0 do
      decr n
    done;
    Array.sub i 0 (!n + 1)

(*Algo naif:*)
let naif a b =
  let na = Array.length a in
  let nb = Array.length b in
  let res = Array.make (na + nb) 0 in
  for i = 0 to na - 1 do
    let ai = a.(i) in
    if ai <> 0 then begin
      let acc = ref 0 in
      for j = 0 to nb - 1 do
        let prod = ai * b.(j) + res.(i + j) + !acc in
        res.(i + j) <- prod land mask;
        acc := prod lsr base_b
      done;
      res.(i + nb) <- res.(i + nb) + !acc
    end
  done;
  normalise res

(*Conversions et affichage*)


let string_of_grandnombre a =
  let digits = ref [] in
  let cur = Array.copy a in
  let is_zero arr =
    let i = ref (Array.length arr - 1) in
    while !i > 0 && arr.(!i) = 0 do
      decr i
    done;
    !i = 0 && arr.(0) = 0
  in
  if is_zero cur then "0"
  else begin
    while not (is_zero cur) do
      let rem = ref 0 in
      for i = Array.length cur - 1 downto 0 do
        let v = !rem * base + cur.(i) in
        cur.(i) <- v / 10;
        rem := v mod 10
      done;
      digits := Char.chr (Char.code '0' + !rem) :: !digits
    done;
    String.of_seq (List.to_seq !digits)
  end

let is_zero_arr arr =
  let i = ref (Array.length arr - 1) in
  while !i > 0 && arr.(!i) = 0 do
    decr i
  done;
  !i = 0 && arr.(0) = 0

let grandnombre_of_string s =
  let len = String.length s in
  if len = 0 then failwith "chaine vide";
  let start =
    if s.[0] = '-' then failwith "negatif"
    else if s.[0] = '+' then 1
    else 0
  in
  let digits = Array.init (len - start) (fun k ->
    let c = s.[start + k] in
    if c < '0' || c > '9' then failwith "chiffre invalide";
    Char.code c - Char.code '0'
  ) in
  let rec all_zero k = k = Array.length digits || (digits.(k) = 0 && all_zero (k + 1)) in
  if all_zero 0 then [| 0 |]
  else
    let limbs = ref [] in
    while not (all_zero 0) do
      let rem = ref 0 in
      for k = 0 to Array.length digits - 1 do
        let v = !rem * 10 + digits.(k) in
        digits.(k) <- v / base;
        rem := v mod base
      done;
      limbs := !rem :: !limbs
    done;
    Array.of_list (List.rev !limbs)

let mult_str_to_grandnombre sa sb =
  let ba = grandnombre_of_string sa in
  let bb = grandnombre_of_string sb in
  naif ba bb

let print_grandnombre a =
    print_endline (string_of_grandnombre a)  



(*mesure*)
let () =
  let n = int_of_string Sys.argv.(1) in
  Random.init n; (*mêmes nombres pour tous les algos*)
  let gen () = Array.init n (fun i ->
    if i = n - 1 then 1 + Random.int (base - 1) else Random.int base) in
  let a = gen () and b = gen () in
  let t0 = Sys.time () in
  let res = ref (naif a b) and reps = ref 1 in
  while Sys.time () -. t0 < 0.5 do
    res := naif a b;
    incr reps
  done;
  let t = (Sys.time () -. t0) /. float !reps in
  (*empreinte du résultat, sans les zéros de tête*)
  let l = ref (Array.length !res) in
  while !l > 1 && (!res).(!l - 1) = 0 do decr l done;
  let h = Digest.to_hex (Digest.string (Marshal.to_string (Array.sub !res 0 !l) [])) in
  Printf.printf "%.9f %s" t h
