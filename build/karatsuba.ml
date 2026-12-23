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

(*Algo karatsuba:*)
let next_pow2 n =
  let p = ref 1 in
  while !p < n do
    p := !p lsl 1
  done;
  !p

(* ajoute le pading à a pour que il contienne len chiffres*)
let pad_to len a =
  let res = Array.make len 0 in
  let n = min len (Array.length a) in
  Array.blit a 0 res 0 n; (*recopie dans res à partir de l'indice 0 tout ce qu'il à a dans a *)
  res

(*Somme a et b, sans préter attention à la base car c'est réglé aprés*)
let add_signed a b =
  let la = Array.length a in 
  let lb = Array.length b in
  let n = max la lb in
  let res = Array.make n 0 in
  for i = 0 to n - 1 do
    let va = if i < la then a.(i) else 0 in
    let vb = if i < lb then b.(i) else 0 in
    res.(i) <- va + vb
  done;
  res

(*Soustrait a et b, sans préter attention à la base car c'est réglé aprés*)
let sub_signed a b =
  let la = Array.length a and lb = Array.length b in
  let n = max la lb in
  let res = Array.make n 0 in
  for i = 0 to n - 1 do
    let va = if i < la then a.(i) else 0 in
    let vb = if i < lb then b.(i) else 0 in
    res.(i) <- va - vb
  done;
  res

(*acc + term * base^shift, pour reconstituer la somme de karatsuba*)
let shift_add acc term shift =
  let lt = Array.length term in
  let need = shift + lt in
  let res =
    if Array.length acc >= need then Array.copy acc
    else pad_to need acc
  in
  for i = 0 to lt - 1 do
    res.(i + shift) <- res.(i + shift) + term.(i)
  done;
  res

(*propage les retenues à la fin*)
let propager_retenues a =
  let n = Array.length a in
  let res = Array.copy a in
  let carry = ref 0 in
  for i = 0 to n - 1 do
    let v = res.(i) + !carry in
    let q =
      if v >= 0 then v / base
      else -((-v + base - 1) / base)
    in
    let r = v - q * base in
    res.(i) <- r;
    carry := q
  done;
  if !carry = 0 then normalise res (*Si il reste encore un reste au bout du tableau*)
  else
    let extra = ref [] in
    let c = ref !carry in
    while !c <> 0 do
      let q =
        if !c >= 0 then !c / base
        else -((!c * -1 + base - 1) / base)
      in
      let r = !c - q * base in
      extra := r :: !extra;
      c := q
    done;
    let ext_arr = Array.of_list (List.rev !extra) in
    let out = Array.make (n + Array.length ext_arr) 0 in
    Array.blit res 0 out 0 n;
    Array.blit ext_arr 0 out n (Array.length ext_arr);
    normalise out

(**)
let split_half a =
  let n = Array.length a in
  let m = n / 2 in
  let lo = Array.sub a 0 m in
  let hi = Array.sub a m (n - m) in
  (lo, hi)

(*multiplication naive si on est sous un certains seuil, comme pour schonhage*)
let mult_naive a b =
  let res = Array.make (Array.length a + Array.length b) 0 in
  Array.iteri (fun i x ->
    Array.iteri (fun j y -> res.(i + j) <- res.(i + j) + x * y) b) a;
  res

(*z_1 = (a_0+a_1)(b_0+b_1) - z_2 - z_0, sans faire attention aux retenues*)
let rec karatsuba_raw a b =
  let n = Array.length a in
  if n <= 64 then
      mult_naive a b
  else
    let m = n / 2 in
    let a0, a1 = split_half a in
    let b0, b1 = split_half b in
    let z0 = karatsuba_raw a0 b0 in
    let z2 = karatsuba_raw a1 b1 in
    let sa = add_signed a0 a1 in
    let sb = add_signed b0 b1 in
    let k = max (Array.length sa) (Array.length sb) in
    let k2 = next_pow2 k in
    let z1_sum = karatsuba_raw (pad_to k2 sa) (pad_to k2 sb) in
    let z1 = sub_signed (sub_signed z1_sum z2) z0 in
    let acc = shift_add [||] z0 0 in
    let acc = shift_add acc z1 m in
    shift_add acc z2 (2 * m)

let karatsuba a b =
  let na = normalise a and nb = normalise b in
  let len = next_pow2 (max (Array.length na) (Array.length nb)) in
  let pa = pad_to len na in
  let pb = pad_to len nb in
  propager_retenues (karatsuba_raw pa pb)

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
  karatsuba ba bb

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
  let res = ref (karatsuba a b) and reps = ref 1 in
  while Sys.time () -. t0 < 0.5 do
    res := karatsuba a b;
    incr reps
  done;
  let t = (Sys.time () -. t0) /. float !reps in
  (*empreinte du résultat, sans les zéros de tête*)
  let l = ref (Array.length !res) in
  while !l > 1 && (!res).(!l - 1) = 0 do decr l done;
  let h = Digest.to_hex (Digest.string (Marshal.to_string (Array.sub !res 0 !l) [])) in
  Printf.printf "%.9f %s" t h
