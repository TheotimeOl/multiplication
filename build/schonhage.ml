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

(*Algo shonhage strassen*)
(*On découpe a et b en morceaux, vus comme les coefficients de deux polynômes,
  qu'on multiplie par NTT dans Z/(2^k+1)Z. Dans cet anneau, 2 est d'ordre 2k :
  multiplier par une racine de l'unité n'est qu'un décalage de bits.
  Un élément de l'anneau est un tableau de n+1 cases (k = n*base_b),
  de valeur comprise entre 0 et 2^k.*)

(*en dessous de ce nombre de cases, on multiplie naïvement*)
let seuil = 128

(*Somme a et b, sans préter attention à la base car c'est réglé aprés*)
let add_signed a b =
  let la = Array.length a and lb = Array.length b in
  Array.init (max la lb) (fun i ->
    (if i < la then a.(i) else 0) + (if i < lb then b.(i) else 0))

(*Soustrait a et b, sans préter attention à la base car c'est réglé aprés*)
let sub_signed a b =
  let la = Array.length a and lb = Array.length b in
  Array.init (max la lb) (fun i ->
    (if i < la then a.(i) else 0) - (if i < lb then b.(i) else 0))

(*propage les retenues sur place, la dernière case garde le reste (signé)*)
let propage_fixe a =
  let carry = ref 0 in
  let last = Array.length a - 1 in
  for i = 0 to last - 1 do
    let v = a.(i) + !carry in
    a.(i) <- v land mask;
    carry := v asr base_b (*division par base arrondie vers le bas*)
  done;
  a.(last) <- a.(last) + !carry

(*réduit x modulo 2^k+1, en utilisant 2^k = -1*)
let reduit n x =
  let r = Array.make (n + 1) 0 in
  Array.iteri (fun i v ->
    let j = i mod n in
    if (i / n) land 1 = 0 then r.(j) <- r.(j) + v
    else r.(j) <- r.(j) - v) x;
  propage_fixe r;
  let c = r.(n) in
  r.(n) <- 0;
  r.(0) <- r.(0) - c;
  propage_fixe r;
  if r.(n) < 0 then begin
    (*valeur négative : on ajoute 2^k+1*)
    r.(0) <- r.(0) + 1;
    r.(n) <- r.(n) + 1;
    propage_fixe r
  end else if r.(n) > 0 && Array.exists (( <> ) 0) (Array.sub r 0 n) then begin
    (*valeur supérieure à 2^k : on retire 2^k+1*)
    r.(0) <- r.(0) - 1;
    r.(n) <- r.(n) - 1;
    propage_fixe r
  end;
  r

(*x * 2^s modulo 2^k+1, avec 0 <= s < 2k*)
let decale n x s =
  let k = n * base_b in
  let signe, s = if s >= k then (-1, s - k) else (1, s) in
  let q = s / base_b and d = s mod base_b in
  let y = Array.make (Array.length x + q) 0 in
  Array.iteri (fun i v -> y.(i + q) <- signe * (v lsl d)) x;
  reduit n y

(*NTT sur place. La taille de t est une puissance de 2 qui divise 2k.
  La racine est 2^(2k/taille), ou son inverse si inverse = true*)
let ntt n t inverse =
  let taille = Array.length t in
  let ordre = 2 * n * base_b in
  (*permutation par inversion des bits*)
  let j = ref 0 in
  for i = 1 to taille - 1 do
    let bit = ref (taille lsr 1) in
    while !j land !bit <> 0 do
      j := !j lxor !bit;
      bit := !bit lsr 1
    done;
    j := !j lor !bit;
    if i < !j then begin
      let tmp = t.(i) in
      t.(i) <- t.(!j);
      t.(!j) <- tmp
    end
  done;
  (*papillons*)
  let len = ref 2 in
  while !len <= taille do
    let demi = !len / 2 in
    let pas = ordre / !len in
    for bloc = 0 to taille / !len - 1 do
      let debut = bloc * !len in
      for i = 0 to demi - 1 do
        let s = if inverse then (ordre - i * pas) mod ordre else i * pas in
        let u = t.(debut + i) in
        let v = decale n t.(debut + demi + i) s in
        t.(debut + i) <- reduit n (add_signed u v);
        t.(debut + demi + i) <- reduit n (sub_signed u v)
      done
    done;
    len := 2 * !len
  done

(*multiplication naive, pour les petites tailles, voir si ça fausse le test de performance*)
let mult_naive a b =
  let res = Array.make (Array.length a + Array.length b) 0 in
  Array.iteri (fun i x ->
    Array.iteri (fun j y -> res.(i + j) <- res.(i + j) + x * y) b) a;
  res

(*propage les retenues d'un nombre positif*)
let propager_retenues a =
  let res = Array.append a (Array.make 7 0) in
  propage_fixe res;
  normalise res

(*plus petit l tel que 2^l >= x*)
let log2_sup x =
  let l = ref 0 in
  while 1 lsl !l < x do incr l done;
  !l

let rec pgcd a b = if b = 0 then a else pgcd b (a mod b)

let rec schonhage_strassen a b =
  let a = normalise a and b = normalise b in
  let na = Array.length a and nb = Array.length b in
  if min na nb <= seuil then propager_retenues (mult_naive a b)
  else begin
    (*choix des paramètres*)
    let total = na + nb in
    let log_taille = (log2_sup total + 1) / 2 + 1 in
    let taille = 1 lsl log_taille in
    let m = (total + taille - 3) / (taille - 2) in (*cases par morceau*)
    (*k doit contenir un coefficient du produit, et être multiple
      de base_b et de taille/2*)
    let besoin = 2 * m * base_b + log_taille + 1 in
    let multiple = base_b / pgcd base_b (taille / 2) * (taille / 2) in
    let k = (besoin + multiple - 1) / multiple * multiple in
    let n = k / base_b in
    (*découpage en morceaux*)
    let decoupe x =
      Array.init taille (fun i ->
        let morceau = Array.make (n + 1) 0 in
        let debut = i * m in
        let longueur = min m (Array.length x - debut) in
        if longueur > 0 then Array.blit x debut morceau 0 longueur;
        morceau)
    in
    let ta = decoupe a and tb = decoupe b in
    ntt n ta false;
    ntt n tb false;
    let tc = Array.init taille (fun i -> mult_mod n ta.(i) tb.(i)) in
    ntt n tc true;
    (*division par taille = multiplication par 2^(2k - log_taille),
      puis recomposition avec les décalages*)
    let res = Array.make (taille * m + n + 1) 0 in
    Array.iteri (fun i c ->
      let c = decale n c (2 * k - log_taille) in
      Array.iteri (fun j v -> res.(i * m + j) <- res.(i * m + j) + v) c) tc;
    propager_retenues res
  end

(*produit modulo 2^k+1, récursif*)
and mult_mod n x y =
  let zero = [| 0 |] in
  (*x.(n) = 1 signifie x = 2^k = -1*)
  if x.(n) = 1 then reduit n (sub_signed zero y)
  else if y.(n) = 1 then reduit n (sub_signed zero x)
  else reduit n (schonhage_strassen (Array.sub x 0 n) (Array.sub y 0 n))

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
  schonhage_strassen ba bb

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
  let res = ref (schonhage_strassen a b) and reps = ref 1 in
  while Sys.time () -. t0 < 0.5 do
    res := schonhage_strassen a b;
    incr reps
  done;
  let t = (Sys.time () -. t0) /. float !reps in
  (*empreinte du résultat, sans les zéros de tête*)
  let l = ref (Array.length !res) in
  while !l > 1 && (!res).(!l - 1) = 0 do decr l done;
  let h = Digest.to_hex (Digest.string (Marshal.to_string (Array.sub !res 0 !l) [])) in
  Printf.printf "%.9f %s" t h
