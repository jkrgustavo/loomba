type term =
    | Var of string
    | Fun of string * term
    | App of term * term

let rec format_expr = function
    | Var name -> name
    | Fun (param, body) -> Printf.sprintf "\\%s.%s" param (format_expr body) 
    | App (lhs, rhs) -> Printf.sprintf "(%s) %s" (format_expr lhs) (format_expr rhs)
;;

let print_expr e = e |> format_expr |> print_endline

(* TODO: alpha-equivalence *)
let rec substitute param body replacement =
    match body with
    | Var v -> if v = param then replacement else Var v
    | Fun (param2, body2) -> 
            let subbed = substitute param body2 replacement in
            Fun (param2, subbed)
    | App (lhs, rhs) -> 
        let lhs_new = substitute param lhs replacement in
        let rhs_new = substitute param rhs replacement in
        reduce (App (lhs_new, rhs_new))

and reduce expression =
    match expression with
    | Var v -> Var v
    | Fun (param, body) -> Fun (param, reduce body)
    | App (Fun (param, body), rhs) -> substitute param body rhs
    | App (lhs, rhs) -> App (reduce lhs, reduce rhs)
;;

let is_alphanumeric c = 'a' <= c && c <= 'z' || 'A' <= c && c <= 'Z' || '0' <= c && c <= '9'
let get_var_name str idx =
    let rec aux s i acc =
        if i >= String.length s then 
            (Buffer.contents acc, i) 
        else
        match s.[i] with
        | c when is_alphanumeric c -> 
            Buffer.add_char acc c;
            aux s (i + 1) acc
        | _ -> (Buffer.contents acc, i)
    in
    aux str idx (Buffer.create 16)
;;

let check_two str idx (c1, c2) =
    match (str.[idx], str.[idx+1]) with
    | m1, m2 when m1 = c1 && m2 = c2 -> Ok (idx+2)
    | m1, m2 -> 
        let (expected, actual) = if c1 = m1 then (c2, m2) else (c1, m1) in
        Error (Printf.sprintf "Found '%c' where '%c' should be in %s at %d" actual expected str idx)
;;

(* 
   (\x.\y.y) \z.z
   (\x.\y.(\z.z) y) a
*)
let tokenize (input: string) =
    let open Result.Syntax in
    let rec aux i: ((term * int), string) result =
        match input.[i] with
        | '\\' -> 
            let (param, idx) = get_var_name input (i+1) in
            let* (body, idx) = aux idx in
            Ok (Fun (param, body), idx)
        | '(' -> 
            let* (lhs, idx) = aux (i+1) in
            let* idx = check_two input idx (')', ' ') in
            let* (rhs, idx) = aux idx in
            Ok (App (lhs, rhs), idx)
        | '.' -> 
            let* (body, idx) = aux (i+1) in
            Ok (body, idx)
        | c when is_alphanumeric c -> 
            let (name, idx) = get_var_name input i in
            Ok (Var name, idx)
        | c -> Error (Printf.sprintf "Invalid char: '%c'" c)
    in
    try
    let* (exp, _) = aux 0 in
    Ok (exp)
    with
    | Invalid_argument msg -> Error (Printf.sprintf "[%s] threw: %s" input msg)
;;

let get_tokens_except expr = 
    match tokenize expr with
    | Ok tks -> tks
    | Error e -> raise (Invalid_argument e)
