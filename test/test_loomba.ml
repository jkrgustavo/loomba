open Loomba
open Printf

type test_case =
    | Pass of { test: string; expected: string; output: string }
    | Fail of { test: string; expected: string; output: string }
    | Err of string

let longest_of (f: 'a -> string) (xs: 'a list): int =
    List.fold_left (fun acc x -> max acc @@ String.length (f x)) 0 xs
;;

let color_red str = "\027[31;4m" ^ str ^ "\027[0m"
let color_green str = "\027[32;4m" ^ str ^ "\027[0m"

let run_tests tests =
    let _results =
        tests
        |> List.map (fun (test, expected) ->
            match (tokenize test, tokenize expected) with
            | Ok tst_tks, Ok exp_tks ->
                let output = format_expr @@ reduce tst_tks in
                let test = format_expr tst_tks in
                let expected = format_expr exp_tks in
                if output = expected then 
                    Pass { test; expected; output } 
                else
                    Fail { test; expected; output }
            | Error err1, Error err2 -> Err (sprintf "test/exp failed to tokenize: [%s] [%s]" err1 err2)
            | Error err, _ -> Err (sprintf "test failed to tokenize: [%s]" err)
            | _, Error err -> Err (sprintf "exp failed to tokenize: [%s]" err)
        )
    in

    let results = 
        tests
        |> List.map (fun (test, expected) ->
            match tokenize test with
            | Ok test_tks ->
                let test_output = test_tks |> alpha_pass |> reduce |> format_expr in
                let test = format_expr test_tks in
                if test_output = expected then
                    Pass { test; expected; output = test_output }
                else
                    Fail { test; expected; output = test_output }
            | Error err -> Err (sprintf "test failed to tokenize: [%s]" err)

        )
    in
    let test_w =
        longest_of (function
            | Pass r -> r.test
            | Fail r -> r.test
            | Err _  -> ""
        ) results
    in
    let _expected_w =
        longest_of (function
            | Pass r -> r.expected
            | Fail r -> r.expected
            | Err _  -> ""
        ) results
    in
    let output_w =
        longest_of (function
            | Pass r -> r.output
            | Fail r -> r.output
            | Err _  -> ""
        ) results
    in

    results
    |> List.iter (function
        | Pass { test; expected = _; output } ->
            printf "%s     %-*s  ->  %s\n" 
                (color_green "PASSED:") test_w test output
        | Fail { test; expected; output } ->
            printf "%s     %-*s  should be  %-*s->  %s\n"
                (color_red "FAILED:") output_w output test_w test expected
        | Err e ->
            printf "Error: %s\n" e
    )

;;

let tests = [
    ("\\x.x",                           "\\x.x");
    ("(\\x.x) a",                       "a");
    ("((\\x.\\y.x) a) b",               "a");
    ("((\\x.\\y.y) a) b",               "b");
    ("\\x.(\\y.y) x",                   "\\x.x");
    ("\\x.(\\y.(\\z.z) y) x",           "\\x.x");
    ("(\\x.\\y.x) y",                   "\\y:2.y");
    ("(\\x.\\y.(x) y) y",               "\\y:2.(y) y:2");
    ("((\\x.\\y.x) (\\z.z) a) b",       "a");
    ("(\\x.(x) a) \\y.(\\z.z) y",       "a");
    ("(\\x.z) (\\t.(t) t) \\t.(t) t",   "z")
] 

let () =
    run_tests tests
