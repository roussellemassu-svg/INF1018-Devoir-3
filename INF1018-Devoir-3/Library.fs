namespace INF1018_Devoir_3

open System
open System.Collections.Generic

(* 
Considerez la grammaire d'arithmétique simple suivante :

expression -> var | int
expression -> expression op expression
op         -> + | - | * | /

Construisez un interpréteur pour cette grammaire. Votre interpreteur doit
prendre en entrée une séquence d'unité lexicales et retourner le résultat
de l'expression en sortie.
Vous devrez possiblement transformer cette grammaire pour
éliminer la récursion à gauche en premier lieu.
*)

module Interpreter =
    type Var = A | B | C
    type Op = Plus | Minus | Multiply | Divide
    type LexicalUnit = Var of Var | Int of int | Op of Op | Nil

    // --- Helpers ---
    let private valueOfVar a b c = function
        | A -> a
        | B -> b
        | C -> c

    let private apply op (x:int) (y:int) =
        match op with
        | Plus     -> x + y
        | Minus    -> x - y
        | Multiply -> x * y
        | Divide   ->
            if y = 0 then raise (DivideByZeroException "Division by zero.")
            x / y

    let private trimEnd tokens =
        match List.rev tokens with
        | Nil :: restRev -> List.rev restRev
        | _              -> tokens

    // --- Parser: retourne (valeur, tokens_restants) ---
    let rec private parseExpr a b c tokens =
        let v1, rest1 = parseTerm a b c tokens
        parseExprTail a b c v1 rest1

    and private parseExprTail a b c acc tokens =
        match tokens with
        | Op Plus  :: rest ->
            let v, rest' = parseTerm a b c rest
            parseExprTail a b c (apply Plus acc v) rest'
        | Op Minus :: rest ->
            let v, rest' = parseTerm a b c rest
            parseExprTail a b c (apply Minus acc v) rest'
        | _ -> acc, tokens

    and private parseTerm a b c tokens =
        let v1, rest1 = parseFactor a b c tokens
        parseTermTail a b c v1 rest1

    and private parseTermTail a b c acc tokens =
        match tokens with
        | Op Multiply :: rest ->
            let v, rest' = parseFactor a b c rest
            parseTermTail a b c (apply Multiply acc v) rest'
        | Op Divide :: rest ->
            let v, rest' = parseFactor a b c rest
            parseTermTail a b c (apply Divide acc v) rest'
        | _ -> acc, tokens

    and private parseFactor a b c tokens =
        match tokens with
        | Int n :: rest -> n, rest
        | Var v :: rest -> valueOfVar a b c v, rest
        | _ -> raise (ArgumentException "Expression invalide: facteur attendu (Int ou Var).")

    // API demandée
    // Reçoit une séquence d'unités lexicales et retourne le résultat
    // si la séquence est valide pour la grammaire.
    let interpret (lexUnits: LexicalUnit list) (a:int) (b:int) (c:int) : int =
        let cleaned = trimEnd lexUnits
        let value, rest = parseExpr a b c cleaned
        match rest with
        | [] | [Nil] -> value
        | _ -> raise (ArgumentException "Expression invalide: tokens restants après l'analyse.")
