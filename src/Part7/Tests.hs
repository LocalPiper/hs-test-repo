module Part7.Tests where

import Test.Tasty.HUnit
import Control.Applicative ((<|>), empty)
import Part7.Parser
import Part7.Lang

pA :: Parser Int
pA = charP 'a' *> pure 1

pB :: Parser Int
pB = charP 'b' *> pure 2

unit_functor_id :: IO ()
unit_functor_id =
  runParser (fmap id pA) "ax" @?= runParser pA "ax"

unit_functor_composition :: IO ()
unit_functor_composition =
  let f = (+1) :: Int -> Int
      g = (*2)
  in runParser (fmap (f . g) pA) "ax"
       @?= runParser (fmap f (fmap g pA)) "ax"

unit_applicative_identity :: IO ()
unit_applicative_identity =
  runParser (pure id <*> pA) "ax" @?= runParser pA "ax"

unit_applicative_homomorphism :: IO ()
unit_applicative_homomorphism =
  let f = (+1) :: Int -> Int
  in runParser (pure f <*> pure 3) "x"
       @?= runParser (pure (f 3)) "x"

unit_applicative_composition :: IO ()
unit_applicative_composition =
  let u = pure (+1) :: Parser (Int -> Int)
      v = pure (*2) :: Parser (Int -> Int)
      w = pure (3 :: Int)
  in runParser (pure (.) <*> u <*> v <*> w) "x"
       @?= runParser (u <*> (v <*> w)) "x"

unit_applicative_interchange :: IO ()
unit_applicative_interchange =
  let u = pure (+1) :: Parser (Int -> Int)
  in runParser (u <*> pure 3) "x"
       @?= runParser (pure ($ 3) <*> u) "x"

unit_monad_left_identity :: IO ()
unit_monad_left_identity =
  let f x = pure (x + 1) :: Parser Int
  in runParser (pure 3 >>= f) "x"
       @?= runParser (f 3) "x"

unit_monad_right_identity :: IO ()
unit_monad_right_identity =
  runParser (pA >>= pure) "ax" @?= runParser pA "ax"

unit_monad_associativity :: IO ()
unit_monad_associativity =
  let f x = charP 'c' *> pure (x + 1)
      g x = charP 'd' *> pure (x * 2)
  in runParser ((pA >>= f) >>= g) "acdx"
       @?= runParser (pA >>= \x -> f x >>= g) "acdx"

unit_alternative_left_identity :: IO ()
unit_alternative_left_identity =
  runParser (empty <|> pA) "ax" @?= runParser pA "ax"

unit_alternative_right_identity :: IO ()
unit_alternative_right_identity =
  runParser (pA <|> empty) "ax" @?= runParser pA "ax"

unit_alternative_associativity :: IO ()
unit_alternative_associativity =
  let pC = charP 'c' *> pure 3
  in runParser ((pA <|> pB) <|> pC) "cx"
       @?= runParser (pA <|> (pB <|> pC)) "cx"

unit_alternative_left_wins :: IO ()
unit_alternative_left_wins =
  runParser (pA <|> pB) "ax" @?= Right ("x", 1)

unit_alternative_full_backtrack :: IO ()
unit_alternative_full_backtrack =
  let p1 = stringP "ab" *> pure 1
      p2 = stringP "ac" *> pure 2
  in runParser (p1 <|> p2) "ac" @?= Right ("", 2)

unit_monadfail_binds :: IO ()
unit_monadfail_binds =
  assertBool "should fail"
    (case runParser (fail "boom" >>= pure :: Parser Int) "abc" of
       Left _ -> True; _ -> False)

unit_eof_empty :: IO ()
unit_eof_empty =
  runParser eofP "" @?= Right ("", ())

unit_eof_nonempty :: IO ()
unit_eof_nonempty =
  assertBool "should fail"
    (case runParser eofP "x" of Left _ -> True; _ -> False)

unit_charP_success :: IO ()
unit_charP_success =
  runParser (charP 'a') "abc" @?= Right ("bc", ())

unit_charP_mismatch :: IO ()
unit_charP_mismatch =
  assertBool "should fail"
    (case runParser (charP 'a') "xyz" of Left _ -> True; _ -> False)

unit_charP_empty :: IO ()
unit_charP_empty =
  assertBool "should fail"
    (case runParser (charP 'a') "" of Left _ -> True; _ -> False)

unit_anyCharP :: IO ()
unit_anyCharP =
  runParser anyCharP "abc" @?= Right ("bc", 'a')

unit_anyCharP_empty :: IO ()
unit_anyCharP_empty =
  assertBool "should fail"
    (case runParser anyCharP "" of Left _ -> True; _ -> False)

unit_stringP_success :: IO ()
unit_stringP_success =
  runParser (stringP "ab") "abcd" @?= Right ("cd", ())

unit_stringP_mismatch :: IO ()
unit_stringP_mismatch =
  assertBool "should fail"
    (case runParser (stringP "ab") "ac" of Left _ -> True; _ -> False)

unit_stringP_empty :: IO ()
unit_stringP_empty =
  runParser (stringP "") "abc" @?= Right ("abc", ())

unit_stringP_too_short :: IO ()
unit_stringP_too_short =
  assertBool "should fail"
    (case runParser (stringP "abc") "ab" of Left _ -> True; _ -> False)

unit_sepBy_zero :: IO ()
unit_sepBy_zero =
  runParser (sepBy pA (charP ',')) "xyz" @?= Right ("xyz", [])

unit_sepBy_one :: IO ()
unit_sepBy_one =
  runParser (sepBy pA (charP ',')) "az" @?= Right ("z", [1])

unit_sepBy_many :: IO ()
unit_sepBy_many =
  runParser (sepBy pA (charP ',')) "a,a,az" @?= Right ("z", [1,1,1])

unit_sepBy1_zero :: IO ()
unit_sepBy1_zero =
  assertBool "should fail"
    (case runParser (sepBy1 pA (charP ',')) "xyz" of
       Left _ -> True; _ -> False)

unit_sepBy1_one :: IO ()
unit_sepBy1_one =
  runParser (sepBy1 pA (charP ',')) "az" @?= Right ("z", [1])

unit_sepBy1_many :: IO ()
unit_sepBy1_many =
  runParser (sepBy1 pA (charP ',')) "a,a,az" @?= Right ("z", [1,1,1])

unit_optional_hit :: IO ()
unit_optional_hit =
  runParser (optional 99 pA) "az" @?= Right ("z", 1)

unit_optional_miss :: IO ()
unit_optional_miss =
  runParser (optional 99 pA) "xyz" @?= Right ("xyz", 99)

unit_parse_empty :: IO ()
unit_parse_empty = parse "" @?= Right (Program [])

unit_parse_check_nat :: IO ()
unit_parse_check_nat =
  parse "Check 0." @?= Right (Program [CmdCheck (TNat 0)])

unit_parse_check_big_nat :: IO ()
unit_parse_check_big_nat =
  parse "Check 42." @?= Right (Program [CmdCheck (TNat 42)])

unit_parse_check_var :: IO ()
unit_parse_check_var =
  parse "Check x." @?= Right (Program [CmdCheck (TVar "x")])

unit_parse_check_prop :: IO ()
unit_parse_check_prop =
  parse "Check Prop." @?= Right (Program [CmdCheck TProp])

unit_parse_check_type :: IO ()
unit_parse_check_type =
  parse "Check Type." @?= Right (Program [CmdCheck TType])

unit_parse_check_arrow :: IO ()
unit_parse_check_arrow =
  parse "Check nat -> nat."
    @?= Right (Program [CmdCheck (TArrow (TVar "nat") (TVar "nat"))])

unit_parse_check_arrow_right_assoc :: IO ()
unit_parse_check_arrow_right_assoc =
  parse "Check a -> b -> c."
    @?= Right (Program [CmdCheck
          (TArrow (TVar "a") (TArrow (TVar "b") (TVar "c")))])

unit_parse_check_app :: IO ()
unit_parse_check_app =
  parse "Check f x."
    @?= Right (Program [CmdCheck (TApp (TVar "f") (TVar "x"))])

unit_parse_check_app_left_assoc :: IO ()
unit_parse_check_app_left_assoc =
  parse "Check f x y."
    @?= Right (Program [CmdCheck
          (TApp (TApp (TVar "f") (TVar "x")) (TVar "y"))])

unit_parse_check_app_parens :: IO ()
unit_parse_check_app_parens =
  parse "Check f (g x)."
    @?= Right (Program [CmdCheck
          (TApp (TVar "f") (TApp (TVar "g") (TVar "x")))])

unit_parse_check_forall :: IO ()
unit_parse_check_forall =
  parse "Check forall x : nat, x."
    @?= Right (Program [CmdCheck (TForall "x" (TVar "nat") (TVar "x"))])

unit_parse_check_forall_arrow :: IO ()
unit_parse_check_forall_arrow =
  parse "Check forall x : nat, x -> x."
    @?= Right (Program [CmdCheck
          (TForall "x" (TVar "nat") (TArrow (TVar "x") (TVar "x")))])

unit_parse_check_fun :: IO ()
unit_parse_check_fun =
  parse "Check fun x => x."
    @?= Right (Program [CmdCheck (TLam ["x"] (TVar "x"))])

unit_parse_check_fun_many :: IO ()
unit_parse_check_fun_many =
  parse "Check fun x y => x."
    @?= Right (Program [CmdCheck (TLam ["x","y"] (TVar "x"))])

unit_parse_check_fun_app :: IO ()
unit_parse_check_fun_app =
  parse "Check fun x => f x."
    @?= Right (Program [CmdCheck
          (TLam ["x"] (TApp (TVar "f") (TVar "x")))])

unit_parse_def_no_type :: IO ()
unit_parse_def_no_type =
  parse "Definition x := 0."
    @?= Right (Program [CmdDef "x" Nothing (TNat 0)])

unit_parse_def_with_type :: IO ()
unit_parse_def_with_type =
  parse "Definition x : nat := 0."
    @?= Right (Program [CmdDef "x" (Just (TVar "nat")) (TNat 0)])

unit_parse_def_id :: IO ()
unit_parse_def_id =
  parse "Definition id : nat -> nat := fun x => x."
    @?= Right (Program [CmdDef "id"
                          (Just (TArrow (TVar "nat") (TVar "nat")))
                          (TLam ["x"] (TVar "x"))])

unit_parse_def_compose :: IO ()
unit_parse_def_compose =
  parse "Definition c := fun f g x => f (g x)."
    @?= Right (Program [CmdDef "c" Nothing
                          (TLam ["f","g","x"]
                            (TApp (TVar "f")
                                  (TApp (TVar "g") (TVar "x"))))])

unit_parse_multi_commands :: IO ()
unit_parse_multi_commands =
  parse "Check 0. Check 1."
    @?= Right (Program [CmdCheck (TNat 0), CmdCheck (TNat 1)])

unit_parse_leading_spaces :: IO ()
unit_parse_leading_spaces =
  parse "   Check 0." @?= Right (Program [CmdCheck (TNat 0)])

unit_parse_trailing_spaces :: IO ()
unit_parse_trailing_spaces =
  parse "Check 0.   " @?= Right (Program [CmdCheck (TNat 0)])

unit_parse_newlines :: IO ()
unit_parse_newlines =
  parse "Check 0.\nCheck 1."
    @?= Right (Program [CmdCheck (TNat 0), CmdCheck (TNat 1)])

unit_parse_app_vs_arrow :: IO ()
unit_parse_app_vs_arrow =
  parse "Check f x -> y."
    @?= Right (Program [CmdCheck
          (TArrow (TApp (TVar "f") (TVar "x")) (TVar "y"))])

unit_parse_keyword_boundary :: IO ()
unit_parse_keyword_boundary =
  parse "Check PropX." @?= Right (Program [CmdCheck (TVar "PropX")])

unit_parse_unknown_command :: IO ()
unit_parse_unknown_command =
  assertBool "should fail"
    (case parse "Foo 0." of Left _ -> True; _ -> False)

unit_parse_missing_dot :: IO ()
unit_parse_missing_dot =
  assertBool "should fail"
    (case parse "Check 0" of Left _ -> True; _ -> False)

unit_parse_missing_type :: IO ()
unit_parse_missing_type =
  assertBool "should fail"
    (case parse "Definition x : := 0." of Left _ -> True; _ -> False)