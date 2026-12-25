module Part7.Lang where
import Util (notImplementedYet)
import Part7.Parser
import Control.Applicative (Alternative(..))
import Data.Char (isAlpha, isAlphaNum, isSpace, isDigit)
import Data.List (foldl')

data Lang = Program [Command]
  deriving (Eq, Show)

data Command
  = CmdDef String (Maybe Term) Term
  | CmdCheck Term
  deriving (Eq, Show)

data Term
  = TVar String
  | TNat Integer
  | TProp
  | TType
  | TArrow Term Term
  | TForall String Term Term
  | TLam [String] Term
  | TApp Term Term
  deriving (Eq, Show)

satisfy :: (Char -> Bool) -> Parser Char
satisfy p = Parser $ \s -> case s of
  (c:cs) | p c -> Right (cs, c)
  []           -> Left "unexpected end of input"
  (c:_)        -> Left ("unexpected character: " ++ show c)

spaces :: Parser ()
spaces = () <$ many (satisfy isSpace)

isIdStart :: Char -> Bool
isIdStart c = isAlpha c || c == '_'

isIdChar :: Char -> Bool
isIdChar c = isAlphaNum c || c == '_' || c == '\''

identifier :: Parser String
identifier = do
  c  <- satisfy isIdStart
  cs <- many (satisfy isIdChar)
  pure (c : cs)

keyword :: String -> Parser ()
keyword kw = Parser $ \s ->
  if take (length kw) s == kw
     && (case drop (length kw) s of
           []    -> True
           (c:_) -> not (isIdChar c))
    then Right (drop (length kw) s, ())
    else Left ("expected keyword: " ++ kw)

symbol :: String -> Parser ()
symbol s = spaces *> stringP s

natLiteral :: Parser Integer
natLiteral = read <$> some (satisfy isDigit)

pAtom :: Parser Term
pAtom = spaces *> pAtom'
  where
    pAtom' =
          (TNat <$> natLiteral)
      <|> (keyword "Prop" *> pure TProp)
      <|> (keyword "Type" *> pure TType)
      <|> (charP '(' *> spaces *> pTerm <* spaces <* charP ')')
      <|> (TVar <$> identifier)

pApp :: Parser Term
pApp = do
  first <- pAtom
  rest  <- many pAtom
  pure (foldl' TApp first rest)

pArrow :: Parser Term
pArrow = do
  t1 <- pApp
  m  <- optional Nothing (Just <$> (symbol "->" *> pTerm))
  pure $ case m of
    Nothing -> t1
    Just t2 -> TArrow t1 t2

pTerm :: Parser Term
pTerm = spaces *> pTerm'
  where
    pTerm' =
          (do keyword "forall"
              x <- spaces *> identifier
              symbol ":"
              ty <- pTerm
              symbol ","
              body <- pTerm
              pure (TForall x ty body))
      <|> (do keyword "fun"
              xs <- some (spaces *> identifier)
              symbol "=>"
              body <- pTerm
              pure (TLam xs body))
      <|> pArrow

pCommand :: Parser Command
pCommand = spaces *> pCommand'
  where
    pCommand' =
          (do keyword "Definition"
              x <- spaces *> identifier
              mty <- optional Nothing (Just <$> (symbol ":" *> pTerm))
              symbol ":="
              t <- pTerm
              symbol "."
              pure (CmdDef x mty t))
      <|> (do keyword "Check"
              t <- pTerm
              symbol "."
              pure (CmdCheck t))

pProgram :: Parser Lang
pProgram = Program <$> many pCommand <* spaces <* eofP

parse :: String -> Either String Lang
parse s = case runParser pProgram s of
  Left e          -> Left e
  Right (_, lang) -> Right lang