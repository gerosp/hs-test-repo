module Part7.Lang where

import Control.Applicative (Alternative (..))
import Data.Char (isDigit, isSpace)
import Part7.Parser

newtype Lang = Lang [Node] deriving (Eq, Show)

data Node = Node String [Entry] [Node] deriving (Eq, Show)

data Entry = Argument Value | Property String Value deriving (Eq, Show)

data Value = Str String | IntVal Integer | FloatVal Double | Boolean Bool | Null
  deriving (Eq, Show)
-- KDL parser (KDL 2 https://kdl.dev/spec/)
parse :: String -> Either String Lang
parse input = do
  (_, nodes) <- runParser (nodesP <* eofP) input
  pure (Lang nodes)

nodesP :: Parser [Node]
nodesP = layoutP *> sepBy nodeP separatorP <* optional () separatorP
  where
    separatorP = (charP ';' <|> newlineP <|> commentP) *> layoutP
    layoutP = skipMany (spaceP <|> newlineP <|> commentP)

nodeP :: Parser Node
nodeP = do
  name <- textP
  entries <- many (some spaceP *> entryP)
  spacesP
  children <- optional [] (charP '{' *> nodesP <* charP '}')
  spacesP
  pure (Node name entries children)

entryP :: Parser Entry
entryP = propertyP <|> (Argument <$> valueP)
  where
    propertyP = do
      key <- textP
      spacesP *> charP '=' *> spacesP
      Property key <$> valueP

valueP :: Parser Value
valueP =
      (Boolean True <$ stringP "#true")
  <|> (Boolean False <$ stringP "#false")
  <|> (Null <$ stringP "#null")
  <|> numberP
  <|> (Str <$> textP)

numberP :: Parser Value
numberP = do
  sign <- optional "" (("-" <$ charP '-') <|> ("" <$ charP '+'))
  digits <- some (satisfyP isDigit)
  let whole = sign ++ digits
  optional (IntVal (read whole)) $ do
    charP '.'
    fraction <- some (satisfyP isDigit)
    pure (FloatVal (read (whole ++ "." ++ fraction)))

textP :: Parser String
textP = quotedP <|> bareP
  where
    bareP = do
      name <- some (satisfyP isRegularChar)
      if startsWithNumber name || name `elem` ["true", "false", "null", "inf", "-inf", "nan"]
        then fail "Identifier expected"
        else pure name
    isRegularChar c = not (isSpace c) && c `notElem` "\\/(){}[];\"#="
    startsWithNumber (sign : xs) | sign `elem` "+-" = numeric xs
    startsWithNumber xs = numeric xs
    numeric ('.' : c : _) = isDigit c
    numeric (c : _) = isDigit c
    numeric [] = False

quotedP :: Parser String
quotedP = charP '"' *> many characterP <* charP '"'
  where
    characterP = satisfyP (`notElem` "\"\\\r\n") <|> (charP '\\' *> escapeP)
    escapeP = do
      c <- anyCharP
      case c of
        '"'  -> pure '"'
        '\\' -> pure '\\'
        'n'  -> pure '\n'
        'r'  -> pure '\r'
        't'  -> pure '\t'
        _    -> fail "Unknown escape"

spaceP :: Parser ()
spaceP = charP ' ' <|> charP '\t'

spacesP :: Parser ()
spacesP = skipMany spaceP

newlineP :: Parser ()
newlineP = charP '\n' <|> charP '\r'

commentP :: Parser ()
commentP = stringP "//" *> skipMany (satisfyP (`notElem` "\r\n"))