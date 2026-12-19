-- | A fast path for the tokenizer in "Text.XML.Stream.Parse".
--
-- Most tokens in real documents are simple: start tags whose attribute
-- values contain no references, end tags, and text without references.
-- 'fastToken' reads those straight from the current chunk with 'Text'
-- operations, which is much cheaper than running the attoparsec parser
-- for each of them.  Everything else is left to @parseToken@.
--
-- The rule: 'fastToken' returns exactly the token, end position and
-- rest of the chunk that @parseToken@ would give, or 'Nothing'.  To make
-- this easy to check, the scanners below follow @parseToken@ line by
-- line, with primitives named after attoparsec's.  The difference is
-- that a scanner never asks for more input: where attoparsec would need
-- to look past the end of the chunk, the scanner fails instead.  The
-- tests check the rule by comparing the events for different splits of
-- the same input.
module Text.XML.Stream.FastToken
    ( fastToken
    , advance
    , isXMLSpace
    , isNameChar
    , isTextChar
    ) where

import           Control.Applicative          (Alternative (..))
import           Control.Monad                (ap, void)
import           Data.Conduit.Attoparsec      (Position (..))
import           Data.Text                    (Text)
import qualified Data.Text                    as T
import           Data.XML.Types               (Content (..))
import           Prelude                      hiding (takeWhile)
import           Text.XML.Stream.Token

-- | Read a simple token from the start of a chunk that starts at the
-- given position.  Returns the token, the position after it and the
-- rest of the chunk.
fastToken :: Position -> Text -> Maybe (Token, Position, Text)
fastToken pos t = case runScan token pos t of
  Ok tok pos' rest -> Just (tok, pos', rest)
  Failed           -> Nothing

-- | @parseToken@, for the tokens handled here.
token :: Scan Token
token = do
  c <- peekChar
  case c of
    '<' -> char '<' >> lt
    _   -> TokenContent <$> content False False

-- | @parseLt@, without instructions, comments, CDATA and DOCTYPE.
lt :: Scan Token
lt = do
  c <- peekChar
  case c of
    '?' -> empty
    '!' -> empty
    '/' -> char '/' >> end
    _   -> begin

-- | @parseEnd@.
end :: Scan Token
end = do
  skipSpace
  n <- name
  skipSpace
  char '>'
  return $ TokenEndElement n

-- | @parseBegin@.
begin :: Scan Token
begin = do
  skipSpace
  n <- name
  as <- many attribute
  skipSpace
  isClose <- (char '/' >> skipSpace >> return True) <|> return False
  char '>'
  return $ TokenBeginElement n as isClose 0

-- | @parseAttribute@, for values without references.
attribute :: Scan TAttribute
attribute = do
  skipSpace
  key <- name
  skipSpace
  char '='
  skipSpace
  val <- quoted '\'' False True <|> quoted '"' True False
  return (key, val)
  where
    -- A value is a single piece of @parseContent@, or nothing.
    quoted q breakDouble breakSingle = do
      char q
      v <- takeWhile (isTextChar breakDouble breakSingle)
      char q
      return [ContentText v | not (T.null v)]

-- | @parseName@.
name :: Scan TName
name = do
  i1 <- ident
  (TName (Just i1) <$> (char ':' >> ident)) <|> return (TName Nothing i1)
  where
    ident = takeWhile1 isNameChar

-- | @parseContent@, for text without references.  Text that stops at a
-- carriage return is left to @parseContent@, which normalizes line
-- endings.
content :: Bool -> Bool -> Scan Content
content breakDouble breakSingle = do
  t <- takeWhile1 (isTextChar breakDouble breakSingle)
  c <- peekChar
  if c == '\r' then empty else return (ContentText t)

-- | The characters @parseContent@ takes as text.
isTextChar :: Bool -- ^ break on double quote
           -> Bool -- ^ break on single quote
           -> Char -> Bool
isTextChar breakDouble breakSingle c = case c of
  '"'  -> not breakDouble
  '\'' -> not breakSingle
  '&'  -> False
  '<'  -> False
  '\r' -> False
  _    -> True

-- | The characters @parseIdent@ takes.
isNameChar :: Char -> Bool
isNameChar c
  -- All the excluded characters are at most ']', so most name
  -- characters need only one comparison.
  | c > ']' = True
  | otherwise = case c of
      '&'  -> False
      '<'  -> False
      '>'  -> False
      ':'  -> False
      '?'  -> False
      '='  -> False
      '"'  -> False
      '\'' -> False
      '/'  -> False
      ';'  -> False
      '#'  -> False
      '['  -> False
      ']'  -> False
      _    -> not (isXMLSpace c)

-- | Determines whether a character is an XML white space. The list of
-- white spaces is given by
--
-- >  S ::= (#x20 | #x9 | #xD | #xA)+
--
-- in <http://www.w3.org/TR/2008/REC-xml-20081126/#sec-common-syn>.
isXMLSpace :: Char -> Bool
isXMLSpace ' '  = True
isXMLSpace '\t' = True
isXMLSpace '\r' = True
isXMLSpace '\n' = True
isXMLSpace _    = False

-- | Move a position past some text, counting lines and columns as
-- conduit-extra does.
advance :: Text -> Position -> Position
advance t pos = T.foldl' (flip advanceChar) pos t

advanceChar :: Char -> Position -> Position
advanceChar ch (Position l c o)
  | ch == '\n' = Position (l + 1) 1 (o + 1)
  | otherwise  = Position l (c + 1) (o + 1)

-- * Scanners

-- | A scanner reads from the rest of a chunk, keeping track of the
-- position.  It fails rather than look past the end of the chunk.
newtype Scan a = Scan { runScan :: Position -> Text -> Result a }

data Result a = Ok a !Position !Text | Failed

instance Functor Scan where
  fmap f (Scan s) = Scan $ \pos t -> case s pos t of
    Ok a pos' t' -> Ok (f a) pos' t'
    Failed       -> Failed
  {-# INLINE fmap #-}

instance Applicative Scan where
  pure a = Scan $ \pos t -> Ok a pos t
  {-# INLINE pure #-}
  (<*>) = ap
  {-# INLINE (<*>) #-}

instance Monad Scan where
  Scan s >>= k = Scan $ \pos t -> case s pos t of
    Ok a pos' t' -> runScan (k a) pos' t'
    Failed       -> Failed
  {-# INLINE (>>=) #-}

instance Alternative Scan where
  empty = Scan $ \_ _ -> Failed
  {-# INLINE empty #-}
  Scan a <|> Scan b = Scan $ \pos t -> case a pos t of
    Failed -> b pos t
    r      -> r
  {-# INLINE (<|>) #-}

-- | The next character, without consuming it.
peekChar :: Scan Char
peekChar = Scan $ \pos t -> case T.uncons t of
  Just (c, _) -> Ok c pos t
  Nothing     -> Failed
{-# INLINE peekChar #-}

char :: Char -> Scan ()
char c = Scan $ \pos t -> case T.uncons t of
  Just (c', t') | c' == c -> Ok () (advanceChar c pos) t'
  _                       -> Failed
{-# INLINE char #-}

-- | Fails if the characters run to the end of the chunk, where
-- attoparsec would ask for more input.
takeWhile :: (Char -> Bool) -> Scan Text
takeWhile p = Scan $ \pos t ->
  let (a, t') = T.span p t
   in if T.null t' then Failed else Ok a (advance a pos) t'
{-# INLINE takeWhile #-}

takeWhile1 :: (Char -> Bool) -> Scan Text
takeWhile1 p = do
  a <- takeWhile p
  if T.null a then empty else return a
{-# INLINE takeWhile1 #-}

skipSpace :: Scan ()
skipSpace = void (takeWhile isXMLSpace)
{-# INLINE skipSpace #-}
