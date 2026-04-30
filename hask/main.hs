import           Data.Bifunctor           (first)
import           Data.Char                (isAlpha, isDigit, isSpace)
import           System.IO                (hFlush, stdout)

import qualified System.Console.Haskeline as HL

data Token
  = TLit Double
  | TOp String
  | TId String
  | TOpen
  | TClose
  deriving (Show)

token :: String -> (Token, String)
token input@(x:_)
  | isDigit x = first TLit $ first read $ span isDigit input -- TODO read optional decimal part
token input@(x:_)
  | isAlpha x = first TId $ span (\c -> isAlpha c || isDigit c) input
token ('(':xs) = (TOpen, xs)
token (')':xs) = (TClose, xs)
token input =
  first TOp $
  break (\c -> isSpace c || isDigit c || isAlpha c || c `elem` "()`") input

tokenize :: String -> [Token]
tokenize input =
  case snd $ span isSpace input of
    [] -> []
    input' ->
      let (t, input'') = token input'
       in t : tokenize input''

data E
  = Operation E String E
  | Application E [E]
  | Identifier String
  | Value Double
  | Enclosed E
  deriving (Show)

prettyPrint (Operation e o e2) =
  prettyPrint e ++ " " ++ o ++ " " ++ prettyPrint e2
prettyPrint (Application e args) =
  prettyPrint e ++ " " ++ (unwords $ fmap prettyPrint args)
prettyPrint (Identifier i) = i
prettyPrint (Value i) = show i
prettyPrint (Enclosed e) = "(" ++ prettyPrint e ++ ")"

showDouble :: Double -> String
showDouble d =
  if fromIntegral (round d) == d
    then show $ round d
    else show d

compactPrintWithParens (Operation e o e2) =
  "(" ++ compactPrintWithParens e ++ o ++ compactPrintWithParens e2 ++ ")"
compactPrintWithParens (Application e args) =
  "(" ++
  compactPrintWithParens e ++
  " " ++ (unwords $ fmap compactPrintWithParens args) ++ ")"
compactPrintWithParens (Identifier i) = i
compactPrintWithParens (Value i) = showDouble i
compactPrintWithParens (Enclosed e) = "(" ++ compactPrintWithParens e ++ ")"

-- E3 ::= Lit | Id | (E)
-- E2 ::= E3+
-- Op ::= + | - | * | / | ^ | %
-- E ::= E2 (Op E2)*
parseExpression :: [Token] -> (E, [Token])
parseExpression []     = error "error: no input"
parseExpression tokens = parseInfixApplication $ parseE2 tokens

-- TODO +33 causes non-exhaustive pattern in the parsing
parseE2 :: [Token] -> (E, [Token])
parseE2 tokens =
  case parseE3List tokens of
    ([e], tokens')  -> (e, tokens')
    (e:es, tokens') -> (Application e es, tokens')

parseE3List :: [Token] -> ([E], [Token])
parseE3List tokens =
  case parseE3 tokens of
    Nothing -> ([], tokens)
    Just (e3, tokens') ->
      let (rest, tokens'') = parseE3List tokens'
       in (e3 : rest, tokens'')

parseE3 :: [Token] -> Maybe (E, [Token])
parseE3 ((TLit i):tokens) = Just (Value i, tokens)
parseE3 ((TId i):tokens) = Just (Identifier i, tokens)
parseE3 (TOpen:(TOp s):tokens) =
  case tokens of
    TClose:tokens' -> Just (Enclosed $ Identifier s, tokens')
    _ ->
      error
        "TODO remove this, we do not support operators as identifiers anymore... or do we?"
parseE3 (TOpen:tokens) =
  case parseExpression tokens of
    (e, TClose:tokens') -> Just (Enclosed e, tokens')
    e                   -> error "unenclosed parenthesis"
parseE3 _ = Nothing

data Associativity
  = L
  | R
  | N
  deriving (Eq)

data Op =
  Op
    { precedence    :: Integer
    , associativity :: Associativity
    }

infixContext s =
  case s of
    "."   -> Op 9 R
    "^"   -> Op 8 R
    "pow" -> Op 8 R
    "^^"  -> Op 8 R
    "**"  -> Op 8 R
    "*"   -> Op 7 L
    "mul" -> Op 7 L
    "/"   -> Op 7 L
    "div" -> Op 7 L
    "-"   -> Op 6 L
    "sub" -> Op 6 L
    "+"   -> Op 6 L
    "add" -> Op 6 L
    "->"  -> Op 5 R
    "++"  -> Op 5 R
    "=="  -> Op 4 N
    "eq"  -> Op 4 N
    "!="  -> Op 4 N
    "/="  -> Op 4 N
    "neq" -> Op 4 N
    "<"   -> Op 4 N
    "lt"  -> Op 4 N
    "<="  -> Op 4 N
    "le"  -> Op 4 N
    ">"   -> Op 4 N
    "gt"  -> Op 4 N
    ">="  -> Op 4 N
    "ge"  -> Op 4 N
    "&&"  -> Op 3 R
    "and" -> Op 3 R
    "||"  -> Op 2 R
    "or"  -> Op 2 R
    ">>"  -> Op 1 L
    ">>=" -> Op 1 L
    "$"   -> Op 0 R
    _     -> Op 10 L

precedenceOf :: String -> Integer
precedenceOf s = precedence $ infixContext s

associativityOf :: String -> Associativity
associativityOf s = associativity $ infixContext s

parseInfixApplication :: (E, [Token]) -> (E, [Token])
parseInfixApplication (lhs, (TOp o):tokens) =
  parseInfixApplication $ first (m lhs (o, False)) $ parseE2 tokens
parseInfixApplication (e, tokens) = (e, tokens)

m (Operation e1 o1 e2) (o2, ii2) e3 =
  if precedenceOf o2 > precedenceOf o1 ||
     precedenceOf o2 == precedenceOf o1 && associativityOf o1 /= L
    then Operation e1 o1 (m e2 (o2, ii2) e3)
    else Operation (Operation e1 o1 e2) o2 e3
m e1 (o, ii) e2 = Operation e1 o e2

data Result
  = Error String
  | Fn1 String (Result -> Result)
  | Fn2 String (Result -> Result -> Result)
  | D Double

instance Show Result where
  show (Error s) = "error: " ++ s
  show (Fn1 s _) = "fn(" ++ s ++ ")"
  show (Fn2 s _) = "fn(" ++ s ++ ")"
  show (D d)     = showDouble d

makeFnN n f = g f
  where
    g f (D a)     = D $ f a
    g _ (Error e) = Error e
    g _ _         = Error $ "Function " ++ n ++ " did not recieve number input"

makeFnNN n f = g f
  where
    g f (D a) (D b) = D $ f a b
    g _ (Error e) _ = Error e
    g _ _ (Error e) = Error e
    g _ _ _ = Error $ "Function " ++ n ++ " did not recieve number input"

apply r1 r2 =
  case r1 of
    Fn1 _ fn -> fn r2
    Error e -> Error e
    r ->
      Error $
      "lhs in application was of type " ++
      typeof r ++
      " but only given one argument; partial application is not supported at this point in time"

get n@"cos"   = Fn1 n (makeFnN n cos)
get n@"sin"   = Fn1 n (makeFnN n sin)
get n@"tan"   = Fn1 n (makeFnN n tan)
get n@"acos"  = Fn1 n (makeFnN n acos)
get n@"asin"  = Fn1 n (makeFnN n asin)
get n@"atan"  = Fn1 n (makeFnN n atan)
get n@"cosh"  = Fn1 n (makeFnN n cos)
get n@"sinh"  = Fn1 n (makeFnN n sin)
get n@"tanh"  = Fn1 n (makeFnN n tan)
get n@"acosh" = Fn1 n (makeFnN n acos)
get n@"asinh" = Fn1 n (makeFnN n asin)
get n@"atanh" = Fn1 n (makeFnN n atan)
get n@"sqrt"  = Fn1 n (makeFnN n sqrt)
get n@"abs"   = Fn1 n (makeFnN n abs)
get n@"ceil"  = Fn1 n (makeFnN n (fromIntegral . ceiling))
get n@"floor" = Fn1 n (makeFnN n (fromIntegral . floor))
get n@"trunc" = Fn1 n (makeFnN n (fromIntegral . truncate))
get n@"round" = Fn1 n (makeFnN n (fromIntegral . round))
get n@"^"     = Fn2 n (makeFnNN n (**))
get n@"*"     = Fn2 n (makeFnNN n (*))
get n@"/"     = Fn2 n (makeFnNN n (/))
get n@"-"     = Fn2 n (makeFnNN n (-))
get n@"+"     = Fn2 n (makeFnNN n (+))
get n@"$"     = Fn2 n apply
get n         = Error $ "Could not find '" ++ n ++ "'"

typeof :: Result -> String
typeof (Error _)    = "Error"
typeof (D _)        = "Num"
typeof (Fn1 name _) = "Num->Num"
typeof (Fn2 name _) = "Num->Num->Num"

eval :: E -> Result
eval (Operation e1 op e2) =
  let a = (eval e1)
      b = (eval e2)
   in case get op of
        Fn2 _ fn -> fn a b
        Error e -> Error e
        r ->
          Error $
          op ++
          " in binary operation was of type " ++
          typeof r ++ " but should have been Num->Num->Num"
eval (Application e [arg]) =
  let a = (eval e)
      b = (eval arg)
   in case a of
        Fn1 _ fn -> fn b
        Error e -> Error e
        r ->
          Error $
          "lhs in application was of type " ++
          typeof r ++
          " but only given one argument; partial application is not supported at this point in time"
eval (Application e _) =
  Error "only unary application is supported at this point in time" -- TODO we could support it easily, but what interesting functions are there?
eval (Identifier i) = get i
eval (Value d) = D d
eval (Enclosed e) = eval e

-- TODO persist state: save the expression and the result
repl :: Int -> HL.InputT IO ()
repl n = do
  input <-
    HL.handleInterrupt (return Nothing) $ HL.getInputLine (show n ++ " <- ")
  case input of
    Just s
      | s /= "\\q" && s /= ":q" && s /= "exit" && s /= "quit" && s /= "q" -> do
        if null s
          then repl n
          else do
            let tokens = tokenize s
            if null tokens
              then repl n
              else do
                let (e, _) = parseExpression tokens
                HL.outputStrLn $ show e
                HL.outputStrLn $ compactPrintWithParens e
                HL.outputStrLn $ show $ eval e
                repl (n + 1)
    _ -> return ()

main :: IO ()
main = HL.runInputT HL.defaultSettings $ HL.withInterrupt $ repl 0
