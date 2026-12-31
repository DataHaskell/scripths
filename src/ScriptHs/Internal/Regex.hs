{-# LANGUAGE OverloadedStrings #-}

{- | Minimal Thompson-NFA case-insensitive extended regex engine (@grep -iE@
semantics) used by @scripths browse --match@ without extra dependencies.
-}
module ScriptHs.Internal.Regex (
    BrowseRegex,
    compileBrowseRegex,
    matchBrowseRegex,
) where

import Data.Char (isAlphaNum, isDigit, toLower)
import Data.Text (Text)
import qualified Data.Text as T

data ReAst
    = ReEmpty
    | RePred (Char -> Bool)
    | ReAnchorStartAst
    | ReAnchorEndAst
    | ReSeq [ReAst]
    | ReAlt ReAst ReAst
    | ReStar ReAst
    | RePlus ReAst
    | ReOpt ReAst

data NfaState
    = NfaChar (Char -> Bool) Int
    | NfaSplit Int Int
    | NfaAnchorStart Int
    | NfaAnchorEnd Int
    | NfaMatch

data BrowseRegex = BrowseRegex Int [(Int, NfaState)]

compileBrowseRegex :: Text -> Either Text BrowseRegex
compileBrowseRegex raw = do
    let pat = T.unpack (T.strip raw)
    (ast, rest) <- parseAlt pat
    case rest of
        [] -> Right (buildNfa ast)
        (c : _) -> Left ("unexpected '" <> T.singleton c <> "' in pattern: " <> raw)
  where
    parseAlt s = do
        (lhs, rest) <- parseSeq s
        case rest of
            ('|' : more) -> do
                (rhs, rest') <- parseAlt more
                Right (ReAlt lhs rhs, rest')
            _ -> Right (lhs, rest)

    parseSeq = go []
      where
        go acc [] = Right (mkSeq (reverse acc), [])
        go acc rest@(c : _)
            | c == '|' || c == ')' = Right (mkSeq (reverse acc), rest)
            | otherwise = do
                (atom, rest1) <- parseQuant rest
                go (atom : acc) rest1

    mkSeq [] = ReEmpty
    mkSeq [x] = x
    mkSeq xs = ReSeq xs

    parseQuant s = do
        (atom, rest) <- parseAtom s
        applyQuants atom rest

    applyQuants atom ('*' : rest) = applyQuants (ReStar atom) rest
    applyQuants atom ('+' : rest) = applyQuants (RePlus atom) rest
    applyQuants atom ('?' : rest) = applyQuants (ReOpt atom) rest
    applyQuants atom rest = Right (atom, rest)

    parseAtom [] = Left "unexpected end of pattern"
    parseAtom ('^' : rest) = Right (ReAnchorStartAst, rest)
    parseAtom ('$' : rest) = Right (ReAnchorEndAst, rest)
    parseAtom ('.' : rest) = Right (RePred (const True), rest)
    parseAtom ('(' : rest) = do
        (inner, rest1) <- parseAlt rest
        case rest1 of
            (')' : rest2) -> Right (inner, rest2)
            _ -> Left "unclosed '('"
    parseAtom ('[' : rest) = parseCharClass rest
    parseAtom ('\\' : rest) = case rest of
        [] -> Left "trailing backslash"
        (c : rest') -> Right (RePred (escapePred c), rest')
    parseAtom (c : rest)
        | c `elem` ("*+?" :: String) =
            Left ("nothing to repeat before '" <> T.singleton c <> "'")
        | otherwise = Right (RePred (== toLower c), rest)

    escapePred 'd' = isDigit
    escapePred 'D' = not . isDigit
    escapePred 'w' = \c -> isAlphaNum c || c == '_'
    escapePred 'W' = \c -> not (isAlphaNum c || c == '_')
    escapePred 's' = \c -> c == ' ' || c == '\t' || c == '\n' || c == '\r'
    escapePred 'S' = \c -> not (c == ' ' || c == '\t' || c == '\n' || c == '\r')
    escapePred c = (== toLower c)

    parseCharClass s =
        let (neg, s1) = case s of
                ('^' : r) -> (True, r)
                _ -> (False, s)
            go _ _ [] = Left "unclosed '['"
            go False preds (']' : rest) =
                let p c = any ($ c) preds
                 in Right (RePred (if neg then not . p else p), rest)
            go _ preds ('\\' : c : rest) =
                go False (escapePred c : preds) rest
            go _ _ ['\\'] = Left "unclosed '['"
            go _ preds (c1 : '-' : c2 : rest)
                | c2 /= ']' =
                    let lo = min (toLower c1) (toLower c2)
                        hi = max (toLower c1) (toLower c2)
                     in go False ((\c -> c >= lo && c <= hi) : preds) rest
            go _ preds (c : rest) =
                go False ((== toLower c) : preds) rest
         in go True [] s1

    buildNfa ast =
        let (innerStart, next0, states0) = compileAst ast 0 1 []
            loopId = next0
            anyId = next0 + 1
            allStates =
                (0, NfaMatch)
                    : (loopId, NfaSplit innerStart anyId)
                    : (anyId, NfaChar (const True) loopId)
                    : states0
         in BrowseRegex loopId allStates

    compileAst ReEmpty target nextId st = (target, nextId, st)
    compileAst (RePred p) target nextId st =
        (nextId, nextId + 1, (nextId, NfaChar p target) : st)
    compileAst ReAnchorStartAst target nextId st =
        (nextId, nextId + 1, (nextId, NfaAnchorStart target) : st)
    compileAst ReAnchorEndAst target nextId st =
        (nextId, nextId + 1, (nextId, NfaAnchorEnd target) : st)
    compileAst (ReSeq []) target nextId st = (target, nextId, st)
    compileAst (ReSeq (x : xs)) target nextId st =
        let (tailStart, next1, st1) = compileAst (ReSeq xs) target nextId st
         in compileAst x tailStart next1 st1
    compileAst (ReAlt a b) target nextId st =
        let (sa, next1, st1) = compileAst a target nextId st
            (sb, next2, st2) = compileAst b target next1 st1
         in (next2, next2 + 1, (next2, NfaSplit sa sb) : st2)
    compileAst (ReOpt a) target nextId st =
        let (sa, next1, st1) = compileAst a target nextId st
         in (next1, next1 + 1, (next1, NfaSplit sa target) : st1)
    compileAst (ReStar a) target nextId st =
        let loopId = nextId
            (sa, next1, st1) = compileAst a loopId (nextId + 1) st
         in (loopId, next1, (loopId, NfaSplit sa target) : st1)
    compileAst (RePlus a) target nextId st =
        let loopId = nextId
            (sa, next1, st1) = compileAst a loopId (nextId + 1) st
         in (sa, next1, (loopId, NfaSplit sa target) : st1)

matchBrowseRegex :: BrowseRegex -> Text -> Bool
matchBrowseRegex (BrowseRegex startId states) rawTxt =
    let chars = T.unpack (T.toLower rawTxt)
        totalLen = length chars
        initial = epsClosure 0 totalLen [startId]
     in go 0 totalLen chars initial
  where
    go pos totalLen cs active
        | 0 `elem` active = True
        | otherwise = case cs of
            [] -> False
            (c : rest) ->
                let nextSeeds =
                        [ nxt
                        | sid <- active
                        , Just (NfaChar p nxt) <- [lookup sid states]
                        , p c
                        ]
                    nextActive = epsClosure (pos + 1) totalLen nextSeeds
                 in go (pos + 1) totalLen rest nextActive

    epsClosure pos totalLen = close []
      where
        close visited [] = visited
        close visited (sid : queue)
            | sid `elem` visited = close visited queue
            | otherwise =
                let visited' = sid : visited
                 in case lookup sid states of
                        Just (NfaSplit a b) -> close visited' (a : b : queue)
                        Just (NfaAnchorStart nxt) ->
                            if pos == 0
                                then close visited' (nxt : queue)
                                else close visited' queue
                        Just (NfaAnchorEnd nxt) ->
                            if pos == totalLen
                                then close visited' (nxt : queue)
                                else close visited' queue
                        _ -> close visited' queue
