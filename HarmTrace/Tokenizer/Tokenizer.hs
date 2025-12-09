{-# OPTIONS_GHC -Wall -fno-warn-orphans #-}
{-# LANGUAGE DeriveDataTypeable       #-}
{-# LANGUAGE RankNTypes               #-}
{-# LANGUAGE FlexibleContexts         #-}

module HarmTrace.Tokenizer.Tokenizer ( parseChordTokens {-not used yet-}
                                     , parseSongAbs, toKeyRelTok
                                     , parseDegrees, parseDegree
                                     -- added:
                                     , parseKey, parseChord, parseRoot ) where

import HarmTrace.Base.Parsing
import HarmTrace.Base.MusicRep
import HarmTrace.Tokenizer.Tokens

import Data.Maybe

--------------------------------------------------------------------------------
-- Tokenizing: parsing strings into tokens
--------------------------------------------------------------------------------  

-- toplevel parser: parses a string of chord labels into a key relative 
-- representation
parseChordTokens :: ListLike s Char => s -> (PieceLabel ,[Error LineColPos])
parseChordTokens inp = parseDataWithErrors parseSongAbs inp
  
-- Merges duplicate chords and transforms absolute chord labels into key
-- relative tokens that can be parsed by the HarmTrace model 
-- (previously called mergeDups)
toKeyRelTok  :: Key -> [ChordLabel] -> [ChordToken]
toKeyRelTok k (c@(Chord r sh _add _loc d):cs) = toKeyRelTok' k 
      (ChordToken (toScaleDegree k r) (toClassType sh) [c] NotParsed 1 d) cs
toKeyRelTok  _key [] = []
toKeyRelTok' :: Key ->  ChordToken -> [ChordLabel] -> [ChordToken]
toKeyRelTok' _k p [] = [p]
toKeyRelTok' k p@(ChordToken deg clss cs' _stat n d1) (c@(Chord r sh _a _l d2):cs) 
  | deg == deg2 && clss == clss2 = 
      toKeyRelTok' k (ChordToken deg clss (cs' ++ [c]) NotParsed (n+1) (d1+d2)) cs
  | otherwise = p : toKeyRelTok' k (ChordToken deg2 clss2 [c] NotParsed 1 d2) cs
  where clss2 = toClassType sh
        deg2  = toScaleDegree k r

-- Input is a string of whitespace-separated chords, e.g.
-- Bb:9(s11) E:min7 Eb:min7 Ab:7 D:min7 G:7(13) C:maj6(9)
-- First token is the key of the piece
parseSongAbs :: Parser PieceLabel -- PieceRelToken -- 
parseSongAbs =  PieceLabel  <$> parseKey <* pLineEnd 
                            <*> (setLoc 0 <$> pListSep_ng pLineEnd parseChord )
                            <*  pList pLineEnd where
  setLoc :: Int -> [Chord a] -> [Chord a]  
  setLoc _  [] = []
  setLoc ix (Chord r c d _ l :cs) = (Chord r c d ix l) : setLoc (ix+1) cs                               
  
-- For now, I assume there is always a shorthand, and sometimes extra
-- degrees. I guess it might be the case that sometimes there is no shorthand,
-- but then there certainly are degrees.
parseChord :: Parser ChordLabel
parseChord = f <$> parseRoot <* pSym ':'   <*> pMaybe parseShorthand
               <*> (parseDegrees `opt` []) <*  pSym ';' <*> pNaturalRaw
  where f r (Just s)    [] l = Chord r s [] 0 l
        -- if there are no degrees and no shorthand (should not occur)
        -- we make it a minor chord
        f r Nothing     [] l = Chord r Maj [] 0 l
        -- in case of there is no short hand we analyse the degree list
        f r Nothing     d  l = Chord r (analyseDegs d) d 0 l
        -- in case of a sus4/maj we also analyse the degree list
        f r (Just Sus4) d  l = Chord r (analyseDegs d) d 0 l
        f r (Just Maj)  d  l = Chord r (analyseDegs d) d 0 l
        -- if we have another short hand we ignore the degrees list
        f r (Just s)    d  l = Chord r s d 0 l


parseKey :: Parser Key        
parseKey = f <$> parseRoot <* pSym ':' <*> parseShorthand
  where f r m | m == Maj = Key r MajMode
              | m == Min = Key r MinMode
              | otherwise = error ("Tokenizer: key must be Major or Minor, "
                          ++ "found: " ++ show m)
                          

-- analyses a list of Degrees and assigns a shortHand i.e. Chord Class        
analyseDegs :: [Addition] -> Shorthand        
analyseDegs d 
  | (Note (Just Fl) I3)  `elem` d = Min
  | (Note (Just Sh) I5)  `elem` d = Sev
  | (Note (Just Fl) I7)  `elem` d = Sev
  | (Note  Nothing  I7)  `elem` d = Maj7
  | (Note (Just Fl) I9)  `elem` d = Sev
  | (Note (Just Sh) I9)  `elem` d = Sev
  | (Note  Nothing  I11) `elem` d = Sev
  | (Note (Just Sh) I11) `elem` d = Sev
  | (Note (Just Fl) I13) `elem` d = Sev
  | (Note  Nothing  I13) `elem` d = Sev
  | (Note  Nothing  I3)  `elem` d = Maj
  | otherwise                     = Maj
   


parseShorthand :: Parser Shorthand
parseShorthand =     Maj      <$ pString "maj"
                 <|> Min      <$ pString "min"
                 <|> Dim      <$ pString "dim"
                 <|> Aug      <$ pString "aug"
                 <|> Maj7     <$ pString "maj7"
                 <|> Min7     <$ pString "min7"
                 <|> Sev      <$ pString "7"
                 <|> Dim7     <$ pString "dim7"
                 <|> HDim7    <$ pString "hdim" <* opt (pSym '7') '7'
                 <|> MinMaj7  <$ pString "minmaj7"
                 <|> Maj6     <$ pString "maj6"
                 <|> Maj6     <$ pString "6"
                 <|> Min6     <$ pString "min6"
                 <|> Nin      <$ pString "9"
                 <|> Maj9     <$ pString "maj9"
                 <|> Min9     <$ pString "min9"
                 <|> Sus4     <$ pString "sus4" <?> "Shorthand"

-- We don't produce intervals for a shorthand. This could easily be added,
-- though.
parseDegrees :: Parser [Addition]
parseDegrees = pPacked (pSym '(') (pSym ')') 
                       (catMaybes <$> (pList1Sep (pSym ',') parseDegree))
                 
parseDegree :: Parser (Maybe Addition)
parseDegree =   (Just   <$> (Note <$> pMaybe parseModifier <*> parseInterval))
            <|> Nothing <$  pSym '*' <* pMaybe parseModifier <*  parseInterval
              
parseModifier :: Parser Modifier
parseModifier =     Sh <$ pSym    's'
                <|> Sh <$ pSym    '#'
                <|> Fl <$ pSym    'b'
                <|> SS <$ pString "ss"
                <|> FF <$ pString "bb" <?> "Modifier"

parseInterval :: Parser Interval
parseInterval =  ((!!) [minBound..] ) . pred <$> pNaturalRaw

parseRoot :: Parser Root
parseRoot =     Note Nothing   A  <$ pSym 'A'
            <|> Note Nothing   B  <$ pSym 'B'
            <|> Note Nothing   C  <$ pSym 'C'
            <|> Note Nothing   D  <$ pSym 'D'
            <|> Note Nothing   E  <$ pSym 'E'
            <|> Note Nothing   F  <$ pSym 'F'
            <|> Note Nothing   G  <$ pSym 'G'
            <|> Note (Just Fl) A <$ pString "Ab"
            <|> Note (Just Fl) B <$ pString "Bb"
            <|> Note (Just Fl) C <$ pString "Cb"
            <|> Note (Just Fl) D <$ pString "Db"
            <|> Note (Just Fl) E <$ pString "Eb"
            <|> Note (Just Fl) F <$ pString "Fb"
            <|> Note (Just Fl) G <$ pString "Gb"
            <|> Note (Just Sh) A <$ pString "A#"
            <|> Note (Just Sh) B <$ pString "B#"
            <|> Note (Just Sh) C <$ pString "C#"
            <|> Note (Just Sh) D <$ pString "D#"
            <|> Note (Just Sh) E <$ pString "E#"
            <|> Note (Just Sh) F <$ pString "F#"
            <|> Note (Just Sh) G <$ pString "G#" <?> "Chord root"
