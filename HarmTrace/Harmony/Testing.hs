{- This module contains testing functions 
   for the Harmony modules -}
   
module HarmTrace.Harmony.Testing where

import HarmTrace.Base.MusicRep 
        
-- HarmTrace Melody and Chords for testing: 
htMelody :: [(Root,Double)]
htMelody = [(Note (Nothing) C, 0.25),
            (Note (Nothing) D, 0.25),
            (Note (Nothing) E, 0.25),
            (Note (Nothing) C, 0.25),
            (Note (Nothing) C, 0.25),
            (Note (Nothing) D, 0.25),
            (Note (Nothing) E, 0.25),
            (Note (Nothing) C, 0.25),
            (Note (Nothing) E, 0.25),
            (Note (Nothing) F, 0.25),
            (Note (Nothing) G, 0.50),
            (Note (Nothing) E, 0.25),
            (Note (Nothing) F, 0.25),
            (Note (Nothing) G, 0.50),
            (Note (Nothing) G, 0.125),
            (Note (Nothing) A, 0.125),
            (Note (Nothing) G, 0.125),
            (Note (Nothing) F, 0.125),
            (Note (Nothing) E, 0.25),
            (Note (Nothing) C, 0.25),            
            (Note (Nothing) G, 0.125),
            (Note (Nothing) A, 0.125),
            (Note (Nothing) G, 0.125),
            (Note (Nothing) F, 0.125),
            (Note (Nothing) E, 0.25),
            (Note (Nothing) C, 0.25),              
            (Note (Nothing) C, 0.25),
            (Note (Nothing) G, 0.25),
            (Note (Nothing) C, 0.5),            
            (Note (Nothing) C, 0.25),
            (Note (Nothing) G, 0.25),
            (Note (Nothing) C, 0.5) ] 
            
htChords :: [Chord Root]
htChords = [Chord (Note (Nothing) C) Maj [] 0 0,
            Chord (Note (Nothing) E) Min [] 0 0,
            Chord (Note (Nothing) C) Maj [] 0 0,
            Chord (Note (Nothing) E) Min [] 0 0,
            Chord (Note (Nothing) E) Min [] 0 0,
            Chord (Note (Nothing) G) Maj [] 0 0,
            Chord (Note (Nothing) F) Maj [] 0 0,
            Chord (Note (Nothing) G) Maj [] 0 0,
            Chord (Note (Nothing) G) Maj [] 0 0,
            Chord (Note (Nothing) E) Min [] 0 0,
            Chord (Note (Nothing) G) Maj [] 0 0,
            Chord (Note (Nothing) G) Maj [] 0 0,
            Chord (Note (Nothing) C) Min [] 0 0,
            Chord (Note (Nothing) E) Min [] 0 0,
            Chord (Note (Nothing) G) Maj [] 0 0,
            Chord (Note (Nothing) C) Maj [] 0 0 ]           
            
            
            {-beatFilter :: (Double,Double) -> [Chord ScaleDegree] -> Int -> [Chord ScaleDegree]
beatFilter beat@(q,r) chords@(c@(Chord (Note (_) _) _ _ idx _):xs) n | (barStructure(beat)!!(mod n (round(q)))) = c:beatFilter beat xs (n+1)
                                                                     | otherwise                                = (Chord (Note (Nothing) Imp) None [] idx 0):beatFilter beat xs (n+1)
beatFilter beat@(q,r) [] n            = []                   -}