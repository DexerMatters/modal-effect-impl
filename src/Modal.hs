{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}

module Modal where

import Ast
import Prelude hiding ((+), (-))

(+) :: Extensions -> EffectContext -> EffectContext
(+) = (<>)

(-) :: EffectContext -> Masks -> EffectContext
[] - _ = []
e - [] = e
((l, p) : e) - (l' : ls)
  | l == l' = e - ls
  | otherwise = (l, p) : e - ls

(><) :: Masks -> Extensions -> (Masks, Extensions)
ms >< [] = (ms, [])
(l : ls) >< ((l', _) : d) | l == l' = ls >< d
ls >< (p : d) = (ls', p : d')
  where
    (ls', d') = ls >< d

(<=:) :: EffectContext -> EffectContext -> Bool
a <=: b = length a <= length b

infix 8 <=:

($:) :: Modality -> EffectContext -> EffectContext
MAbs e $: _ = e
MRel l d $: e = d + (e - l)

(.:) :: Modality -> Modality -> Modality
_ .: MAbs e = MAbs e
MAbs e .: MRel l d = MAbs (d + (e - l))
MRel l1 d1 .: MRel l2 d2 = MRel (l1 ++ l) (d2 + d)
  where
    (l, d) = l2 >< d1
