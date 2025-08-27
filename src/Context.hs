{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}

module Context where

import Ast (ConcreteModality, Context (..), EffectContext, Kind (..), Modality (..), Presence, Type (..), type (->>) (..))
import Data.List (delete, (\\))
import Modal (($:), (<=:))

canTransform :: ConcreteModality -> ConcreteModality -> Bool
canTransform (MAbs e, f) (m, f')
  | f == f' = e <=: (m $: f)
canTransform (MRel l d, f) (MRel l' d', f')
  | l == l' && f == f' = d <=: d'
canTransform (m, f) (m', f')
  | f == f' = m $: f <=: m' $: f'

inferKind :: 

deriveEffect :: Context -> Maybe EffectContext
deriveEffect CNil = Just []
deriveEffect (CBinding ctx _ (m, f) t) = 