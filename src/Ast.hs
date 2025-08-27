{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}

module Ast where

type Label = String

type VarName = String

type ConcreteModality = (Modality, EffectContext)

type a |-> b = [(a, b)]

data a ->> b = a :->> b deriving (Eq, Show)

data Type
  = TUnit
  | TArrow Type Type
  | TModal Modality Type
  deriving (Eq, Show)

type Masks = [Label]

type Extensions = Label |-> Presence

type EffectContext = Label |-> Presence

type Presence = Maybe (Type ->> Type)

pattern Occupied :: Presence
pattern Occupied <- Just _

pattern Vacant :: Presence
pattern Vacant <- Nothing

data Modality
  = MAbs EffectContext
  | MRel Masks Extensions
  deriving (Eq, Show)

data Kind
  = KAbs
  | KAny
  deriving (Eq, Show)

data Context
  = CNil
  | CBinding Context VarName ConcreteModality Type
  | CLock Context ConcreteModality

data Term
  = TmUnit
  | TmVar VarName
  | TmLambda VarName Type Term
  | TmApp Term Term
  | TmModal Modality Value
  | TmLetModal Modality Modality Value Term
  | TmDo Label Term
  | TmMask Label Term
  | TmHandle Term Handler

data Value
  = VUnit
  | VVar VarName
  | VLambda VarName Type Term
  | VModal Modality Value

data Handler
  = HReturn VarName Term
  | HAction Label VarName VarName Term Handler
