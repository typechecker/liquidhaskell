{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE DerivingVia        #-}

{-# OPTIONS_GHC -Wno-incomplete-patterns #-} -- TODO(#1918): Only needed for GHC <9.0.1.
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Haskell has no subtyping but we have it with refinements.
--
-- 1. @{v:Int | 0 < v}@
-- 2. @{v:Int | 0 <= v}@
--
-- If a number is greater than zero, it is also greater than or equal to zero,
-- so a type with refinement 1 is a subtype of a type with refinement 2. Both
-- are @Int@ to Haskell. The refinements alone make one a subtype of the
-- other.
--
-- Variance says how subtyping between two refined types carries over to
-- types built from them.
--
-- * @[{v:Int | 0 < v}]@ is a subtype of @[{v:Int | 0 <= v}]@, as lists are
--   covariant in their element type.
-- * @{v:Int | 0 \<= v} -> Bool@ is a subtype of @{v:Int | 0 \< v} -> Bool@,
--   as functions are contravariant in their argument.
module Language.Haskell.Liquid.Types.Variance (
  Variance(..), VarianceInfo, makeTyConVariance, flipVariance
  ) where

import Prelude hiding (error)
import Control.DeepSeq
import Data.Data     hiding (TyCon)
import GHC.Generics
import Data.Binary
import Data.Hashable
import Text.PrettyPrint.HughesPJ

import           Data.Maybe                (fromJust)
import qualified Data.List               as L
import qualified Data.HashSet            as S

import qualified Language.Fixpoint.Types as F

import qualified Language.Haskell.Liquid.GHC.Misc as GM
import           Liquid.GHC.API        as Ghc hiding (Binary, text)

-- | The variance of each parameter of a type constructor, in the order of
-- the parameters.
type VarianceInfo = [Variance]

-- | How a type parameter occurs in the fields of a type. It occurs
-- negatively as the argument of a function and positively anywhere else.
data Variance
  = Invariant -- ^ It does not occur.
  | Bivariant -- ^ It occurs both positively and negatively.
  | Contravariant -- ^ It only occurs negatively.
  | Covariant -- ^ It only occurs positively.
  deriving (Eq, Data, Show, Generic)
  deriving Hashable via Generically Variance

-- | A reflected variance, what it would be if a function arrow were flipped.
--
-- >>> flipVariance <$> [Invariant, Bivariant]
-- [Invariant,Bivariant]
--
-- >>> flipVariance <$> [Covariant, Contravariant]
-- [Contravariant,Covariant]
flipVariance :: Variance -> Variance
flipVariance Invariant     = Invariant
flipVariance Bivariant     = Bivariant
flipVariance Contravariant = Covariant
flipVariance Covariant     = Contravariant

-- |
--
-- prop> \v -> Invariant <> v == v
--
-- prop> \v -> v <> Invariant == v
--
-- prop> \v -> Bivariant <> v == Bivariant
--
-- prop> \v -> v <> Bivariant == Bivariant
--
-- >>> Covariant <> Covariant
-- Covariant
--
-- >>> Covariant <> Contravariant
-- Contravariant
--
-- >>> Contravariant <> Covariant
-- Contravariant
--
-- >>> Contravariant <> Contravariant
-- Covariant
instance Semigroup Variance where
  Bivariant     <> _         = Bivariant
  _             <> Bivariant = Bivariant
  Invariant     <> v         = v
  v             <> Invariant = v
  Covariant     <> v         = v
  Contravariant <> v         = flipVariance v

instance Monoid Variance where
  mempty = Bivariant

instance Binary Variance
instance NFData Variance
instance F.PPrint Variance where
  pprintTidy _ = text . show



-- | The variance of each parameter of a type constructor.
--
-- The types of the fields of its data constructors, or its right hand side if
-- it is a type synonym, are traversed top down by structural recursion,
-- collecting each occurrence of a parameter with its position. The position
-- starts positive and flips for the argument of a function.
--
-- At an application @C t1 .. tn@ of a type constructor, the position of each
-- argument depends on the variance of the parameter of @C@ it is given to.
-- The traversal keeps the position for a covariant parameter, flips it for a
-- contravariant one, does both for a bivariant one and skips the argument of
-- an invariant one.
--
-- The variance of @C@ comes from a recursive call of this function. So the
-- calls make a depth-first search of the graph that has the type constructors
-- for nodes, with an edge from @D@ to @C@ when @C@ occurs in a field of @D@.
-- The search keeps no set of visited nodes. Two tests keep it out of the
-- cycles of the graph instead.
--
-- * If @C@ is the constructor whose variance is being computed, its
--   arguments are skipped.
-- * If that constructor can be reached from @C@, as 'dataConsOfTyCon'
--   reports, the two are on a cycle and every parameter of @C@ is taken to be
--   bivariant.

makeTyConVariance :: TyCon -> VarianceInfo
makeTyConVariance tyCon = varSignToVariance <$> tvs
  where
    tvs = GM.tyConTyVarsDef tyCon

    -- This function and 'dataConsOfTyCon' both expand type synonyms before
    -- traversing the types, to ensure they agree on which type constructors
    -- occur in them.
    -- See Note [Synonyms in field types]
    varsigns = if Ghc.isTypeSynonymTyCon tyCon
                  then go True (Ghc.expandTypeSynonyms $ fromJust $ Ghc.synTyConRhs_maybe tyCon)
                  else L.nub $ concatMap goDCon $ Ghc.tyConDataCons tyCon

    varSignToVariance v = case filter (\p -> GM.showPpr (fst p) == GM.showPpr v) varsigns of
                            []       -> Invariant
                            [(_, b)] -> if b then Covariant else Contravariant
                            _        -> Bivariant


    goDCon dc = concatMap (go True . Ghc.expandTypeSynonyms . irrelevantMult) (Ghc.dataConOrigArgTys dc)

    go pos (FunTy _ _ t1 t2) = go (not pos) t1 ++ go pos t2
    go pos (ForAllTy _ t)    = go pos t
    go pos (TyVarTy v)       = [(v, pos)]
    go pos (AppTy t1 t2)     = go pos t1 ++ go pos t2
    go pos (TyConApp c' ts)
       | tyCon == c'
       = []

-- NV fix that: what happens if we have mutually recursive data types?
-- now just provide "default" Bivariant for mutually rec types.
-- but there should be a finer solution
       | mutuallyRecursive tyCon c'
       = concatMap (goTyConApp pos Bivariant) ts
       | otherwise
       = concat $ zipWith (goTyConApp pos) (makeTyConVariance c') ts

    go _   (LitTy _)       = []
    go _   (CoercionTy _)  = []
    go pos (CastTy t _)    = go pos t

    goTyConApp _   Invariant     _ = []
    goTyConApp pos Bivariant     t = goTyConApp pos Contravariant t ++ goTyConApp pos Covariant t
    goTyConApp pos Covariant     t = go pos       t
    goTyConApp pos Contravariant t = go (not pos) t

    mutuallyRecursive c c' = c `S.member` dataConsOfTyCon c'


-- | The type constructors that can be reached from the given one in the
-- graph that 'makeTyConVariance' searches. These are the ones that occur in
-- the fields of its data constructors, in the fields of theirs, and so on.
-- This is a depth-first search too, which stops at a constructor that is
-- already on the path it came by.
dataConsOfTyCon :: TyCon -> S.HashSet TyCon
dataConsOfTyCon = dcs S.empty
  where
    -- This function and 'makeTyConVariance' both expand type synonyms before
    -- traversing the types, to ensure they agree on which type constructors
    -- occur in them.
    -- See Note [Synonyms in field types]
    dcs vis c                 = mconcat $ go vis <$> [Ghc.expandTypeSynonyms (irrelevantMult t) | dc <- Ghc.tyConDataCons c, t <- Ghc.dataConOrigArgTys dc]
    go  vis (FunTy _ _ t1 t2) = go vis t1 `S.union` go vis t2
    go  vis (ForAllTy _ t)    = go vis t
    go  _   (TyVarTy _)       = S.empty
    go  vis (AppTy t1 t2)     = go vis t1 `S.union` go vis t2
    go  vis (TyConApp c ts)
      | c `S.member` vis
      = S.empty
      | otherwise
      = S.insert c (mconcat $ go vis <$> ts) `S.union` dcs (S.insert c vis) c
    go  _   (LitTy _)       = S.empty
    go  _   (CoercionTy _)  = S.empty
    go  vis (CastTy t _)    = go vis t

{- Note [Synonyms in field types]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Think of the type constructors as the nodes of a graph. For type constructors
@A@ and @B@, there is an edge from @A@ to @B@ when @B@ occurs anywhere in the
type of a field of @A@. This imagined graph is never built, but
'makeTyConVariance' follows its edges all the same, by recursion, depth first.
It relies on 'dataConsOfTyCon' to tell it which edges lead into a cycle, and
does not follow those. The graph has a cycle wherever types are recursive.

The two functions have to agree on what the edges are. Left to themselves
they would not agree on the edges out of a type synonym.

* 'dataConsOfTyCon' looks only at the fields of data constructors. A synonym
  has no data constructors, so the function finds nothing and concludes that
  the synonym leads nowhere.
* 'makeTyConVariance' has a separate case for a synonym, which looks at its
  right hand side. So it concludes that the synonym leads to whatever type
  constructors appear there.

Here the second field of @Node@ goes through two synonyms.

> type Fs a = [F a]
> type Ts a = Fs a
> data F a = Node a (Ts a) | Leaf a

If that field were traversed as written, @Ts a@, 'makeTyConVariance' would go
from @F@ to @Ts@, on to @Fs@ and back to @F@, a cycle. 'dataConsOfTyCon'
would see no edge from @Ts@ to @Fs@, so it would not report the cycle, and the
recursion would go round it for ever.

So both functions expand the synonyms in every type with 'expandTypeSynonyms'
before traversing it, and neither then meets a synonym inside a type. The
second field of @Node@ reads @[F a]@, with @F@ under the list constructor. The
recursion stops there, as @F@ is the constructor it started from.

See tests/pos/SynonymOfSynonymParam.hs.
-}

-- $setup
-- >>> import Test.QuickCheck
-- >>> :{
-- instance Arbitrary Variance where
--   arbitrary = elements [Invariant, Bivariant, Contravariant, Covariant]
-- :}
