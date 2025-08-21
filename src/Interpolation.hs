{-# LANGUAGE RequiredTypeArguments #-} -- required for monoidal
{-# LANGUAGE TypeFamilies #-} -- required to define All for monoidal
module Interpolation where
import Data.Kind (Type, Constraint)
import GHC.TypeLits (Symbol)

-- base is GHC2024 but this clearly needs:
-- - GADTs to define Interpolation or interpolate instances (but probably not required at the call site?)
-- - MultiParamTypeClasses for Interpolable
-- - DataKinds for the types of interpolation arguments (not sure if call sites need this?)
-- - All/monoidal implementation helper is not essential but uses ConstraintKinds, TypeFamilies, RequiredTypeArguments, RankNTypes

-- This is the list type that interpolated literals would be encoded as.
-- I skipped out on making this opaque with a view wrapper. The benefits to doing so would be
-- A) forward compatibility (maybe?)
-- B) efficiently append them (probably unnecessary).
type Interpolation :: [Type] -> Type
data Interpolation as where
    INull :: Interpolation '[]
    ICons :: a -> !(Interpolation as) -> Interpolation (a ': as)
infixr `ICons`

-- Special argument types

-- Argument context wrapper
-- If context is enabled, you get this as an element (the a is what you would have gotten otherwise)
-- A) Maybe a second extension gives args instead of undecorated values
-- B) Maybe always (inline into interpolation if so)
--    B.2) Maybe a debug flag controls whether expression is supplied
type Arg :: Type -> Type
data Arg a = Arg { value :: a, expression :: !String }

-- Uninterpolated portions are elements in the list.
-- The text is in the symbol type argument.
-- KnownSymbol s should be resolvable, but maybe a newtype on SSymbol s would make more sense.
type Uninterpolated :: Symbol -> Type
data Uninterpolated s = Uninterpolated

-- Nested interpolations if needed.
-- This means you can have Show (Interpolation as) not interpolate (e.g. it might show the source interpolation expression).
type Nested :: [Type] -> Type
newtype Nested as = Nested (Interpolation as)

-- This method is what uses that aren't qualified or rebound would call.
-- Most qualified uses would probably fix r.
-- [May want to consider linear types support? If so you can throw away expressions from Arg.]
type Interpolable :: [Type] -> Type -> Constraint
class Interpolable as r where
    interpolate :: Interpolation as -> r

-- Preserve the interpolation type as-is
instance as ~ as' => Interpolable as (Interpolation as') where
    interpolate = id



-- Interpolate as a monoid via a class method that applies to each element.
-- The normal use would be as follows:
--
-- instance Monoid X
-- class C a where
--     m :: C a => a -> X
-- instance KnownSymbol s => C (Uninterpolated s) where
--     m _ = (_ :: String -> X) (symbolVal @s Proxy)
-- instance Interpolable as C => C (Nested as) where
--     m (Nested as) = interpolate as
-- instance All C as => Interpolable as X where
--     interpolate = monoidal C m

type All :: forall k . (k -> Constraint) -> ([k] -> Constraint)
type family All c as where
    All _ '[] = ()
    All c (a ': as) = (c a, All c as)

-- e.g. monoidal_show = monoidal Show show
--    monoidal_show :: All Show as => Interpolation as -> String
--    monoidal_show  INull       = ""
--    monoidal_show (ICons a as) = show a <> monoidal_show as
monoidal :: forall c -> All c as => Monoid r => (forall a . c a => a -> r) -> Interpolation as -> r
monoidal _ _ INull = mempty
monoidal clss elemnt (ICons a as) = elemnt a <> monoidal clss elemnt as
