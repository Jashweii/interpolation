{-# LANGUAGE UndecidableInstances #-} -- required for All context
{-# LANGUAGE RequiredTypeArguments #-} -- required to call monoidal
{-# OPTIONS_GHC -Wno-orphans #-} -- string instances, show instances for interpolation types
module String where
import Interpolation
import GHC.TypeLits (KnownSymbol, symbolVal)
import Data.Proxy (Proxy(Proxy))

-- String builder
newtype ShowS' = ShowS' { shows' :: String -> String }
instance Semigroup ShowS' where
    ShowS' f <> ShowS' g = ShowS' (f . g)
instance Monoid ShowS' where
    mempty = ShowS' id

-- Implemented via Show
-- Probably wrong for String if you don't want it escaped.
-- Could use a new class - not a new problem for this alternative.
instance Interpolable as ShowS' => Show (Nested as) where
    showsPrec _ (Nested a) = shows' (interpolate a)
instance KnownSymbol s => Show (Uninterpolated s) where
    show _ = symbolVal @s Proxy
instance Show a => Show (Arg a) where
    showsPrec i aa = showsPrec i (value aa)

-- Interpolate as builder
instance All Show as => Interpolable as ShowS' where
    interpolate = monoidal Show (ShowS' . shows)
-- Interpolate as string via builder
instance (c ~ Char, Interpolable as ShowS') => Interpolable as [c] where
    interpolate as = shows' (interpolate as) ""

-- text works likewise with such a class:
-- class ToText a where
--     toTextBuilder :: a -> Builder
-- instance Interpolable as Builder => ToText (Nested as)
-- instance KnownSymbol s => ToText (Uninterpolated s)
-- instance ToText a => ToText (Arg a)
-- instance All ToText as => Interpolable as Builder
-- instance Interpolable as Builder => Interpolable as Text


-- dumb example actually using the context to show interpolation strings
-- Not sure what to do about nesting here, unless it gives `Arg (Nested as)` perhaps?
class DebugShow a where
    debugShow :: a -> String
instance KnownSymbol s => DebugShow (Uninterpolated s) where
    debugShow _ = symbolVal @s Proxy
instance DebugShow (Arg a) where
    debugShow e = "${" <> showString (expression e) "}"
instance All DebugShow as => Show (Interpolation as) where
    show = monoidal DebugShow debugShow