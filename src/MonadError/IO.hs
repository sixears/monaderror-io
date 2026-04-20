module MonadError.IO
  ( ӝ, ꙓ
  , asIOError, asIOErrorT, asIOErrorY, eitherIOThrow, eitherIOThrowT
  , hoistMonadIOError, ioMonadErr, ioMonadError, ioThrow, __monadIOError__
  , wrapAsIOErr, wrapIOErr
  )
where

import Base0

-- base --------------------------------

import qualified  System.IO.Error

import Control.Exception.Base  ( IOException, throwIO )
import System.IO.Error         ( catchIOError, userError )

-- more-unicode ------------------------

import Data.MoreUnicode.Either   ( 𝔼 )
import Data.MoreUnicode.Functor  ( (⊳) )
import Data.MoreUnicode.Maybe    ( 𝕄 )
import Data.MoreUnicode.Monad    ( (≫) )

-- mtl ---------------------------------

import Control.Monad.Except  ( runExceptT )

------------------------------------------------------------
--                     local imports                      --
------------------------------------------------------------

import MonadError.IO.Error  ( AsIOError, IOError, _IOErr, squashNoSuchThing )
import MonadError           ( mapMError, splitMError )

-------------------------------------------------------------------------------

{- | Perform some `IO`, catching any `IOError`s into a `MonadError`. -}
ioMonadError ∷ ∀ α η μ . (MonadIO μ, MonadError IOException η, HasCallStack) =>
               IO α → μ (η α)
ioMonadError io = liftIO $ catchIOError (return ⊳ io) (return ∘ throwError)

----------------------------------------

{- | Hoist an IO (Either IOException α) to `MonadError`/`MonadIO`. -}
hoistMonadIOError ∷ ∀ ε α μ .
                    (MonadIO μ, AsIOError ε, MonadError ε μ, HasCallStack) =>
                    IO (𝔼 IOException α) → μ α
hoistMonadIOError eio = liftIO eio ≫ mapMError (_IOErr #)

----------------------------------------

{- | Perform some `IO`, catching any `IOError`s into a `MonadError` (in a
     `MonadIO`) -}
asIOError ∷ ∀ ε α μ . (AsIOError ε, MonadIO μ, MonadError ε μ, HasCallStack) =>
            IO α → μ α
asIOError = hoistMonadIOError ∘ ioMonadError

{-| unicode alias for `asIOError` -}
ꙓ ∷ ∀ ε α μ . (AsIOError ε, MonadIO μ, MonadError ε μ, HasCallStack) =>
            IO α → μ α
ꙓ = asIOError

----------------------------------------

{- | Take some IO action, in a context which has other exceptions; catch any IO
     exceptions, and `join` them with the context exceptions. -}
asIOErrorT ∷ ∀ ε α μ . (MonadIO μ, AsIOError ε, MonadError ε μ, HasCallStack) =>
             ExceptT ε IO α → μ α
asIOErrorT = join ∘ asIOError ∘ splitMError

----------------------------------------

{- | Perform some `IO`, catching any `IOError`s into a `MonadError` (in a
     `MonadIO`); BUT any `System.IO.Error.Lens._NoSuchThing` error
     (e.g., DoesNotExist) will be converted to `Nothing`. -}
asIOErrorY ∷ ∀ α ε μ . (MonadIO μ, AsIOError ε, MonadError ε μ, HasCallStack) =>
            IO α -> μ (𝕄 α)

asIOErrorY = join ∘ fmap squashNoSuchThing ∘ splitMError ∘ asIOError

----------------------------------------

{- | `asIOError` specialized to `IOError` -}
{-# DEPRECATED ioMonadErr "use `asIOError @IOError`" #-}
ioMonadErr ∷ ∀ α μ . (MonadIO μ,MonadError IOError μ,HasCallStack) => IO α → μ α
ioMonadErr = asIOError

----------------------------------------

_wrapIOErr ∷ ∀ ε α β ι μ . (MonadError ε μ, HasCallStack) =>
             (ι → ε) → (β → ExceptT ι μ α) → β → μ α
_wrapIOErr f g =
  join ∘ fmap (either throwError return) ∘ fmap (first f) ∘ splitMError ∘ g

----------------------------------------

{- | Take an IO Action, convert it to a MonadError-function, wrapping any
     `AsIOError` with a custom type -}
wrapAsIOErr ∷ ∀ ε α ι μ . (MonadIO μ,AsIOError ι,MonadError ε μ,HasCallStack) =>
              (ι → ε) → IO α → μ α
wrapAsIOErr f = _wrapIOErr f asIOError

----------------------------------------

{- | Take an IO Action, convert it to a MonadError-function, wrapping any
     `IOError` with a custom type.
 -}
{-# DEPRECATED wrapIOErr "use `wrapAsIOErr @IOError` instead" #-}
wrapIOErr ∷ ∀ ε α μ . (MonadIO μ, MonadError ε μ, HasCallStack) =>
            (IOError → ε) → IO α → μ α
wrapIOErr f = _wrapIOErr f ioMonadErr

----------------------------------------

{- | Turn an `Exception` into an `IOError` within IO. -}
__monadIOError__ ∷ ∀ ε α μ . (MonadIO μ, Exception ε, HasCallStack) =>
                   ExceptT ε IO α → μ α
__monadIOError__ io = liftIO $ splitMError io ≫ either throwIO return

{- | Unicode alias for __monadIOError__ -}
ӝ ∷ ∀ ε α μ . (MonadIO μ, Exception ε, HasCallStack) => ExceptT ε IO α → μ α
ӝ = __monadIOError__

----------------------------------------

{- | Throw a `Printable` as a user error in `IO`. -}
ioThrow ∷ ∀ τ α μ . (MonadIO μ, Printable τ, HasCallStack) => τ → μ α
ioThrow = liftIO ∘ System.IO.Error.ioError ∘ System.IO.Error.userError ∘ toString

{- | Convert a left value to an `IOException`. -}
eitherIOThrow ∷ ∀ ε α μ . (Show ε, MonadIO μ, HasCallStack) => 𝔼 ε α → μ α
eitherIOThrow =
  either (liftIO ∘ System.IO.Error.ioError ∘ userError ∘ show) return

{- | Convert a MonadError into a `userError` in `IO`. -}
eitherIOThrowT ∷ ∀ ε α μ . (MonadIO μ,Show ε,HasCallStack) => ExceptT ε μ α → μ α
eitherIOThrowT f = runExceptT f ≫ eitherIOThrow

-- that's all, folks! ---------------------------------------------------------
