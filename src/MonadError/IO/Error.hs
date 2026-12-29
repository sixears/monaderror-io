module MonadError.IO.Error
  ( ԙ, ioError, userE, throwUserError

  -- purely for backwards compatibility
  , {-# DEPRECATED "Use MonadError.IO.IOError.AsIOError( _IOErr ) instead" #-}
    AsIOError( _IOErr, _IOError )
  , {-# DEPRECATED "Use MonadError.IO.IOError.IOError instead" #-}
    IOError
  , {-# DEPRECATED "Use MonadError.IO.IOError.~~ instead" #-} (~~)
  , {-# DEPRECATED "Use MonadError.IO.IOError.ioErr instead" #-} ioErr
  , {-# DEPRECATED "Use MonadError.IO.IOError.ioeErrorString instead" #-} ioeErrorString
  , {-# DEPRECATED "Use MonadError.IO.IOError.ioeFilename instead" #-} ioeFilename
  , {-# DEPRECATED "Use MonadError.IO.IOError.ioeLocation instead" #-} ioeLocation
  , {-# DEPRECATED "Use MonadError.IO.IOErr.isNoSuchThingError instead" #-} isNoSuchThingError
  , isPermError
  , {-# DEPRECATED "Use MonadError.IO.IOErr.squashInappropriateTypeT instead" #-}
    squashInappropriateTypeT
  , {-# DEPRECATED "Use MonadError.IO.IOErr.squashIOErrs instead" #-}
    squashIOErrs
  , {-# DEPRECATED "Use MonadError.IO.IOErr.squashNoSuchThing instead" #-}
    squashNoSuchThing
  , {-# DEPRECATED "Use MonadError.IO.IOErr.squashNoSuchThingT instead" #-}
    squashNoSuchThingT
  , {-# DEPRECATED "Use MonadError.IO.IOErr.unsquashNoSuchThing' instead" #-}
    unsquashNoSuchThing'
  )
where

import Base0

-- base --------------------------------

import qualified  System.IO.Error  as  SysIOError

import System.IO.Error  ( userError )

-- more-unicode ------------------------

import Data.MoreUnicode.Bool    ( 𝔹 )
import Data.MoreUnicode.Either  ( pattern 𝓛, pattern 𝓡 )
import Data.MoreUnicode.Monad   ( (≫) )

------------------------------------------------------------
--                     local imports                      --
------------------------------------------------------------

import MonadError             ( ѥ )
import MonadError.IO.IOError  ( AsIOError( _IOErr, _IOError ), IOError, (~~)
                              , ioeErrorString, ioeFilename, ioeLocation, ioErr
                              , ioErrEx
                              )
import MonadError.IO.IOErr    ( isNoSuchThingError, isPermissionDeniedError
                              , squashInappropriateTypeT, squashIOErrs
                              , squashNoSuchThing, squashNoSuchThingT
                              , unsquashNoSuchThing'
                              )

-------------------------------------------------------------------------------

{-| create an AsIOError for a user error, given a string -}
userE ∷ (AsIOError ε, HasCallStack) => String → ε
userE = (_IOErr #) ∘ userError

----------------------------------------

{- | raise an IOError in the IO Monad -}
ioError ∷ ∀ α μ . MonadIO μ => IOError → μ α
ioError = liftIO ∘ SysIOError.ioError ∘ ioErrEx

----------------------------------------

{-| given a message, throw a @UserError@ into a @MonadError@ -}
throwUserError ∷ ∀ ε τ α η . (Printable τ, AsIOError ε, MonadError ε η) =>
                 τ → η α
throwUserError = throwError ∘ userE ∘ toString


----------------------------------------

{-| throw an ε into IO as a user error -}
ԙ ∷ ∀ ε α μ . (MonadIO μ, Printable ε) ⇒ ExceptT ε μ α → μ α
ԙ f = ѥ f ≫ \ case
         𝓛 e → ioError (userE $ toString e)
         𝓡 r → return r

-- DEPRECATED ------------------------------------------------------------------

{-# DEPRECATED isPermError "use `MonadError.IO.IOErr.isPermissionDeniedError`" #-}
isPermError ∷ AsIOError ε => ε → 𝔹
isPermError = isPermissionDeniedError

-- that's all, folks! ----------------------------------------------------------
