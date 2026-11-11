# Introduction

This module is to collect functions for working with the
`Control.Base.Exception.IOException` part of `MonadError.IO.IOError.IOError`
instances, where possible via the `MonadError.IO.IOError.AsIOError` class; and
is separated out in part so you can load it qualified, e.g., `as IOE`; and then
reference the functions as, e.g., `IOE.isUserError`.

```haskell top

{-# LANGUAGE OverloadedStrings #-}
module MonadError.IO.IOErr
  ( isIOErrorType

  , isAlreadyExistsError, isEOFError, isHardwareFaultError
  , isIllegalOperationError, isInappropriateTypeError, isInterruptedError
  , isInvalidArgumentError, isNoSuchThingError, isOtherError
  , isPermissionDeniedError, isProtocolError, isResourceBusyError
  , isResourceExhaustedError, isResourceVanishedError, isSystemError
  , isTimeExpiredError, isUnsatisfiedConstraintsError
  , isUnsupportedOperationError, isUserError

  , squashIOErrs, squashIOErrsB, squashIOErrsT

  , squashInappropriateTypeT

  , squashNoSuchThing, squashNoSuchThingT
  , unsquashNoSuchThing, unsquashNoSuchThing'
  )
where

```

# Imports

```haskell

import Base0

-- base --------------------------------

import Data.Foldable    ( any )
import System.IO        ( FilePath )
import System.IO.Error  ( IOErrorType
                        , doesNotExistErrorType, ioeGetErrorType, mkIOError )

-- lens --------------------------------

import Control.Lens.Fold     ( has )
import Control.Lens.Getter   ( to )
import System.IO.Error.Lens  ( _AlreadyExists, _EOF, _HardwareFault
                             , _IllegalOperation, _InappropriateType
                             , _Interrupted, _InvalidArgument, _NoSuchThing
                             , _OtherError, _PermissionDenied, _ProtocolError
                             , _ResourceBusy, _ResourceExhausted
                             , _ResourceVanished, _SystemError, _TimeExpired
                             , _UnsatisfiedConstraints, _UnsupportedOperation
                             , _UserError
                             )

-- more-unicode ------------------------

import Data.MoreUnicode.Bool     ( 𝔹, pattern 𝓕 )
import Data.MoreUnicode.Either   ( 𝔼, pattern 𝓛, pattern 𝓡 )
import Data.MoreUnicode.Functor  ( (⊳) )
import Data.MoreUnicode.Lens     ( (⩼) )
import Data.MoreUnicode.Maybe    ( 𝕄, pattern 𝓙, pattern 𝓝 )

```

# Local Imports

```haskell

import MonadError             ( splitMError )
import MonadError.IO.IOError  ( AsIOError( _IOErr, _IOError ), IOError )

```

<!-- ----------------------------------------------------------------------- -->

```haskell

{- | Given a `Foldable` of predicates that identify types of `IOError`, convert
     a possible AsIOError (in an `Either`, e.g., a `MonadError`) to a
    `MonadError` (for errors that have no matching predicate), a `Nothing` (for
     errors that do have a matching predicate) or a value (for non-errors).
-}
squashIOErrs ∷ ∀ ε α φ η .(AsIOError ε, MonadError ε η, Foldable φ) =>
               φ (IOError → 𝔹) → 𝔼 ε α → η (𝕄 α)
squashIOErrs ls (𝓛 e) | maybe 𝓕 (\ ps → any ($ ps) ls) (e ⩼ _IOError)
                                                              =  return 𝓝
squashIOErrs _  (𝓛 e)                                         =  throwError e
squashIOErrs _  (𝓡 r)                                         =  return $ 𝓙 r

------------------------------------------------------------

{-| `squashIOErrs` that takes an `ExceptT` (hence carrying the underlying monad
    through to the result).

    Used to build functions that drop some set of error types, e.g.,

    @
    λ> :t squashIOErrsT [isIOErrorType _NoSuchThing, isIOErrorType _UserError]
          ∷ (AsIOError ε, MonadError ε μ) => ExceptT ε μ α → μ (𝕄 α)
    @

    converts `_NoSuchThing` & `_UserError`s to `Nothing`; non-errors to `Just`
    values, and any other errors are thrown into the `MonadError`.

    You can write this as `squashIOErrsT [isNoSuchThingError, isUserError]`.
-}

```

For reasons beyond my ken, we cannot use (e.g.,)
`fmap isIOErrorType [_NoSuchThing, _UserError]`, hence we cannot build a
version of this that takes those prisms.

For the record, the error we see is

    • Couldn't match type: p0 () (f0 ())
                           -> p0 IOErrorType (f0 IOErrorType)
                     with: Prism' IOErrorType ()
      Expected: [Prism' IOErrorType ()]
        Actual: [p0 () (f0 ()) -> p0 IOErrorType (f0 IOErrorType)]

```haskell

squashIOErrsT ∷ ∀ ε α φ η . (Foldable φ, AsIOError ε, MonadError ε η) =>
                 φ (IOError → 𝔹) → ExceptT ε η α → η (𝕄 α)
squashIOErrsT es = join ∘ fmap (squashIOErrs es) ∘ splitMError

----------------------------------------

{- | Specialization of `squashIOErrs` to Bool; sending the positively identified
     errors to False. -}
squashIOErrsB ∷ ∀ ε φ μ . (AsIOError ε, MonadError ε μ, Foldable φ) =>
                φ (IOError → 𝔹) → 𝔼 ε 𝔹 → μ 𝔹
squashIOErrsB f = fmap (maybe 𝓕 id) ∘ squashIOErrs f

----------------------------------------

{-| Given a prism, build a `isErrorType` predicate; e.g.,
    `isIOErrorType _UserError`.  This is mostly used to build the list of
    functions below, e.g., `isUserError`; but is exported in case you have your
    own prism you'd like to use!
 -}

isIOErrorType ∷ AsIOError ε => Prism' IOErrorType () → ε → 𝔹
isIOErrorType e = has (_IOErr ∘ to ioeGetErrorType ∘ e)

```

The below functions are all just predicates on `AsIOError`, built to make using
them and reading them slightly more convenient than directly calling (e.g.,)
`isIOErrorType _AlreadyExists`.  See above that `fmap isIOErrorType` over a
foldable doesn't work.

```haskell

----------------------------------------

isAlreadyExistsError ∷ AsIOError ε => ε → 𝔹
isAlreadyExistsError = isIOErrorType _AlreadyExists

isEOFError ∷ AsIOError ε => ε → 𝔹
isEOFError = isIOErrorType _EOF

isHardwareFaultError ∷ AsIOError ε => ε → 𝔹
isHardwareFaultError = isIOErrorType _HardwareFault

isIllegalOperationError ∷ AsIOError ε => ε → 𝔹
isIllegalOperationError = isIOErrorType _IllegalOperation

isInappropriateTypeError ∷ AsIOError ε => ε → 𝔹
isInappropriateTypeError = isIOErrorType _InappropriateType

isInterruptedError ∷ AsIOError ε => ε → 𝔹
isInterruptedError = isIOErrorType _Interrupted

isInvalidArgumentError ∷ AsIOError ε => ε → 𝔹
isInvalidArgumentError = isIOErrorType _InvalidArgument

isNoSuchThingError ∷ AsIOError ε => ε → 𝔹
isNoSuchThingError = isIOErrorType _NoSuchThing

isOtherError ∷ AsIOError ε => ε → 𝔹
isOtherError = isIOErrorType _OtherError

isPermissionDeniedError ∷ AsIOError ε => ε → 𝔹
isPermissionDeniedError = isIOErrorType _PermissionDenied

isProtocolError ∷ AsIOError ε => ε → 𝔹
isProtocolError = isIOErrorType _ProtocolError

isResourceBusyError ∷ AsIOError ε => ε → 𝔹
isResourceBusyError = isIOErrorType _ResourceBusy

isResourceExhaustedError ∷ AsIOError ε => ε → 𝔹
isResourceExhaustedError = isIOErrorType _ResourceExhausted

isResourceVanishedError ∷ AsIOError ε => ε → 𝔹
isResourceVanishedError = isIOErrorType _ResourceVanished

isSystemError ∷ AsIOError ε => ε → 𝔹
isSystemError = isIOErrorType _SystemError

isTimeExpiredError ∷ AsIOError ε => ε → 𝔹
isTimeExpiredError = isIOErrorType _TimeExpired

isUnsatisfiedConstraintsError ∷ AsIOError ε => ε → 𝔹
isUnsatisfiedConstraintsError = isIOErrorType _UnsatisfiedConstraints

isUnsupportedOperationError ∷ AsIOError ε => ε → 𝔹
isUnsupportedOperationError = isIOErrorType _UnsupportedOperation

isUserError ∷ AsIOError ε => ε → 𝔹
isUserError = isIOErrorType _UserError

----------------------------------------

{- | Given an Either IOError α (typically, a MonadError IOError μ => μ α),
     convert a `_NoSuchThing` error (e.g., DoesNotExist) to a Nothing of Maybe α.
 -}
{-# DEPRECATED squashNoSuchThing "use `squashIOErrs [isNoSuchThingError]`" #-}
squashNoSuchThing ∷ ∀ ε α μ . (AsIOError ε, MonadError ε μ) => 𝔼 ε α → μ (𝕄 α)
squashNoSuchThing = squashIOErrs [isNoSuchThingError]

--------------------

{- | `squashNoSuchThing` for `ExceptT` -}
{-# DEPRECATED squashNoSuchThingT "use `squashIOErrsT [isNoSuchThingError]`" #-}
squashNoSuchThingT ∷ ∀ ε α μ . (AsIOError ε, MonadError ε μ) =>
                     ExceptT ε μ α → μ (𝕄 α)
squashNoSuchThingT = join ∘ fmap squashNoSuchThing ∘ splitMError

--------------------

{-| Turn a `𝕄 file` into a `MonadError AsIOError file` (where `𝓝` becomes a
    DoesNotExist error). -}
unsquashNoSuchThing ∷ ∀ ε τ α η .
                      (AsIOError ε,MonadError ε η,HasCallStack,Printable τ) =>
                      τ → FilePath → 𝕄 α → η α
unsquashNoSuchThing msg fp 𝓝 = throwError $
  _IOErr # mkIOError doesNotExistErrorType (toString msg) 𝓝 (𝓙 fp)
unsquashNoSuchThing _ _ (𝓙 x) = return x

--------------------

{-| Like `unsquashNoSuchThing`, but joins the error into an existing error
    context. -}
unsquashNoSuchThing' ∷ ∀ ε α τ η .
                       (Printable τ,AsIOError ε,MonadError ε η,HasCallStack) =>
                       (FilePath → η (𝕄 α)) → τ → FilePath → η α
unsquashNoSuchThing' f msg = join ∘ go f msg
                             where go f' m fp =
                                     unsquashNoSuchThing m fp ⊳ f' fp

----------------------------------------

{- | Given an MonadError AsIOError α (typically, a MonadError IOError μ => μ α),
     convert an "InappropriateType" error to a Nothing of Maybe α.
 -}
squashInappropriateType ∷ ∀ ε α μ .(AsIOError ε,MonadError ε μ)=> 𝔼 ε α→ μ (𝕄 α)
squashInappropriateType = squashIOErrs [isInappropriateTypeError]

--------------------

{- | `squashInappropriateType` for `ExceptT` -}
squashInappropriateTypeT ∷ ∀ ε α μ . (AsIOError ε, MonadError ε μ) =>
                           ExceptT ε μ α → μ (𝕄 α)
squashInappropriateTypeT = join ∘ fmap squashInappropriateType ∘ splitMError

```

<!---------------------------- that's all, folks! ----------------------------->
