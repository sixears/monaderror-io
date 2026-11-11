{-| An `IOError` data type to capture a callstack with an error; some functions
    for working with that and an `AsIOError` class for datatypes that may be
    an `IOError` or not.
 -}
module MonadError.IO.IOError
  ( AsIOError(..), IOError
  , (~~), ioeAdd
  , ioeErrorString, ioeFilename, ioeHandle, ioeLocation, ioeType, ioeEx
  , ioErr, ioErrEx
  )
where

import Base0

-- base --------------------------------


import Control.Exception.Base  ( IOException )
import Data.Maybe              ( fromMaybe )
import GHC.Generics            ( Generic )
import System.IO               ( FilePath, Handle )
import System.IO.Error         ( IOErrorType
                               , ioeGetErrorString, ioeGetErrorType
                               , ioeGetFileName, ioeGetHandle, ioeGetLocation
                               , ioeGetErrorType, mkIOError
                               )

-- deepseq -----------------------------

import Control.DeepSeq  ( NFData( rnf ), rwhnf )

-- has-callstack -----------------------

import HasCallstack  ( HasCallstack( callstack ) )

-- more-unicode ------------------------

import Data.MoreUnicode.Functor  ( (⊳) )
import Data.MoreUnicode.Lens     ( (⩼) )
import Data.MoreUnicode.Maybe    ( 𝕄, pattern 𝓙 )
import Data.MoreUnicode.String   ( 𝕊 )

-- text-printer ------------------------

import qualified  Text.Printer  as  P

-------------------------------------------------------------------------------

{-| Things that can be added to an `IOError`; such as a filepath or a
    filehandle.  Note that the `ioeAdd` / `(~~)` functions will only make the
    addition/update _if the original value is `Nothing`_. -}
class IOEAddable α where
  {-| Provide a value for one of IOError's attributes; e.g., its
      filename or handle; note that if the attribute already has a value
      (is `Just _`); then no change is made. -}
  ioeAdd ∷ AsIOError ε => α → IOError → ε
  {-| alias for `ioeAdd` with argument order reversed -}
  (~~) ∷ AsIOError ε => IOError → α → ε
  (~~) = flip ioeAdd

{-| an `IOError` has an embedded filepath (which may or may not be used in error
    messages, depending on the type of the error) -}
instance IOEAddable FilePath where
  ioeAdd f (IOErr e cs) =
    let e' = mkIOError (ioeGetErrorType e) (ioeGetLocation e)
                       (ioeGetHandle e) (𝓙 $ fromMaybe f (ioeGetFileName e))
     in _IOError # IOErr e' cs

{-| an `IOError` has an embedded filehandle (which may or may not be used in
    error messages, depending on the type of the error) -}
instance IOEAddable Handle where
  ioeAdd h (IOErr e cs) =
    let e' = mkIOError (ioeGetErrorType e) (ioeGetLocation e)
                       (𝓙 $ fromMaybe h (ioeGetHandle e)) (ioeGetFileName e)
     in _IOError # IOErr e' cs

------------------------------------------------------------

{-| an `IOError` is an `IOException` with a callstack -}
data IOError = IOErr { unErr ∷ IOException, _callstack ∷ CallStack }
  deriving (Generic,Show)

----------

instance NFData IOError where
  rnf (IOErr ioe cs) = rnf (rwhnf ioe, rnf cs)

----------

instance HasCallstack IOError where
  callstack = lens _callstack (\ ioe cs → ioe { _callstack = cs })

----------

{-| equality on an `IOError` is based purely on its `IOException` (callstack is
    ignored -}
instance Eq IOError where
  (IOErr e _) == (IOErr e' _) = e == e'

----------

instance Exception IOError

----------

instance Printable IOError where
  print = P.string ∘ show ∘ unErr

------------------------------

{-| create an `IOError` from an 'IOException` (callstack is added implicitly) -}
ioErr ∷ HasCallStack => IOException → IOError
ioErr e = IOErr e callStack

------------------------------

{-| extrace the `IOException` from the `IOError` -}
ioErrEx ∷ IOError → IOException
ioErrEx = unErr

------------------------------------------------------------

{-| things that may or may not be an `IOError` -}
class AsIOError e where
  {-| convert to `IOError`, if possible -}
  _IOError ∷ HasCallStack => Prism' e IOError
  {-| convert to `IOException`, if possible -}
  _IOErr   ∷ HasCallStack => Prism' e IOException
  _IOErr   = _IOError ∘ _IOErr

----------

{-| obvs., an `IOError` is always an `AsIOError` -}
instance AsIOError IOError where
  _IOError = id
  _IOErr   = prism' ioErr (𝓙 ∘ unErr)

----------------------------------------

{-| the filename in the error, if this this in an `IOError` and it has a
    filename -}
ioeFilename ∷ AsIOError ε => ε → 𝕄 FilePath
ioeFilename e = join $ ioeGetFileName ⊳ e ⩼ _IOErr

----------------------------------------

{-| the handle in the error, if this this in an `IOError` and it has a handle -}
ioeHandle ∷ AsIOError ε => ε → 𝕄 Handle
ioeHandle e = join $ ioeGetHandle ⊳ e ⩼ _IOErr

----------------------------------------

{-| the type of the error, if this this in an `IOError` -}
ioeType ∷ AsIOError ε => ε → 𝕄 IOErrorType
ioeType e = ioeGetErrorType ⊳ e ⩼ _IOErr

----------------------------------------

{-| the "location" of the error (as a `String`), if this this in an `IOError` -}
ioeLocation ∷ AsIOError ε => ε → 𝕄 𝕊
ioeLocation e = ioeGetLocation ⊳ e ⩼ _IOErr

----------------------------------------

{-| the error string of the error, if this this in an `IOError` -}
ioeErrorString ∷ AsIOError ε => ε → 𝕄 𝕊
ioeErrorString e = ioeGetErrorString ⊳ e ⩼ _IOErr

----------------------------------------

{-| the embedded IOException (dropping the callstack) (for, e.g., re-throwing -}
ioeEx ∷ AsIOError ε => ε → 𝕄 IOException
ioeEx e = e ⩼ _IOErr

-- that's all, folks! ----------------------------------------------------------
