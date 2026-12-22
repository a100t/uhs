module CallbackProbe where
import Uhs.Callback
import Control.Exception (bracket)
import Data.IORef
import Foreign.C.String (CString,newCString)

foreign import ccall "uhs_callback_string" fire :: Int -> CString -> IO Int

main = do
  ref <- newIORef (0::Int)
  let message = replicate 12000 'x' ++ "\955"
      receive s = modifyIORef' ref (+length s)
  text <- newCString message
  key <- bracket (registerStringCallback receive) releaseStringCallback (\k -> do
    fire k text >>= print
    bracket (registerStringCallback (\s -> do { _ <- fire k text; receive s })) releaseStringCallback
      (\inner -> fire inner text >>= print)
    return k)
  fire key text >>= print
  readIORef ref >>= print
