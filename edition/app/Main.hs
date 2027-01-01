{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception
import Control.Monad (foldM, forM_, unless, when, void)
import Data.IORef
import Data.Int (Int32)
import Data.List (isInfixOf)
import Data.Word (Word32, Word64)
import Foreign.Ptr (Ptr, nullPtr, wordPtrToPtr)
import Foreign.C.String (CWString, withCWString)
import GHC.Clock (getMonotonicTimeNSec)
import GameIO.Graphics qualified as G
import GameIO.Platform qualified as P
import GameIO.Platform.Borderless (withBorderlessToggle)
import GameIO.Platform.Icon (withWindowIcon)
import Stillroom.Desk qualified as D
import Stillroom.Ink qualified as Ink
import Stillroom.Listening qualified as L
import Stillroom.Window qualified as W
import Stillroom.Room qualified as R
import Stillroom.Print qualified as Print
import System.Directory
import System.Environment
import System.FilePath
import System.IO (hClose,hPutStr,openTempFile,stderr,hPutStrLn,readFile')
import System.IO.Error (catchIOError,tryIOError)
import Stillroom.Route (line, mood)

-- Wait on the same GUI thread that owns the queue. The sound device has
-- its own worker. No renderer polling or 60 Hz timer is needed on the desk.
foreign import ccall safe "MsgWaitForMultipleObjectsEx"
  waitForInput :: Word32 -> Ptr () -> Word32 -> Word32 -> Word32 -> IO Word32
foreign import ccall safe "MessageBoxW"
  messageBox :: Ptr () -> CWString -> CWString -> Word32 -> IO Int

-- Each HGIO window owns its class. The system hand belongs only to the
-- picture, leaving the frame, borders and other applications untouched.
foreign import ccall safe "LoadCursorW"
  loadCursor :: Ptr () -> Ptr () -> IO (Ptr ())
foreign import ccall safe "SetClassLongPtrW"
  classPointer :: Ptr () -> Int32 -> Ptr () -> IO (Ptr ())

withHand :: P.Window -> IO a -> IO a
withHand win action = do
  hwnd <- P.nativeWindowHandle win
  hand <- loadCursor nullPtr (wordPtrToPtr 32649) -- IDC_HAND
  let replace = classPointer hwnd (-12) -- GCLP_HCURSOR
  if hand == nullPtr then action else bracket (replace hand) replace (const action)

data Assets = Assets FilePath FilePath FilePath
data Stage = Stage !G.Renderer !Print.Press !Ink.Brush
data Run = Everyday | Verify FilePath

main :: IO ()
main = do
  args <- getArgs
  let action = do
        root <- takeDirectory <$> getExecutablePath
        let local = root </> "prints"
        hasArt <- doesFileExist (local </> "sky.png")
        let a = Assets local (root </> "music") (root </> "resources")
        case args of
          ["--prints",p,fm,ui,out] -> proofs (Assets p fm ui) out
          ["--proof",out] -> proofs a out
          ["--without-sound",out] -> withSound (Assets local (root </> "absent") (root </> "resources")) R.start $ \deck ->
            case deck of Nothing -> writeFile out "silent fallback OK\n"; Just _ -> fail "expected missing audio"
          ["--verify",out] -> run (Verify out) a
          ["--studio",p,fm,ui,out] -> run (Verify out) (Assets p fm ui)
          [] | hasArt -> run Everyday a
             | otherwise -> fail "Missing prints/sky.png. Extract the complete Stillroom folder first."
          _ -> fail "Usage: Stillroom [--proof DIR | --verify DIR]"
  if null args then action `catch` report else action
  where
    report :: SomeException -> IO ()
    report e = do
      let note = "Stillroom could not open.\n\n" ++ displayException e
      withCWString note $ \s -> withCWString "Stillroom" $ \title ->
        void (messageBox nullPtr s title 0x10)

withStage :: Assets -> G.Renderer -> (Stage -> IO a) -> IO a
withStage (Assets prints _ _) r use =
  Print.withPress r (prints </>) $ \press ->
  Ink.withBrush r $ \brush -> use (Stage r press brush)

frame :: Stage -> D.Point -> Bool -> R.Room -> IO G.Frame
frame (Stage _ press brush) size ok r =
  Print.printAt press size (R.window r) (Ink.overlay brush (D.layout size) ok (R.desk r))

proofs :: Assets -> FilePath -> IO ()
proofs a folder = do
  createDirectoryIfMissing True folder
  G.withOffscreenRenderer $ \renderer -> withStage a renderer $ \stage -> do
    writeFile (folder </> "adapter.txt") (G.rendererAdapterName renderer ++ "\n")
    let size = (1408,792)
        click = P.WindowPointerButton P.PointerLeft True 450 240
        tick = R.elapse
        toggle r = fst (R.reduce size r click)
        ride = toggle R.start
        point = tick 4789000000 ride
        closed = tick 600000000 (toggle point)
        snap ok name wh r = frame stage wh ok r >>= \f -> Print.photograph renderer wh f (folder </> name <.> "png")
        shot = snap True
        act r e = fst (R.reduce size r e)
        clear = tick 5000000000 R.start
        night = tick 600000000 (toggle (tick 130000000000 ride))
        edge r = act r (P.WindowPointerMoved 1136 740)
        button = P.WindowPointerButton P.PointerLeft True
    shot "desk" size R.start
    shot "clear" size clear
    shot "edge" size (edge clear)
    shot "level" size (act clear (P.WindowPointerWheel 0 120 450 240))
    shot "mute" size (act (edge clear) (button 1136 740))
    shot "full" size (act R.start (button 1347 740))
    snap False "silent" size R.start
    shot "sun" size point
    shot "paper" size closed
    shot "rain" size (tick 56000000000 ride)
    shot "moon" size (tick 130000000000 ride)
    shot "night" size (edge night)
    shot "harbour" size (tick 345000000000 ride)
    shot "bridge" size (tick 121000000000 ride)
    shot "pier" size (tick 758000000000 ride)
    shot "last" size (tick 880000000000 ride)
    shot "tall" (500,890) R.start
    shot "small" (768,432) R.start
    shot "wide" (1600,632) point

stateFile :: IO FilePath
stateFile = do
  home <- getXdgDirectory XdgData "Stillroom/3"
  createDirectoryIfMissing True home
  pure (home </> "window")

readRoom :: FilePath -> IO R.Room
readRoom path = do
  result <- tryIOError (readFile' path)
  pure $ case result of
    Right content | Just room <- R.recall content -> room
    _ -> R.start

-- Keep the old bookmark intact until the replacement has closed successfully.
saveRoom :: FilePath -> R.Room -> IO ()
saveRoom path r = catchIOError write (\_ -> pure ())
  where
    write = bracketOnError (openTempFile (takeDirectory path) "window.tmp")
      (\(name,h) -> hClose h `finally` removeFile name)
      (\(name,h) -> do
        hPutStr h (R.remember r)
        hClose h
        renameFile name path)

withSound :: Assets -> R.Room -> (Maybe L.Listening -> IO a) -> IO a
withSound (Assets _ dir _) room use = do
  entered <- newIORef False
  let ready deck = writeIORef entered True >> use (Just deck)
      fallback (e :: SomeException) = do
        running <- readIORef entered
        if running || isAsync e then throwIO e else do
          void (tryIOError (hPutStrLn stderr (displayException e)))
          use Nothing
  L.withListening (takeDirectory dir </> "instrument") (dir </> "shore.wav")
    (R.cursor room) (mood (W.tide (R.window room) line)) ready `catch` fallback
  where isAsync e = case fromException e :: Maybe SomeAsyncException of Just _ -> True; _ -> False

run :: Run -> Assets -> IO ()
run mode a@(Assets _ _ ui) = do
  (path,openWindow) <- case mode of
    Everyday -> do
      file <- stateFile
      pure (file,P.withDeferredWindow)
    Verify dir -> do
      createDirectoryIfMissing True dir
      pure (dir </> "check.position",P.withWindowVisibility False)
  bookmark <- case mode of
    Verify _ -> pure R.start
    Everyday -> do
      current <- doesFileExist path
      R.awaitFocus <$> if current then readRoom path else do
        old <- getXdgDirectory XdgData "Stillroom/2"
        readRoom (old </> "window")
  let config = P.WindowConfig "Stillroom" 1200 675
  openWindow config $ \win ->
    withHand win $
    withWindowIcon win (ui </> "stillroom.ico") $
    withBorderlessToggle win $ \toggle ->
    G.withRenderer win $ \renderer ->
    withStage a renderer $ \stage@(Stage _ press _) -> do
     Print.restore press (R.window bookmark)
     withSound a bookmark $ \deck -> do
      P.setWindowMinimumSize win 640 360
      let initial = case deck of
            Nothing | not (R.showTools bookmark) -> R.showLevel bookmark
            _ -> bookmark
          note msg = case mode of
            Verify dir -> appendFile (dir </> "check.txt") (msg ++ "\n")
            Everyday -> pure ()
          health = case deck of Nothing -> pure "no audio"; Just track -> L.audioHealth track
          soundOK = maybe (pure False) L.isPlaying deck
          mix room = forM_ deck $ \track ->
            L.setMix track (case mode of Everyday -> R.gainOf room; Verify _ -> 0)
              (0.84*realToFrac (W.openness (R.window room))) (mood (W.tide (R.window room) line))
          save r = do
            frameNumber <- maybe (pure (R.cursor r)) L.musicFrame deck
            let marked = R.checkpoint frameNumber r
            saveRoom path marked
            pure marked
          control r effect = case effect of
            R.Grab yes -> P.setPointerCapture win yes
            R.Fullscreen -> toggle
            R.Save -> void (save r)
            R.Quit -> pure ()
          dispatch presented size (r,stop) event
            | stop = pure (r,True)
            | otherwise = do
              let (next,tasks) = R.reduceOn presented size r event
              mapM_ (control next) tasks
              pure (next,R.Quit `elem` tasks)
      case mode of
        Everyday -> P.showWindow win
        Verify dir -> writeFile (dir </> "check.txt") ("Vulkan " ++ G.rendererAdapterName renderer ++ "\n")
      size0 <- P.windowFramebufferSize win
      mix initial
      lastSave <- newIORef 0
      epoch <- getMonotonicTimeNSec
      let loop :: Word64 -> R.Room -> D.Point -> Bool -> Int -> Int -> [(Word64,P.WindowEvent)] -> IO ()
          loop previous before oldSize dirty !count !idle script = do
            raw <- P.pollWindowEventsStamped win
            now <- getMonotonicTimeNSec
            let elapsed = now-epoch
                (due,later) = span ((<=elapsed) . fst) script
                real = case mode of Everyday -> raw; Verify _ -> []
                -- Never arm a hit area from an unpresented or resized frame.
                visibleAt dims
                  | dirty || dims /= oldSize || fst oldSize <= 0 || snd oldSize <= 0 = D.Clear
                  | otherwise = R.targets before
                -- Use host event stamps in dispatch order. Bad or old stamps
                -- must neither rewind the room nor exceed this sample.
                handleEvent (r,stop,stamp,bounds) event = do
                  let at = max stamp (min now (P.windowEventTimeNSec event))
                  let dims = case P.windowEvent event of
                        P.WindowResized x y | x>0 && y>0 -> (x,y)
                        _ -> bounds
                  (s,done) <- dispatch (visibleAt dims) dims (R.elapse (at-stamp) r,stop) (P.windowEvent event)
                  pure (s,done,at,dims)
            (mid,stop,stamp,currentSize) <- foldM handleEvent (before,False,previous,oldSize) real
            (room,quit) <- foldM (dispatch (visibleAt currentSize) currentSize) (R.elapse (now-stamp) mid,stop) (map snd due)
            size@(w,h) <- P.windowFramebufferSize win
            let riding = W.aspect (R.window room)==W.Riding
                redraw = dirty || size/=oldSize || R.changed before room ||
                         not (null due) || any invalidate real
                visible = w>0 && h>0
                paint = redraw && visible && not quit
                steady = elapsed>=3800000000 && elapsed<=4630000000
                idles = if steady && paint then idle+1 else idle
            when (W.aspect (R.window before)/=W.aspect (R.window room)) $
              P.setPointerVisible win (not riding)
            since <- readIORef lastSave
            when (elapsed-since >= 60000000000 && not quit) $ do
              void (save room)
              writeIORef lastSave elapsed
            when (R.window before /= R.window room
                  || R.gainOf room /= R.gainOf before) (mix room)
            pending <- if paint then do
              ok <- if R.showTools room then soundOK else pure False
              status <- frame stage size ok room >>= G.renderFrame renderer
              pure (status /= G.FramePresented && status /= G.FrameMinimized)
              else pure False
            unless (null due) $ do
              status <- health
              note (show elapsed ++ " " ++ show (map snd due) ++ " " ++ show (R.window room) ++ " " ++ status)
            if quit then do
              marked <- save room
              case mode of
                Everyday -> pure ()
                Verify _ -> do
                  saved <- readRoom path
                  status <- health
                  note ("frames=" ++ show count ++ " still-submissions=" ++ show idles ++ " " ++ status)
                  unless (count>10 && idles==0 && R.remember saved==R.remember marked && R.cursor saved>0 &&
                          W.watched (R.window room)>0 && "starved=0 " `isInfixOf` status)
                    (fail "Look at check.txt")
                  note "OK"
              else do
                end <- getMonotonicTimeNSec
                let cost = end-now
                    busy = (R.awake room && visible) || pending
                if busy
                  then when (cost < 16666667) (threadDelay (fromIntegral ((16666667-cost) `div` 1000)))
                  else do
                    let timeout = min (if visible then R.sleepMillis room else 60000) $ case later of
                          [] -> 60000
                          ((at,_):_) -> 1 + ((at-min at (end-epoch)) `div` 1000000)
                    case mode of
                      Everyday -> void (waitForInput 0 nullPtr (fromIntegral (max 1 timeout)) 0x04ff 4)
                      Verify _ -> threadDelay (fromIntegral timeout*1000)
                loop now room size pending (if paint then count+1 else count) idles later
          invalidate e = case P.windowEvent e of
            P.WindowResized{} -> True
            P.WindowFocusChanged{} -> True
            P.WindowPointerButton P.PointerLeft True _ _ -> True
            _ -> False
          click = P.WindowPointerButton P.PointerLeft True 302 128
          trial = [(100000000,P.WindowPointerMoved 968 631)
                  ,(200000000,click),(1750000000,click),(1980000000,click)
                  ,(2650000000,P.WindowFocusChanged False)
                  ,(4700000000,P.WindowFocusChanged True),(4820000000,click)
                  ,(5700000000,click),(6160000000,P.WindowPointerWheel 0 120 450 240)
                  ,(6220000000,P.WindowPointerMoved 968 631),(6300000000,P.CloseRequested)]
      loop epoch initial size0 True 0 0 (case mode of Everyday -> []; Verify _ -> trial)
