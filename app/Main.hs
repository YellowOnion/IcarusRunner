#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

import System.Directory
import System.Process (interruptProcessGroupOf)
import System.Process.Typed hiding (closed)
import System.IO

import Control.Monad
import Data.Maybe
import Data.Function
import Control.Concurrent
import Control.Concurrent.Async

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BSL

import System.Posix.Signals
import System.Environment (getArgs)
import System.Exit

import qualified VDF
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.IO as T
import Text.Megaparsec hiding (token, eof, try)

import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.Lazy.Encoding as TLE
  
import Control.Exception (try, throwIO)
  
import System.IO.Error (isEOFError, isIllegalOperation)

bsToText :: BSL.ByteString -> T.Text
bsToText = TL.toStrict . TLE.decodeUtf8With TEE.lenientDecode

wORKING_DIRECTORY = "/home/daniel/Games/Icarus"
aPPID :: T.Text
aPPID = "2089300"

dEPOTID :: T.Text
dEPOTID = "2089301"

icarusProc extraArgs
  = setEnv [ ("WINEPREFIX", pWD ++ "/pfx" )
           , ("WINEDEBUG", "-all") ]
  $ setStdin nullStream
  $ setStdout createPipe
  $ setStderr createPipe
  $ setCreateGroup True
  $ proc "wine" $ [ "game/Icarus/Binaries/Win64/IcarusServer-Win64-Shipping.exe"
                  , "-Log"
                  , "-SteamServerName=Your Mums Gay"
                  , "-PORT=17777"
                  , "-QueryPort=27015"
                  ] ++ extraArgs
  where pWD = wORKING_DIRECTORY


steamcmdProc extraArgs
  = setStdin nullStream
  $ setStdout createPipe
  $ setStderr createPipe
  $ proc "steamcmd" $ [ "+force_install_dir", wORKING_DIRECTORY ++ "/game"
                      ,  "+login",  "anonymous"
                      , "+app_info_update", "1" ]
                      ++ extraArgs ++
                      [ "+exit" ]


interruptProcess = interruptProcessGroupOf . unsafeProcessHandle


doUpdate log = do
  putStrLn "starting update"
  withProcessWait (steamcmdProc
    [ "+@sSteamCmdForcePlatformType", "windows"
    , "+app_update", T.unpack aPPID
    ]) $ \p -> do
    void . forkIO $ pump (getStdout p) B8.putStrLn
    void . forkIO $ pump (getStderr p) (B8.hPutStrLn stderr)
    void $ waitExitCode p
  where
    pump h f = go
      where go = (try $ B8.hGetLine h) >>= \case
              Left e
                | isEOFError e || isIllegalOperation e
                  -> pure ()
                | otherwise
                  -> throwIO e
              Right buf -> do
                void $ log buf
                void $ f buf
                go

        
checkForUpdate :: IO Bool
checkForUpdate = do
  putStrLn "checking for update"
  (_, out) <- readProcessInterleaved $ steamcmdProc
    [ "+app_info_print", T.unpack aPPID ]

  appManifest <- T.readFile $ "game/steamapps/appmanifest_" ++ T.unpack aPPID ++ ".acf"

  let
    appidLiteral = "\"" <> aPPID  <> "\""
    end         = not . T.isPrefixOf (T.pack "Unloading Steam API")
    vdftext = T.unlines . takeWhile end . dropWhile (/= appidLiteral) . T.lines $ bsToText out
    aipEither = parse VDF.doc "steamcmd/app_info_print" vdftext

    latest = case aipEither of
      Left _ -> Left "steamcmd/app_info_print failed for some reason, skipping"
      Right doc -> case VDF.lookupPath [aPPID, "depots", dEPOTID, "manifests", "public", "gid"] doc of
        Nothing -> Left "can't find depot, skipping update check"
        Just (VDF.Str s) -> Right s
        Just _ -> Left "returned object not string, from app_info_print"

    current = case parse VDF.doc "appmanifest acf" appManifest of
      Left _ -> Left "bad appmanifest acf"
      Right doc -> case VDF.lookupPath ["AppState", "InstalledDepots", dEPOTID, "manifest"] doc of
        Nothing -> Left "can't find depot manifest in acf"
        Just (VDF.Str s) -> Right s
        Just _ -> Left "returned object not string, from acf"

  case (latest, current) of
    (Left a, _) -> putStrLn a >> return False
    (_, Left a) -> putStrLn a >> return False
    (Right a, Right b) -> do
      T.putStrLn $ "Versions: latest " <> a <> ", current " <> b <> ", "  <> (if a /= b then "Needs update" else "Nothing to do")
      return (a /= b)

data Loop = ShouldQuit | CheckUpdate | ForceUpdate | UnexpectedClose deriving (Eq, Show)

main :: IO ()
main = do
  listToMaybe <$> getArgs >>= \case
    Just head
      | head == "check" -> do
          void $ checkForUpdate
          exitSuccess
      | head == "update" -> do
          doUpdate $ const (return ())
          exitSuccess
    _ -> return ()

  dir <- getCurrentDirectory
  when (dir /= wORKING_DIRECTORY) $ setCurrentDirectory wORKING_DIRECTORY
  icarusMVar <- newEmptyMVar 

  shouldQuitMVar <- newEmptyMVar
  void $ installHandler keyboardSignal (Catch $ putMVar shouldQuitMVar ()) Nothing

  signalUpdateMVar <- newEmptyMVar
  void $ installHandler sigHUP (Catch $ putMVar signalUpdateMVar ()) Nothing

  logHandle <- openFile "icarus.log" WriteMode
  logMVar <- newMVar ()
  let
    lineToLogFile s = takeMVar logMVar >> B8.hPutStrLn logHandle s >> putMVar logMVar ()
    loopUntilQuit :: IO () -> IO ()
    loopUntilQuit f = do
          shouldNotQuit <- isEmptyMVar shouldQuitMVar
          f
          when shouldNotQuit (loopUntilQuit f)

    pump :: (Process () Handle Handle -> Handle) -> (BS.ByteString -> IO ()) -> IO ()
    pump getH f = do
      loopUntilQuit $ do
        icarus <- readMVar icarusMVar
        let
          h = getH icarus
          go = B8.hGetLine h & try >>= \case
            Left e
                | isEOFError e || isIllegalOperation e
                  -> pure ()
                | otherwise
                  -> throwIO e
            Right buf -> void $ f buf >> go
        go

  void . forkIO $ pump getStdout lineToLogFile
  void . forkIO $ pump getStderr lineToLogFile 

  checkForUpdate >>= flip when (doUpdate lineToLogFile)

  let
    startIcarus = do
      putStrLn "starting Icarus"
      startProcess (icarusProc []) >>= putMVar icarusMVar

    waitStopIcarus = do
      p <- readMVar icarusMVar
      void $ waitExitCode p
      stopProcess p -- Needed for clean up? 
      void $ takeMVar icarusMVar

    stopUpdateRestart = do
      icarus <- readMVar icarusMVar
      interruptProcess icarus
      waitStopIcarus
      doUpdate lineToLogFile
      startIcarus

      
    mainLoop = 
           Concurrently (readMVar shouldQuitMVar        >> return ShouldQuit)
       <|> Concurrently (threadDelay (10*60*1000*1000) >> return CheckUpdate)
       <|> Concurrently (takeMVar signalUpdateMVar     >> return ForceUpdate)
       <|> Concurrently (waitStopIcarus                >> return UnexpectedClose)
        & runConcurrently >>= \case
        ShouldQuit -> do
          putStrLn "Received SIGINT, quitting"
          tryTakeMVar icarusMVar >>= \case
            Just icarus -> interruptProcess icarus
            Nothing -> putStrLn "Server already down?"
              
        UnexpectedClose -> do
          void $ takeMVar icarusMVar
          tryTakeMVar shouldQuitMVar >>= \case
            Just () -> putStrLn "Icarus has ended"
            Nothing -> do
              putStrLn "Unexpected close"
              putStrLn "starting Icarus"
              startIcarus
              mainLoop
                  
        ForceUpdate -> do
          putStrLn "Received SIGHUP, Forced update"
          stopUpdateRestart
          mainLoop
              
        CheckUpdate -> do
          shouldUpdate <- checkForUpdate
          when shouldUpdate $ do
            putStrLn "Update needed, shutting down"
            stopUpdateRestart
          mainLoop

  startIcarus
  mainLoop
  putStrLn "exiting app"
  tryTakeMVar icarusMVar >>= \case
    Just icarus -> do
      putStrLn "waiting for Icarus"
      interruptProcess icarus
      void $ waitExitCode icarus
    Nothing -> return ()
    
  putStrLn "done"
    
