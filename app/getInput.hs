{-# LANGUAGE OverloadedStrings, LambdaCase, ScopedTypeVariables #-}

import System.Directory (getHomeDirectory, listDirectory, doesFileExist)
import qualified Database.SQLite.Simple as DB
import Data.List (isSuffixOf)
import System.FilePath ((</>))
import qualified Network.HTTP.Client as H
import qualified Network.HTTP.Types.Header as H
import qualified Network.HTTP.Types.Status as H
import qualified Network.HTTP.Client.TLS as HT
import Control.Exception (bracket)
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy.Char8 as L8
import Text.Printf (printf)
import Control.Monad (when)

cookieQuery :: DB.Query
cookieQuery =
  "SELECT value \
  \FROM moz_cookies \
  \WHERE host = '.adventofcode.com' AND name = 'session' LIMIT 2;"

exactlyOne :: Show a => String -> String -> [a] -> IO a
exactlyOne _ _ [a] = return a
exactlyOne s _ []  = fail s
exactlyOne _ s xs  = fail $ s ++ ": " ++ show xs

getCookie :: IO String
getCookie = do
  firefoxBaseDir <- (</> ".mozilla/firefox") <$> getHomeDirectory
  profileDirs <- filter (isSuffixOf ".default") <$> listDirectory firefoxBaseDir
  defaultProfileDir <- exactlyOne
    "firefox default profile dir not found"
    "too many firefox default profile dir looking dirs found"
    profileDirs
  let dbPath = "file:" ++ firefoxBaseDir </> defaultProfileDir </> "cookies.sqlite?immutable=1"
  row <- bracket (DB.open dbPath) DB.close $ \conn ->
    (DB.query_ conn cookieQuery :: IO [DB.Only String])
  DB.Only cookie <- exactlyOne "cookie missing" "too many cookies i'm confused" row
  return cookie

downloadIfNeeded :: H.Manager -> B8.ByteString -> Int -> IO Bool
downloadIfNeeded manager cookie day = do
  let outputPath = printf "data/day-%02d-input.txt" day
  printf "checking %s... " outputPath
  alreadyDownloaded <- doesFileExist outputPath
  if alreadyDownloaded
    then do
      putStrLn "skipping"
      return True
    else do
      putStr "fetching... "
      request <- H.parseRequest ("https://adventofcode.com/2026/day/" ++ show day ++ "/input")
      response <- H.httpLbs request { H.requestHeaders = [(H.hCookie, cookie)] } manager
      case H.statusCode (H.responseStatus response) of
        200 -> do
          putStrLn "ok"
          L8.writeFile outputPath $ H.responseBody response
          return True
        s -> do
          printf "http %d\n" s
          return False

main :: IO ()
main = do
    cookie <- B8.pack . ("session=" ++) <$> getCookie
    manager <- H.newManager HT.tlsManagerSettings
    go manager cookie 1
  where
    go :: H.Manager -> B8.ByteString -> Int -> IO ()
    go manager cookie day = do
      ok <- downloadIfNeeded manager cookie day
      when ok $ go manager cookie (day + 1)
