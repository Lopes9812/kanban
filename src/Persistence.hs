module Persistence (loadBoard, saveBoard, saveText) where

import Control.Exception (bracketOnError)
import System.Directory (removeFile, renameFile)
import System.FilePath (takeDirectory)
import System.IO
import System.IO.Error (tryIOError)
import Domain (validateBoard)
import Model
import Parsing

-- Read the whole file before the handle closes, including possible IO errors.
loadBoard :: FilePath -> IO (Either String Board)
loadBoard path = do
    result <- tryIOError (withFile path ReadMode readText)
    case result of
        Left err -> return (Left (show err))
        Right text -> return (parseBoard text)
    where
        readText :: Handle -> IO String
        readText handle = do
            hSetEncoding handle utf8_bom
            hGetContents' handle

-- Validate the board before writing any data.
saveBoard :: FilePath -> Board -> IO (Either String ())
saveBoard path board =
    case validateBoard board of
        Left err -> return (Left err)
        Right () -> saveText path (boardToCSV board)

saveText :: FilePath -> String -> IO (Either String ())
saveText path text = do
    result <- tryIOError (bracketOnError openTemp cleanup writeText)
    case result of
        Left err -> return (Left ("Could not save " ++ path ++ ": " ++ show err))
        Right () -> return (Right ())
    where
        -- Keep the temporary file beside the original so one rename replaces it.
        openTemp :: IO (FilePath, Handle)
        openTemp = openTempFile (takeDirectory path) "haskban.tmp"

        writeText :: (FilePath, Handle) -> IO ()
        writeText (temp, handle) = do
            hSetEncoding handle utf8
            hPutStr handle text
            hClose handle
            renameFile temp path

        cleanup :: (FilePath, Handle) -> IO ()
        cleanup (temp, handle) = do
            _ <- tryIOError (hClose handle)
            removeFile temp
