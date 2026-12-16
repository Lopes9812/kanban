module Persistence (loadBoard, saveBoard, saveText) where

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
        readText handle = do
            hSetEncoding handle utf8_bom
            hGetContents' handle

-- Check the data before opening the destination for writing.
saveBoard :: FilePath -> Board -> IO (Either String ())
saveBoard path board =
    case validateBoard board of
        Left err -> return (Left err)
        Right () -> saveText path (boardToCSV board)

saveText :: FilePath -> String -> IO (Either String ())
saveText path text = do
    result <- tryIOError (withFile path WriteMode writeText)
    case result of
        Left err -> return (Left (show err))
        Right () -> return (Right ())
    where
        writeText handle = do
            hSetEncoding handle utf8
            hPutStr handle text
