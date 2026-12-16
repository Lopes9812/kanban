module Persistence (loadBoard, saveBoard, saveText) where

import System.Directory (removeFile, renameFile)
import System.FilePath (takeDirectory)
import System.IO
import System.IO.Error (tryIOError)
import Domain (validateBoard)
import Model (Board)
import Parsing (parseBoard, boardToCSV)

loadBoard :: FilePath -> IO (Either String Board)
loadBoard path = do
    result <- tryIOError (withFile path ReadMode readText)
    case result of
        Left err -> return (Left (show err))
        Right text -> return (parseBoard text)
    where
        readText :: Handle -> IO String
        readText file = do
            hSetEncoding file utf8_bom
            hGetContents' file

saveBoard :: FilePath -> Board -> IO (Either String ())
saveBoard path board =
    case validateBoard board of
        Left err -> return (Left err)
        Right () -> saveText path (boardToCSV board)

-- Replace the original only after the temporary file has been closed.
saveText :: FilePath -> String -> IO (Either String ())
saveText path text = do
    opened <- tryIOError (openTempFile (takeDirectory path) "haskban.tmp")
    case opened of
        Left err -> failure err
        Right (temp, file) -> do
            result <- tryIOError (writeTemp temp file)
            case result of
                Right () -> return (Right ())
                Left err -> do
                    _ <- tryIOError (hClose file)
                    _ <- tryIOError (removeFile temp)
                    failure err
    where
        writeTemp :: FilePath -> Handle -> IO ()
        writeTemp temp file = do
            hSetEncoding file utf8
            hPutStr file text
            hClose file
            renameFile temp path

        failure :: IOError -> IO (Either String ())
        failure err = return (Left ("Could not save " ++ path ++ ": " ++ show err))
