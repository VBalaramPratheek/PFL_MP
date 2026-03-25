{-# LANGUAGE RecordWildCards #-}

import Control.Monad (when)
import Data.List (find, delete)
import System.IO (hFlush, stdout)

data User = User { username :: String
                 , password :: String
                 , isAdmin  :: Bool
                 } deriving (Show, Eq)

data File = File { fname   :: String
                 , owner   :: String
                 , readP   :: Bool
                 , writeP  :: Bool
                 , execP   :: Bool
                 , content :: String
                 } deriving (Show, Eq)

initUsers :: [User]
initUsers = [User "Wow" "1387" True]

prompt :: String -> IO String
prompt text = do
  putStr (text ++ " ")
  hFlush stdout
  getLine

login :: [User] -> IO (Maybe User)
login users = do
  uname <- prompt "Username:"
  pass  <- prompt "Password:"
  let u = find (\User{..} -> username == uname && password == pass) users
  case u of
    Just usr -> putStrLn "Login successful!" >> return (Just usr)
    Nothing  -> putStrLn "Invalid login!" >> return Nothing

createUser :: User -> [User] -> IO [User]
createUser current users =
  if not (isAdmin current)
    then putStrLn "Only admin can create users!" >> return users
    else do
      uname <- prompt "New username:"
      pass  <- prompt "New password:"
      let newUser = User uname pass False
      putStrLn "User created!"
      return (users ++ [newUser])

createFile :: User -> [File] -> IO [File]
createFile current files = do
  name <- prompt "File name:"
  r <- prompt "Read permission (y/n):"
  w <- prompt "Write permission (y/n):"
  x <- prompt "Execute permission (y/n):"
  let newFile = File name (username current) (r=="y") (w=="y") (x=="y") ""
  putStrLn "File created!"
  return (files ++ [newFile])

listFiles :: [File] -> IO ()
listFiles [] = putStrLn "No files!"
listFiles fs = mapM_ printFile fs
  where
    printFile File{..} =
      putStrLn $ fname ++ " | Owner:" ++ owner ++ " | "
               ++ (if readP then "r" else "-")
               ++ (if writeP then "w" else "-")
               ++ (if execP then "x" else "-")

openFile :: [File] -> IO ()
openFile files = do
  name <- prompt "Enter file name:"
  case find (\f -> fname f == name) files of
    Nothing -> putStrLn "File not found!"
    Just f  -> if readP f then putStrLn ("Content:\n" ++ content f)
                          else putStrLn "Read permission denied!"

writeFileF :: [File] -> IO [File]
writeFileF files = do
  name <- prompt "Enter file name:"
  case find (\f -> fname f == name) files of
    Nothing -> putStrLn "File not found!" >> return files
    Just f  -> if writeP f
                  then do c <- prompt "Enter new content:"
                          let f' = f { content = c }
                          putStrLn "Written successfully!"
                          return (f' : delete f files)
                  else putStrLn "Write permission denied!" >> return files

appendFileF :: [File] -> IO [File]
appendFileF files = do
  name <- prompt "Enter file name:"
  case find (\f -> fname f == name) files of
    Nothing -> putStrLn "File not found!" >> return files
    Just f  -> if writeP f
                  then do c <- prompt "Enter text to append:"
                          let f' = f { content = content f ++ c }
                          putStrLn "Appended successfully!"
                          return (f' : delete f files)
                  else putStrLn "Write permission denied!" >> return files

deleteFile :: User -> [File] -> IO [File]
deleteFile current files = do
  name <- prompt "Enter file name:"
  case find (\f -> fname f == name) files of
    Nothing -> putStrLn "File not found!" >> return files
    Just f  -> if owner f == username current || isAdmin current
                  then putStrLn "Deleted!" >> return (delete f files)
                  else putStrLn "Only owner/admin can delete!" >> return files

searchFile :: [File] -> IO ()
searchFile files = do
  name <- prompt "Enter file name:"
  case find (\f -> fname f == name) files of
    Nothing -> putStrLn "File not found!"
    Just _  -> putStrLn "File found!"

mainLoop :: User -> [User] -> [File] -> IO ()
mainLoop current users files = do
  putStrLn "\n1.Create User\n2.Create File\n3.List Files\n4.Open\n5.Write\n6.Append\n7.Delete\n8.Search\n9.Logout\n10.Exit"
  ch <- prompt "Choice:"
  case ch of
    "1" -> createUser current users >>= \us -> mainLoop current us files
    "2" -> createFile current files >>= \fs -> mainLoop current users fs
    "3" -> listFiles files >> mainLoop current users files
    "4" -> openFile files >> mainLoop current users files
    "5" -> writeFileF files >>= \fs -> mainLoop current users fs
    "6" -> appendFileF files >>= \fs -> mainLoop current users fs
    "7" -> deleteFile current files >>= \fs -> mainLoop current users fs
    "8" -> searchFile files >> mainLoop current users files
    "9" -> putStrLn "Logged out!" >> do
             u <- login users
             case u of
               Nothing -> return ()
               Just usr -> mainLoop usr users files
    "10" -> putStrLn "Exiting..."
    _    -> putStrLn "Invalid choice!" >> mainLoop current users files

main :: IO ()
main = do
  putStrLn "Welcome to File Management System"
  u <- login initUsers
  case u of
    Nothing -> return ()
    Just usr -> mainLoop usr initUsers []
