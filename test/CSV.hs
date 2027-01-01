{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import Data.Attoparsec (parseOnly)
import HCSV.CSV (recordParser)

main :: IO ()
main = do
    mapM_ invalid ["hello\"\"sir,what,\"\"\n", "a,b\"c", "\"a\"b,c", "\"unfinished"]
    check "hello,\"a\"\"b\",c\r\n" ["hello", "a\"b", "c"]
    check "\"a,b\",\"c\nd\"\n" ["a,b", "c\nd"]
    check "a,,b," ["a", "", "b", ""]
    check "a,b\nc,d" ["a", "b"]
  where
    invalid input = case parseOnly recordParser input of
        Left _  -> return ()
        Right r -> error $ "Accepted " ++ show input ++ " as " ++ show r
    check input fields = unless (parseOnly recordParser input == Right fields) $
        error $ "Incorrect parse of " ++ show input
