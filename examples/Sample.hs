{-# LANGUAGE OverloadedStrings #-}
module Sample where

import Data.Maybe
import Data.List
import Data.List
import qualified Data.Map as M



-- Intentional style & lint issues for testing oxmolu
checkEmpty xs = if (length xs == 0) then True else False

doubleShow::[Int]->[String]
doubleShow xs=map show (map negate xs)   

firstElem xs = head xs

notIn x xs = not (elem x xs)

etaDemo = map (\x -> show x) [1,2,3]

main :: IO ()
main = do
	putStrLn "hello, world"
