{- |
Module      : Lab1
Description : Skeleton for lab 1: Power to the People
Copyright   : (c) TDA555/DIT441, Introduction to Functional Programming
License     : BSD
Maintainer  : alexg@chalmers.se
Stability   : experimental

Authors     : Harsimrat Kour, Alba Mori Wallin, Amanda Juarez Andino
Lab group   : 22
-}

module Lab1 where







-- The power function uses explicit recursion to calculate n^k. We developed
-- this function during a lecture.
-- ...existing code...

power :: Int -> Int -> Int
power n k
  | k < 0    = error "power: negative argument"
  | k == 0   = 1
  | otherwise = n * power n (k-1)

-- ...existing code...


-- Part A ----------------------------------------------------------------------

-- Evaluate the expression `power 3 2` by hand. Write the evaluation steps in
-- the comment below by replacing the dots. We have already done the first step
-- for you.

-- power 3 2
-- => { definition of power, third case }
-- 3 * power 3 (2 - 1)
-- => { apply subtraction }
--  3 * power 3 1
-- => { definition of power, third case}
--  3 * (3 * power 3 (1 - 1))
-- => { apply subtraction }
--  3 * (3 * power 3 0)
-- => { definition of power, second case }
--  3 * (3 * 1)
-- => { apply multiplication }
--  3 * 3
-- => { apply multiplication }
--  9
-- Final answer: 9

-- Part B ----------------------------------------------------------------------


power1 :: Int -> Int -> Int
power1 n k
  | k < 0 = error "power1: negative argument"
  | k == 0 = 1
  | otherwise = product (take k (repeat n))

-- Part C ----------------------------------------------------------------------

power2 :: Int -> Int -> Int
power2 n k
  | k == 0 = 1
  | k < 0 = error "power: negative argument"
  | even k = power2 (n*n) (div k 2)
  | odd k = n * power2 n (k-1)
  




-- Part D ----------------------------------------------------------------------

-- Part D.1 - describe your test cases here

-- jag testar först med mindre tal jag kan testa själv --
test1 = power1 2 3 == power 2 3 
test2 = power1 1 3 == power 1 3
-- sedan testar jag med större tal jag inte kan testa själv --
test3 = power1 12 100 == power 12 100
test4 = power2 20 30 == power 20 30
test5 = power2 10 40 == power 10 40
test6 = power2 30000 10 == power 30000 10
-- edge cases --
test7 = power1 0 0 == power 0 0 
test8 = power1 0 1 == power 0 1
test9 = power2 0 3 == power 0 3
test10 = power1 (-2) 4 == power (-2) 4   
test11 = power2 (-2) 3 == power (-2) 3   
test12 = power1 1 1000 == power 1 1000   
test13 = power2 2 1 == power 2 1    


-- Part D.2
comparePower1 :: Int -> Int -> Bool
comparePower1 n k = power n k == power1 n k  

comparePower2 :: Int -> Int -> Bool
comparePower2 n k = power n k == power2 n k

-- Part D.3
powerTestInputs :: [(Int, Int)]
powerTestInputs =
  [ (2,3), (1,3), (12,100), (20,30), (10,40), (30000,10)
  , (0,0), (0,1), (0,3), (-2,4), (-2,3), (1,1000), (2,1)
  ]


allPowerImplementationsCorrect :: Bool
allPowerImplementationsCorrect =
  all (\(base, exp) -> comparePower1 base exp && comparePower2 base exp) powerTestInputs


testAll :: Bool
testAll = all (\(n, k) -> comparePower1 n k && comparePower2 n k) powerTestInputs

