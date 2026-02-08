-- Solutions to H-99: Ninety-Nine Haskell Problems. 
-- Author: D. D. Poindexter @patternscientist.

module H99 (printTests,
            permutations,
            putAtIdx) where

import Control.Monad.State
import qualified System.Random
import Data.Sort 

asExpected :: Eq b => (a -> b) -> a -> b -> Bool
asExpected f x output = f x == output

-- Problem 1: (*) Find the last element of a list.
getLast :: [a] -> a
getLast [] = error "empty list given"
getLast xs = foldr1 (\x' x -> x) xs 

getLastTest :: Bool
getLastTest = asExpected getLast [1..1000] 1000

getLastTest2 :: Bool
getLastTest2 = asExpected getLast ['a'..'z'] 'z'

-- Problem 2: (*) Find the second-last element of a list.
getSecondLast :: [a] -> a
getSecondLast = getLast . init

getSecondLastTest :: Bool
getSecondLastTest = asExpected getSecondLast [1..1000] 999

getSecondLastTest2 :: Bool
getSecondLastTest2 = asExpected getSecondLast ['a'..'z'] 'y'

-- Problem 3: (*) Find the K'th element of a list.
elementAt :: Int -> [a] -> a
elementAt _ [] = error "xs doesn't have enough elements"
elementAt k (x:xs)
    | length xs < k = error "xs doesn't have enough elements"
    | k < 1         = error "k is less than 1"
    | k == 1        = x
    | otherwise     = elementAt (k-1) xs

elementAtTest :: Bool
elementAtTest = elementAt 2 [1,2,3] == 2

-- Problem 4: (*) Find the number of elements in a list.
getLength :: [a] -> Int
getLength = foldr (\x n -> n+1) 0

getLengthTest :: Bool
getLengthTest = asExpected getLength "Hello, world!" 13

-- Problem 5: (*) Reverse a list.
getReverse :: [a] -> [a]
getReverse [] = []
getReverse [x] = [x]
getReverse (x:xs) = getReverse xs ++ [x]

getReverseTest :: Bool
getReverseTest = asExpected getReverse "A man, a plan, a canal, panama!" "!amanap ,lanac a ,nalp a ,nam A" 

-- Problem 6: (*) Find out whether a list is a palindrome.
isPalindrome :: Eq a => [a] -> Bool
isPalindrome []     = True 
isPalindrome [x]    = True 
isPalindrome (x:xs) = (x == last xs) && (isPalindrome $ init xs)

isPalindromeTest :: Bool
isPalindromeTest = asExpected isPalindrome [1,2,3] False
isPalindromeTest2 :: Bool
isPalindromeTest2 = asExpected isPalindrome "madamimadam" True

-- Problem 7: (**) Flatten a nested list structure.
data NestedList a = Elem a | List [NestedList a] 
    deriving (Show,Eq)

flatten :: NestedList a -> [a]
flatten xs = case xs of 
    Elem x      -> [x]
    List []     -> []
    List (x:xs) -> (flatten x) ++ (flatten (List xs))

flattenTest :: Bool
flattenTest = asExpected flatten (List [Elem 1,List [Elem 2,List [Elem 3,Elem 4],Elem 5]]) [1,2,3,4,5]

flattenTest2 :: Bool
flattenTest2 = null $ flatten (List [])

-- Problem 8: (**) Eliminate consecutive duplicates of list elements.
compressAcc :: Eq a => a -> [a] -> [a]
compressAcc x [] = [x]
compressAcc x (x':x's) = if x == x' then x':x's else x:x':x's

compress :: Eq a => [a] -> [a]
compress = foldr compressAcc []

compressTest :: Bool
compressTest = asExpected compress "aaaabccaadeeee" "abcade"


-- Problem 9: (**) Pack consecutive duplicates of list elements into sublists.
packAcc :: Eq a => a -> [[a]] -> [[a]]
packAcc x []        = [[x]]
packAcc x ((x':x's):rest) = if x == x' then (x:x':x's):rest else [[x]] ++ (x':x's):rest

pack :: Eq a => [a] -> [[a]]
pack = foldr packAcc []

packTest :: Bool
packTest = asExpected pack "aaaabccaadeeee" ["aaaa","b","cc","aa","d","eeee"]

-- Problem 10: (*) Run-length encoding of a list.
encode :: Eq a => [a] -> [(Int,a)]
encode xs = [(length (x:rest),x) | x:rest <- pack xs]

encodeTest :: Bool
encodeTest = asExpected encode "aaaabccaadeeee" [(4,'a'),(1,'b'),(2,'c'),(2,'a'),(1,'d'),(4,'e')]

-- Problem 11: (*) Modified run-length encoding.
data LengthEncoded a = Single a | Multiple Int a 
    deriving (Show,Eq)

fromRunLengthEncoding :: (Int,a) -> LengthEncoded a
fromRunLengthEncoding (n,x) 
    | n == 1    = Single x
    | otherwise = Multiple n x

encodeModified :: Eq a => [a] -> [LengthEncoded a]
encodeModified = map fromRunLengthEncoding . encode

encodeModifiedTest :: Bool
encodeModifiedTest = asExpected encodeModified "aaaabccaadeeee" [Multiple 4 'a', Single 'b', Multiple 2 'c',
                                                                 Multiple 2 'a', Single 'd', Multiple 4 'e']

-- Problem 12: (**) Decode a run-length encoded list.
repeatN :: Int -> a -> [a]
repeatN n = take n . repeat

decodeModifiedAcc :: LengthEncoded a -> [a] -> [a]
decodeModifiedAcc (Single x)     xs     = x:xs
decodeModifiedAcc (Multiple n x) xs     = (repeatN n x) ++ xs

decodeModified :: [LengthEncoded a] -> [a]
decodeModified = foldr decodeModifiedAcc []

decodeModifiedTest :: Bool
decodeModifiedTest = asExpected decodeModified [Multiple 4 'a', Single 'b', Multiple 2 'c',
                                                Multiple 2 'a', Single 'd', Multiple 4 'e'] "aaaabccaadeeee"

-- Problem 13: (**) Run-length encoding of a list (direct solution).
runLengthSingle :: a -> [(Int,a)]
runLengthSingle x = [(1,x)]
        
encodeDirectAcc :: Eq a => a -> [(Int,a)] -> [(Int,a)]
encodeDirectAcc x []            = runLengthSingle x
encodeDirectAcc x ((n,x'):rest) = if x == x' then (n+1,x'):rest else (runLengthSingle x) ++ (n,x'):rest 

encodeDirect :: Eq a => [a] -> [LengthEncoded a]
encodeDirect xs = map fromRunLengthEncoding $ foldr encodeDirectAcc [] xs 

encodeDirectTest :: Bool
encodeDirectTest = asExpected encodeDirect "aaaabccaadeeee" [Multiple 4 'a', Single 'b', Multiple 2 'c',
                                                             Multiple 2 'a', Single 'd', Multiple 4 'e']

-- Problem 14: (*) Duplicate the elements of a list.
dupli :: [a] -> [a]
dupli []       = []
dupli (x:rest) = x:x:(dupli rest)

dupliTest :: Bool
dupliTest = asExpected dupli [1,2,3] [1,1,2,2,3,3]

-- Problem 15: (**) Replicate the elements of a list a given number of times.

-- In this problem's example code snippet, their version of repli has signature [a] -> Int -> [a],
-- but I don't like having the Int parameter come after the [a] parameter like that so I
-- flip them in my implementation.
repli :: Int -> [a] -> [a]
repli _ []     = []
repli n (x:xs) = (repeatN n x) ++ (repli n xs)

repliTest :: Bool
repliTest = repli 3 "abc" == "aaabbbccc" 

-- Problem 16: (**) Drop every N'th element from a list.
divisibleBy:: Int -> Int -> Bool
divisibleBy n k = k `mod` n == 0

-- my choice to put the Int parameter first here as well (and henceforth), and you can see why: it gives the curried form an intuitive, meaningful intepretation.
dropEvery :: Int -> [a] -> [a]
dropEvery n = map snd . filter (\(k,x) -> not $ divisibleBy n k) . zip [1..]

dropEveryTest :: Bool
dropEveryTest = dropEvery 3 "abcdefghik" == "abdeghk"

-- Problem 17: (*) Split a list into two parts; the length of the first part is given.
split :: Int -> [a] -> ([a],[a])
split 0 xs       = ([],xs)
split _ []       = ([],[])
split n (x:xs)   = (x:upToAndN,afterN)
    where (upToAndN,afterN) = split (n-1) xs

splitTest :: Bool
splitTest = split 3 "abcdefghik" == ("abc","defghik")

-- Problem 18: (**) Extract a slice from a list.
-- Broooo, they wanted slice to have signature [a] -> Int -> Int -> [a], aint no way.

slice :: Int -> Int -> [a] -> [a]
slice n0 n1 = snd . split (n0-1) . fst . split n1

sliceTest :: Bool
sliceTest = slice 3 7 "abcdefghik" == "cdefg"

-- Problem 19: (**) Rotate a list N places to the left.
rotate :: Int -> [a] -> [a]
rotate n xs = afterN ++ upToAndIncludingN
    where n'                         = n `mod` (length xs)
          (upToAndIncludingN,afterN) = split n' xs

rotateTest :: Bool
rotateTest = rotate 3 "abcdefgh" == "defghabc"

rotateTest2 :: Bool
rotateTest2 = rotate (-2) "abcdefgh" == "ghabcdef" 

-- Problem 20: (*) Remove the K'th element from a list.
removeAt :: Int -> [a] -> (a,[a]) -- NB: The Int parameter is before the [a] parameter here, but it comes after the 
--                                   [a] parameter in functions like split or slice, and I don't like going back
--                                   and forth between the two conventions.
--
removeAt k xs = (atK,beforeK++afterK)
    where (upToAndIncludingK,afterK) = split k xs
          (beforeK,[atK]) = split (k-1) upToAndIncludingK

removeAtTest :: Bool
removeAtTest = removeAt 2 "abcd" == ('b',"acd")

-- Problem 21: Insert an element at a given position into a list.
-- (NOTE: Most of problems 21-28 appear to be missing difficulty indicators)
insertAt :: Int -> a -> [a] -> [a] -- it's my choice to put the Int parameter first instead of last here, as will be from here on.
insertAt n x xs = upToAndIncludingN ++ (x:afterN)
    where (upToAndIncludingN,afterN) = split (n-1) xs

insertAtTest :: Bool
insertAtTest = insertAt 2 'X' "abcd" == "aXbcd"

-- Problem 22: Create a list containing all integers within a given range
range :: Int -> Int -> [Int]
range n0 n1 = take (n1-n0+1) [n0..]

rangeTest :: Bool
rangeTest = range 4 9 == [4..9]

-- Problem 23: return a given number of random elements from a list
-- NOTE: this one should've been easy, and would be in any language less autistic than this one; monads = aids
rndSelect :: Int -> [a] -> IO [a]
rndSelect n xs = do
   gen <- System.Random.newStdGen
   return $ evalState (rndSelectPure n xs) gen 


rndSelectPure :: Int -> [a] -> State System.Random.StdGen [a]
rndSelectPure n xs
    | n <= 0 || null xs = return []
    | otherwise = do
        pos <- state $ System.Random.randomR (1,length xs)
        let (randChoice,rest) = removeAt pos xs
        randChoices <- rndSelectPure (n-1) rest
        return (randChoice : randChoices)

-- Problem 24: Lotto: Draw N different random numbers from the set 1..M
diffSelect :: Int -> Int -> IO [Int]
diffSelect m n = do
    gen <- System.Random.newStdGen
    return $ evalState (diffSelectPure m n) gen

diffSelectPure :: Int -> Int -> State System.Random.StdGen [Int]
diffSelectPure m n
    | n <= 0    = return []
    | otherwise = liftA2 (:) 
                         (state $ System.Random.randomR (1,m))
                         (diffSelectPure m (n-1))
-- Problem 25: Generate a random permutation of the elements of list.
-- permutations xs = [rotate n xs | n <- [1..length xs]] -- this isn't all possible permuatations
rndPerm :: [a] -> IO [a]
rndPerm xs = do
    gen <- System.Random.newStdGen
    return $ evalState (rndPermPure xs) gen

rndPermPure :: [a] -> State System.Random.StdGen [a]
rndPermPure xs = do
    let perms = permutations xs
    n <- state $ System.Random.randomR (0,(length perms) - 1)
    return $ perms !! n

permutations :: [a] -> [[a]]
permutations []   = [[]]
permutations (x:xs) = permutations xs >>= insertions x

insertions :: a -> [a] -> [[a]]
insertions x' [] = [[x']]
insertions x' xs = [putAtIdx n x' xs | n <- [0..length xs]]

-- REQUIRES: length xs >= n >= 0
putAtIdx :: Int -> a -> [a] -> [a]
putAtIdx n x' xs = front ++ [x'] ++ back
    where (front,back) = split n xs

-- Problem 26: (**) Generate combinations of K distinct objects chosen from the N elements of a list.
combinations :: Int -> [a] -> [[a]]
combinations _ []         = []
combinations 0 _          = [[]]
combinations 1 [x]        = [[x]]
combinations n (x:rest)   = [x:xs | xs <- combinations (n-1) rest] ++ (combinations n rest) 

combinationsTest :: Bool
combinationsTest = combinations 2 "abc" == ["ab","ac","bc"]

-- Problem 27
tagWith :: (a -> b) -> a -> (a,b)
tagWith f x = (x,f x)

tagAllWith :: (a -> b) -> [a] -> [(a,b)]
tagAllWith f = map (tagWith f)

group :: Eq a => [Int] -> [a] -> [[[a]]]
group [n0,n1,n2] xs 
    | n0 == 0 && n1 == 0        = [combinations n2 xs]
    | n0 == 0                   = foldl (\sol (choices,rest) -> 
                                            sol ++ (foldl (\sol' partition -> sol' ++ (insertions choices partition)) [] $ group [0,0,n2] rest)) 
                                        [] $ tagAllWith (\choices -> filter (not . flip elem choices) xs) $ combinations n1 xs
    | otherwise                 = foldl (\sol (choices,rest) -> 
                                            sol ++ (foldl (\sol' partition -> sol' ++ (insertions choices partition)) [] $ group [0,n1,n2] rest)) 
                                        [] $ tagAllWith (\choices -> filter (not . flip elem choices) xs) $ combinations n0 xs

-- Problem 28: Sorting a list of lists according to length of sublists.
lsort :: [[a]] -> [[a]]
lsort = map fst . sortOn snd . map (tagWith length)

lsortTest :: Bool
lsortTest = asExpected lsort ["abc","de","fgh","de","ijkl","mn","o"] ["o","de","de","mn","abc","fgh","ijkl"]

-- Problem 31: (**) Determine whether a given integer number is prime.
noDivisorsBelow :: Int -> Int -> Bool
noDivisorsBelow 1 _   = True
noDivisorsBelow m n   =  (n `mod` m /= 0) && (noDivisorsBelow (m-1) n)

intSqrt :: Int -> Int
intSqrt = floor . sqrt . fromIntegral
 
isPrime :: Int -> Bool
isPrime n 
    | n == 0 || n == 1 = False 
    | n < 0            = isPrime (-n)
    | otherwise        = noDivisorsBelow (intSqrt n) n

isPrimeTest :: Bool
isPrimeTest = asExpected isPrime 7 True

-- Problem 32: (**) Determine the greatest common divisor of two positive integer numbers.
myGCD :: Int -> Int -> Int
myGCD n 0 = n
myGCD n m = myGCD m (n `mod` m)

myGCDTest :: Bool
myGCDTest = myGCD 36 63 == 9

-- Problem 33: (*) Determine whether two positive integer numbers are coprime.
coprime :: Int -> Int -> Bool
coprime n = (==1) . gcd n

coprimeTest :: Bool
coprimeTest = coprime 35 64

-- Problem 34: (**) Calculate Euler's totient function phi(m).
totient :: Int -> Int
totient 1 = 1
totient m = foldr (\b n -> if b then n+1 else n) 0 $ map (coprime m) [1..(m-1)]

totientTest :: Bool
totientTest = asExpected totient 10 4

-- Problem 35: (**) Determine the prime factors of a given positive integer.
largestPower :: Int -> Int -> Int
largestPower m n = if n `mod` m == 0 then 1 + largestPower m (n `div` m) else 0 

repeatM :: Int -> Int -> [Int]
repeatM m = take m . repeat

primeFactors 1 = []
primeFactors n = ps ++ primeFactors n' 
    where (ps,n') = firstPrimeFactorList n


firstPrimeFactorList :: Int -> ([Int],Int)
firstPrimeFactorList n = if (n > threshold && isPrime n) -- for sufficiently big primes, isPrime is faster than fpflHelper
                         then ([n],1) -- ...so return what fpflHelper would have given anyway (since n is prime)
                         else fpflHelper 2 n -- ...otherwise just call fpflHelper like usual. 
    where threshold = 10^6

fpflHelper :: Int -> Int -> ([Int],Int)
fpflHelper k n = if k == n 
                then ([n],1) 
                else (if power /= 0 && isPrime k 
                      then (ks, n `div` k^power)
                      else fpflHelper (k+1) n)
    where power = largestPower k n
          ks    = repeatM power k

primeFactorsTest :: Bool
primeFactorsTest = asExpected primeFactors 315 [3,3,5,7]

-- Problem 36: (**) Determine the prime factors and their multiplicities of a given positive integer.
swap :: (a,b) -> (b,a)
swap (a,b) = (b,a)

encode' :: [Int] -> [(Int,Int)]
encode' = map swap . encode

primeFactorsEncoded :: Int -> [(Int,Int)]
primeFactorsEncoded = encode' . primeFactors -- quick, easy, probably shoulda been (*).

primeFactorsEncodedTest :: Bool
primeFactorsEncodedTest = asExpected primeFactorsEncoded 315 [(3,2),(5,1),(7,1)]

-- Problem 37: (**) Calculate Euler's totient function phi(m) (improved).
phi :: Int -> Int
phi = foldl (\sol (p_i,m_i) -> sol * (p_i - 1) * p_i ^ (m_i - 1)) 1 . primeFactorsEncoded

phiTest :: Bool
phiTest = asExpected phi 10 4

-- Problem 38: (*) Compare the two methods of calculating Euler's totient function (no solution required).

-- Problem 39: (*) A list of prime numbers in a given range.
primesR :: Int -> Int -> [Int]
primesR n0 n1 = filter isPrime [n0..n1]

primesRTest :: Bool
primesRTest = primesR 10 20 == [11,13,17,19] 

-- Problem 40: (**) Goldbach's conjecture.

tests = [
        getLastTest,
        getLastTest2,  
        getSecondLastTest,
        getSecondLastTest2,
        elementAtTest,
        getLengthTest,
        getReverseTest,
        flattenTest,
        flattenTest2,
        compressTest,
        packTest,
        encodeTest,
        encodeModifiedTest,
        decodeModifiedTest,
        encodeDirectTest,
        dupliTest,
        repliTest,
        dropEveryTest,
        splitTest,
        sliceTest,
        rotateTest,
        rotateTest2,
        removeAtTest, 
        insertAtTest,
        rangeTest,
        combinationsTest,
        lsortTest,
        myGCDTest,
        coprimeTest,
        totientTest,
        isPrimeTest,
        primeFactorsTest,
        primeFactorsEncodedTest,
        phiTest,
        primesRTest]

{-
main :: IO ()
main = do
   print tests
-}

printTests :: IO ()
printTests = do
    print $ permutations "abc"
    rndChars <- rndSelect 3 "abcdefgh"
    putStrLn rndChars
    diffChars <- diffSelect 49 6
    aRndPerm <- rndPerm "abcedef"
    putStrLn aRndPerm
    print $ diffChars  
    print tests

