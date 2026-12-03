--Códigos para testes iniciais em Haskell, originados de "Aprender Haskell será um grande bem para você!" e "Haskell for Imperative Programmers"

--dobra um número
doubleMe x = x + x

--dobra dois números e os soma
doubleUs x y = doubleMe x + doubleMe y

--dobra números menores que 100
doubleSmallNumber x = if x > 100
    then x
    else x*2

--gera uma lista
asc :: Int -> Int -> [Int]
asc n m 
    | m < n = []
    | m == n = [m]
    | m > n = n : asc (n+1) m

--cria uma nova lista apenas com os números pares
evens :: [Int] -> [Int]
evens []        = []
evens (x:xs)
    | mod x 2 == 0 = x : evens xs
    | otherwise     = evens xs


--Exercícios de lista (resolvidos por mim)

--Create a function 'elem' that returns True if an element is in a given list and returns false otherwise
elem' :: (Eq a) => a -> [a] -> Bool
elem' a [] = False
elem' a (x:xs) 
    | a == x = True
    | otherwise = elem' a xs

--resolução do vídeo
elemR :: (Eq a) => a -> [a] -> Bool
elemR _ [] = False
elemR e (x:xs) = (e == x) || (elemR e xs)

--Create a function nub that removes all duplicates from a given list
nub :: (Eq a) => [a] -> [a]
nub []      = []
nub (x:xs) = if (x `elem` xs) == True 
            then nub xs
            else x : nub xs

--resolução do vídeo
nubR ::  (Eq a) => [a] -> [a]
nubR  [] = []
nubR (x:xs)
    | x `elem` xs = nubR xs
    | otherwise = x : nubR xs