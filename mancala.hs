import Text.Read (readMaybe)

data Rose a = Node a [Rose a] deriving Show
{-
a = Node 1 [Node 2 [], Node 3 [Node 4 []], Node 5 []]
-}
size :: Rose a -> Int
size (Node a []) = 1
size (Node _ xs) = 1 + sum (map size xs) 

height :: Rose a -> Int
height (Node a []) = 0
height (Node _ xs) = 1 + maximum (map height xs)

leaves :: Rose a -> [a]
leaves (Node a []) = [a]
leaves (Node a xs) = concatMap leaves xs

elemsOnDepth :: Int -> Rose a -> [a]
elemsOnDepth 0 (Node a _) = [a]
elemsOnDepth n (Node _ xs) = concatMap (elemsOnDepth (n-1)) xs

instance Functor Rose where
    fmap f (Node a xs) = Node (f a) (map (fmap f) xs)

foldRose :: (b -> a -> b) -> b -> Rose a -> b
foldRose f acc (Node a xs) = foldl (foldRose f) (f acc a) xs

transform :: Rose Int -> Rose Bool
transform (Node a [])
    | a > 3 = (Node True [])
    | otherwise = (Node False [])
transform (Node a xs)
    | a > 3 = (Node True (fmap transform xs))
    | otherwise = (Node False (fmap transform xs))

data Stanje = Stanje {
    igrac1rupe :: (Int,Int,Int,Int,Int,Int),
    igrac2rupe :: (Int,Int,Int,Int,Int,Int),
    igrac1posuda :: Int,
    igrac2posuda :: Int,
    potez :: Igrac
}

data Igrac = Player1 | Player2 deriving (Show, Eq)

{-
a = Stanje (4,4,4,4,4,4) (4,4,4,4,4,4) 0 0 Igrac1
b = Stanje (4,4,4,4,4,4) (4,4,4,4,4,4) 0 10 Igrac1
-}

instance Show Stanje where
    show s =
        let
            (a1,a2,a3,a4,a5,a6) = igrac1rupe s
            (b1,b2,b3,b4,b5,b6) = igrac2rupe s

            turn =
                case potez s of
                    Player1 -> "PLAYER 1"
                    Player2 -> "PLAYER 2"

            cell n
                | n < 10    = " " ++ show n
                | otherwise = show n
        in
            "\n" ++
            "         6    5    4    3    2    1\n" ++
            "      +----+----+----+----+----+----+\n" ++
            "      | " ++ cell b1 ++ " | " ++ cell b2 ++ " | " ++ cell b3 ++ " | " ++ cell b4 ++ " | " ++ cell b5 ++ " | " ++ cell b6 ++ " |\n" ++
            "+-----+----+----+----+----+----+----+-----+\n" ++
            "| " ++ cell (igrac2posuda s) ++ " | " ++ "                             " ++ " | " ++ cell (igrac1posuda s) ++ " |\n" ++
            "+-----+----+----+----+----+----+----+-----+\n" ++
            "      | " ++ cell a1 ++ " | " ++ cell a2 ++ " | " ++ cell a3 ++ " | " ++ cell a4 ++ " | " ++ cell a5 ++ " | " ++ cell a6 ++ " |\n" ++
            "      +----+----+----+----+----+----+\n" ++
            "         1    2    3    4    5    6\n\n" ++
            "Turn: " ++ turn ++ "\n"
            

tupl6UNiz :: (a, a, a, a, a, a) -> [a]
tupl6UNiz (a,b,c,d,e,f) = [a,b,c,d,e,f]

niz6UTupl :: [a] -> (a, a, a, a, a, a)
niz6UTupl [a,b,c,d,e,f] = (a,b,c,d,e,f)


nizOdTupla t = map fst (filter ((/=0) . snd) (zip [1,2,3,4,5,6] (tupl6UNiz t)))

nizOdTuplaObrnuto t = map fst (filter ((/=0) . snd) (zip [6,5,4,3,2,1] (tupl6UNiz t)))

moguciPotezi :: Stanje -> [Int]
moguciPotezi s
    | (potez s) == Player1 = nizOdTupla (igrac1rupe s)
    | otherwise = nizOdTuplaObrnuto (igrac2rupe s)

suprotniIgracStanje :: Stanje -> Stanje
suprotniIgracStanje stanje
    | (potez stanje) == Player1 = Stanje (igrac1rupe stanje) (igrac2rupe stanje) (igrac1posuda stanje) (igrac2posuda stanje) Player2 
    | otherwise = Stanje (igrac1rupe stanje) (igrac2rupe stanje) (igrac1posuda stanje) (igrac2posuda stanje) Player1


data Pozicija
    = R1 Int
    | P1
    | R2 Int
    | P2
    deriving (Eq, Show)

sledecaPozicija :: Pozicija -> Pozicija
sledecaPozicija (R1 5) = P1
sledecaPozicija (R1 n) = (R1 (n+1))
sledecaPozicija P1 = (R2 5)
sledecaPozicija (R2 0) = P2
sledecaPozicija (R2 n) = (R2 (n-1))
sledecaPozicija P2 = (R1 0)

sledecaPozicijaZa :: Igrac -> Pozicija -> Pozicija
sledecaPozicijaZa Player1 (R2 0) = sledecaPozicija (sledecaPozicija (R2 0))
sledecaPozicijaZa Player2 (R1 5) = sledecaPozicija (sledecaPozicija (R1 5))
sledecaPozicijaZa _ p = sledecaPozicija p

uzmi :: Pozicija -> Stanje -> Int
uzmi (R1 n) s = (tupl6UNiz (igrac1rupe s)) !! n
uzmi (R2 n) s = (tupl6UNiz (igrac2rupe s)) !! n
uzmi P1 s = igrac1posuda s
uzmi P2 s = igrac2posuda s

postaviHelp :: [a] -> Int -> a -> [a]
postaviHelp [] _ _ = error "Indeks van opsega"
postaviHelp (x:xs) 0 n = n:xs
postaviHelp (x:xs) i n = x : postaviHelp xs (i-1) n

postavi :: Pozicija -> Int -> Stanje -> Stanje
postavi (R1 n) br s = Stanje (niz6UTupl (postaviHelp (tupl6UNiz (igrac1rupe s)) n br)) (igrac2rupe s) (igrac1posuda s) (igrac2posuda s) (potez s)
postavi (R2 n) br s = Stanje (igrac1rupe s) (niz6UTupl (postaviHelp (tupl6UNiz (igrac2rupe s)) n br)) (igrac1posuda s) (igrac2posuda s) (potez s)
postavi P1 br s = Stanje (igrac1rupe s) (igrac2rupe s) (br) (igrac2posuda s) (potez s)
postavi P2 br s = Stanje (igrac1rupe s) (igrac2rupe s) (igrac1posuda s) (br) (potez s)

capture :: Igrac -> Pozicija -> Stanje -> Stanje
capture Player1 (R1 n) stanje = 
    let
        noveR1 = niz6UTupl (postaviHelp (tupl6UNiz (igrac1rupe stanje)) n 0)
        noveR2 = niz6UTupl (postaviHelp (tupl6UNiz (igrac2rupe stanje)) n 0)
    in Stanje noveR1 noveR2 ((igrac1posuda stanje) + (uzmi (R2 n) stanje) + 1) (igrac2posuda stanje) (potez stanje)
capture Player2 (R2 n) stanje = 
    let
        noveR2 = niz6UTupl (postaviHelp (tupl6UNiz (igrac2rupe stanje)) n 0)
        noveR1 = niz6UTupl (postaviHelp (tupl6UNiz (igrac1rupe stanje)) n 0)
    in Stanje noveR1 noveR2 (igrac1posuda stanje) ((igrac2posuda stanje) + (uzmi (R1 n) stanje)+ 1) (potez stanje)

simulirajPotez :: Stanje -> Pozicija -> Int -> Stanje
simulirajPotez s trenPozicija 0
    | potez s == Player1, R1 n <- trenPozicija, uzmi trenPozicija s == 1, uzmi (R2 n) s /= 0 = capture Player1 trenPozicija (suprotniIgracStanje s)
    | potez s == Player2, R2 n <- trenPozicija, uzmi trenPozicija s == 1, uzmi (R1 n) s /= 0 = capture Player2 trenPozicija (suprotniIgracStanje s)
    | (potez s) == Player1 && trenPozicija == P1 = s
    | (potez s) == Player2 && trenPozicija == P2 = s
    | otherwise = suprotniIgracStanje s
simulirajPotez s trenPozicija kamencici
    | (potez s) == Player1 = simulirajPotez (postavi (sledecaPozicijaZa Player1 trenPozicija) ((uzmi (sledecaPozicijaZa Player1 trenPozicija) s)+1) s) (sledecaPozicijaZa Player1 trenPozicija) (kamencici - 1)
    | (potez s) == Player2 = simulirajPotez (postavi (sledecaPozicijaZa Player2 trenPozicija) ((uzmi (sledecaPozicijaZa Player2 trenPozicija) s)+1) s) (sledecaPozicijaZa Player2 trenPozicija) (kamencici - 1)

primeniPotez :: Stanje -> Int -> Stanje
primeniPotez stanje n
    | notElem n (moguciPotezi stanje) = stanje
    | (potez stanje) == Player1 = 
        let
            pozicija = (R1 (n-1))
            kamencici = uzmi pozicija stanje
        in simulirajPotez (postavi pozicija 0 stanje) pozicija kamencici
    | (potez stanje) == Player2 = 
        let
            pozicija = (R2 (6-n))
            kamencici = uzmi pozicija stanje
        in simulirajPotez (postavi pozicija 0 stanje) pozicija kamencici


zavrsnoStanje :: Stanje -> Bool
zavrsnoStanje s = 
    let r1 = igrac1rupe s
        r2 = igrac2rupe s
    in r1 == (0,0,0,0,0,0) || r2 == (0,0,0,0,0,0)

pobednik :: Stanje -> Maybe Igrac
pobednik s
    | igrac1posuda s > igrac2posuda s = Just Player1
    | igrac2posuda s > igrac1posuda s = Just Player2
    | otherwise = Nothing 


gameRose :: Int -> Stanje -> Rose Stanje
gameRose 0 stanje = Node stanje []
gameRose n stanje
    | zavrsnoStanje stanje = Node stanje []
    | otherwise = 
        let odigraniPotezi = map (primeniPotez stanje) (moguciPotezi stanje)
        in Node stanje (map (gameRose (n-1)) odigraniPotezi)


heuristikaStanja :: Igrac -> Stanje -> Int
heuristikaStanja maxIgrac s
    | zavrsnoStanje s =
        case pobednik s of
            Just p
                | p == maxIgrac -> 100000
                | otherwise -> -100000
            Nothing -> 0
    | maxIgrac == Player1 = let
        razlikaPosuda = (igrac1posuda s) - (igrac2posuda s)
        aktivniKamencici = (sum (tupl6UNiz (igrac1rupe s))) - (sum (tupl6UNiz (igrac2rupe s)))
        moguciPotezi = length (filter (>0) (tupl6UNiz (igrac1rupe s))) - length (filter (>0) (tupl6UNiz (igrac2rupe s)))
        in (10*razlikaPosuda) + (3*aktivniKamencici) + moguciPotezi
    | otherwise = let
        razlikaPosuda = (igrac2posuda s) - (igrac1posuda s)
        aktivniKamencici = (sum (tupl6UNiz (igrac2rupe s))) - (sum (tupl6UNiz (igrac1rupe s)))
        moguciPotezi = length (filter (>0) (tupl6UNiz (igrac2rupe s))) - length (filter (>0) (tupl6UNiz (igrac1rupe s)))
        in (10*razlikaPosuda) + (3*aktivniKamencici) + moguciPotezi

minimax :: Igrac -> Rose Stanje -> Int
minimax maxIgrac (Node s []) = heuristikaStanja maxIgrac s
minimax maxIgrac (Node s deca) 
    | (potez s) == maxIgrac = maximum potencialnaStanja
    | otherwise = minimum potencialnaStanja
    where potencialnaStanja = map (minimax maxIgrac) deca

najboljiPotez :: Int -> Stanje -> Int
najboljiPotez d s = 
    let
        Node _ deca = gameRose d s
        vrednosti = map (minimax (potez s)) deca
        parovi = zip (moguciPotezi s) vrednosti
        najboljiPar = foldl1 pomocna parovi
    in fst najboljiPar
    where pomocna a b 
            | snd a >= snd b = a
            | otherwise = b


igra :: Int -> Stanje -> IO ()
igra dubina stanje = do
    print stanje

    if zavrsnoStanje stanje
    then do
        putStrLn "End of the game!"
        print (pobednik stanje)
    else
        case potez stanje of
            Player1 -> do
                putStrLn "Choose (1-6):"
                unos <- getLine
                let p = read unos
                igra dubina (primeniPotez stanje p)

            Player2 -> do
                let p = najboljiPotez dubina stanje
                putStrLn ("Bot played: " ++ show p)
                igra dubina (primeniPotez stanje p)

main :: IO ()
main = do
    let pocetno =
            Stanje
                (4,4,4,4,4,4)
                (4,4,4,4,4,4)
                0
                0
                Player1

    igra 5 pocetno