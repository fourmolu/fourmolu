{-# LANGUAGE MultiWayIf #-}

x :: Int -> (Int, Int)
x i
    | Just x <- const Nothing i,
      Just y <- Just i =
        (x, y)

multilineGuard :: Int -> Int
multilineGuard n
    | n
        > 0 =
        n
    | otherwise = 0

oneLineGuards :: Int -> Int
oneLineGuards n
    | n > 0 =
        n
    | otherwise =
        negate n

sameLine :: Int -> Bool
sameLine n | even n, n > 0 = True | otherwise = False

doBody :: Maybe Int -> IO ()
doBody m
    | Just n <- m,
      n > 0 = do
        print n
        print (n + 1)
    | otherwise = pure ()

caseGuards :: Maybe Int -> Int
caseGuards m = case m of
    Just n
        | n > 0,
          even n ->
            n
        | otherwise -> 0
    Nothing -> 0

multiWayIf :: Int -> Int
multiWayIf n =
    if
        | n > 0,
          even n ->
            n
        | otherwise -> 0

multilineBody :: Int -> Int
multilineBody n
    | n > 0,
      even n =
        max
            n
            1
    | otherwise = 0

caseDoBody :: Maybe Int -> IO ()
caseDoBody m = case m of
    Just n
        | n > 0,
          even n -> do
            print n
            print (n + 1)
        | otherwise -> pure ()
    Nothing -> pure ()

multiWayIfMultilineBody :: Int -> Int
multiWayIfMultilineBody n =
    if
        | n > 0,
          even n ->
            max
                n
                1
        | otherwise -> 0
