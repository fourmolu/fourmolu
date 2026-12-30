x :: [Int]
x =
    [ 1
    , 2
    , 3
    ]

y :: (Int, Bool, Double)
y =
    ( 1
    , True
    , 1.5
    )

data Foo = Foo
    { a :: Int
    , b :: Bool
    , c :: Double
    }

data TrailingHaddocks = TrailingHaddocks
    { sameLine :: Int -- ^ Same line
    , nextLine :: Int
    -- ^ Next line
    , multilineHaddock :: Int
    {- ^ Starts on the same line
    and has a second line
    -}
    , function :: Int -> Int -- ^ Same line as a function
    , multilineType ::
        Maybe
            Int -- ^ Same line as the end of the type
    , before :: Int
    -- ^ Before the field
    , undocumented :: Int
    , lastField :: Int -- ^ Last field
    }

data TrailingHaddocksAfterComma = TrailingHaddocksAfterComma
    { commaFirst :: Int -- ^ After the comma
    , name1, name2 :: Int -- ^ Several names
    }
