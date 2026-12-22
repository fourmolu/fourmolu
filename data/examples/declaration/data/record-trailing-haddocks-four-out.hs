module Main where

data Foo = Foo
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

data Bar = Bar
    { commaFirst :: Int -- ^ After the comma
    , name1, name2 :: Int -- ^ Several names
    }
