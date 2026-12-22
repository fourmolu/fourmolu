module Main where

data Foo = Foo
  { -- | Same line
    sameLine :: Int,
    -- | Next line
    nextLine :: Int,
    -- | Starts on the same line
    -- and has a second line
    multilineHaddock :: Int,
    -- | Same line as a function
    function :: Int -> Int,
    -- | Same line as the end of the type
    multilineType ::
      Maybe
        Int,
    {- | Before the field -} before :: Int,
    undocumented :: Int,
    -- | Last field
    lastField :: Int
  }

data Bar = Bar
  { -- | After the comma
    commaFirst :: Int,
    -- | Several names
    name1, name2 :: Int
  }
