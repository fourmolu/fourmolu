functionSig
    -- | first argument
    :: Int
    {- | second argument
    with multiline doc
    -}
    -> Int
    -- | result
    -> String
functionSigWithForall
    :: forall a
    -- | first argument
     . Int
    {- | second argument
    with multiline doc
    -}
    -> a
    -- | result
    -> String
functionSigWithContext
    :: (HasCallStack)
    -- | first argument
    => Int
    {- | second argument
    with multiline doc
    -}
    -> Int
    -- | result
    -> String
functionSigWithForallAndContext
    :: forall a
     . (HasCallStack)
    -- | first argument
    => Int
    {- | second argument
    with multiline doc
    -}
    -> a
    -- | result
    -> String

data DerivingWithDoc = DerivingWithDoc
    deriving
        ( -- | derived class
          Show
        )

newtype DerivingViaWithDoc = DerivingViaWithDoc Int
    deriving
        ( -- | derived class
          Show
        )
        via Int

haddockBeforeArrow
    -- | first argument
    :: Int
    -- | second argument
    -> (Int -> Int)
    -- | result
    -> String
haddockOnNextLine
    -- | first argument
    :: Int
    -- | second argument
    -> Int
    -- | result
    -> String
undocumentedArgument
    -- | first argument
    :: Int
    -> Int
    -- | result
    -> String

data ConstructorFields
    = ConstructorFields
        -- | first field
        Int
        -- | second field
        String
