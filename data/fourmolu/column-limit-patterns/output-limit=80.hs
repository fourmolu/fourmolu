-- For reference, this line had exactly 80 characters -------------------------|

{----- Patterns that the column limit breaks up -----}

function
    ( argument0
        , argument1
        , argument2
        , argument3
        , argument4
        , argument5
        , argument6
        , argument7
        ) = argument0

severalArguments
    first
    ( Constructor
            argument0
            argument1
            argument2
            argument3
            argument4
            argument5
            argument6
        )
    last = first

( argument0
    , argument1
    , argument2
    , argument3
    , argument4
    , argument5
    , argument6
    , argument7
    )
    `operator` x = x

asPattern
    whole@( argument0
            , argument1
            , argument2
            , argument3
            , argument4
            , argument5
            , argument6
            , argument7
            ) = do
        argument0
        argument1

caseOf x = case x of
    ( argument0
        , argument1
        , argument2
        , argument3
        , argument4
        , argument5
        , argument6
        , argument7
        ) -> do
            argument0
            argument1

patternBinding = argument0
  where
    [ argument0
        , argument1
        , argument2
        , argument3
        , argument4
        , argument5
        , argument6
        , argument7
        ] = arguments

{----- Patterns that the column limit does not break up -----}

manyArguments argument0 argument1 argument2 argument3 argument4 argument5 argument6 = argument0

stringLiteral "A long string literal that has no place where it is possible to add a line break" = argument0

caseOfStringLiteral x = case x of
    "A long string literal that has no place where it is possible to add a line break" -> do
        argument0
        argument1
