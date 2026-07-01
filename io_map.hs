import System.Environment

main = do
    which <- getArgs
    case which of
        ["i"] -> do
            str <- readFile "input_map.txt"
            print $ fmap (\(h:t) -> (h, t)) $ lines str
        ["o"] -> do
            str <- readFile "output_map.txt"
            print $ reverse $ fmap (\l -> let w = words l in (let i = head w in let o = head (tail w) in (o, i))) $ lines str
        [] -> error "Wrong usage. This program should have 1 argument, either \"i\" for input_map.txt or \"o\" for output_map.txt"