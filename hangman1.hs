import System.IO
import System.Random
import Data.Char
import Data.List
import Data.Time.Clock
import Text.Printf

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    menu

menu :: IO ()
menu = do
    putStrLn "\n=== HANGMAN GAME ==="
    putStrLn "1. Start Game"
    putStrLn "2. Leaderboard"
    putStrLn "3. Instructions"
    putStrLn "4. Exit"
    putStr "Choose: "
    choice <- getLine
    case choice of
        "1" -> startGame
        "2" -> showLeaderboard >> menu
        "3" -> instructions >> menu
        "4" -> putStrLn "Goodbye!"
        _   -> menu

instructions :: IO ()
instructions = do
    putStrLn "\nGuess the hidden word."
    putStrLn "Wrong guesses build the hangman."
    putStrLn "Press 'h' for a hint."

wordsDB :: [(String,String)]
wordsDB =
    [("haskell","A functional programming language."),
     ("lambda","Symbol used for anonymous functions."),
     ("monad","A structure used in functional programming."),
     ("recursion","A function calling itself.")]

startGame :: IO ()
startGame = do
    putStr "Enter your name: "
    name <- getLine

    index <- randomRIO (0, length wordsDB - 1)
    let (word,hint) = wordsDB !! index

    startTime <- getCurrentTime
    playGame (map toLower word) [] 6 0 name startTime hint 0

playGame word guessed attempts score name startTime hint hintCount = do
    drawHangman attempts
    putStrLn ("Word: " ++ displayWord word guessed)
    putStrLn ("Attempts left: " ++ show attempts)
    putStrLn ("Score: " ++ show score)

    if attempts == 0 then do
        putStrLn ("Game Over! Word was: " ++ word)
        endGame name score startTime

    else if all (`elem` guessed) word then do
        putStrLn "You Won!"
        endGame name (score + 50) startTime

    else do
        putStr "Enter letter (or h for hint): "
        guess <- getLine

        if guess == "h" then do
            giveHint word hint hintCount
            playGame word guessed attempts score name startTime hint (hintCount + 1)

        else if null guess then
            playGame word guessed attempts score name startTime hint hintCount

        else do
            let letter = toLower (head guess)

            if letter `elem` guessed then do
                putStrLn "Already guessed."
                playGame word guessed attempts score name startTime hint hintCount

            else if letter `elem` word then do
                putStrLn "Correct!"
                playGame word (letter:guessed) attempts (score + 10) name startTime hint hintCount

            else do
                putStrLn "Wrong!"
                playGame word (letter:guessed) (attempts - 1) score name startTime hint hintCount

displayWord word guessed =
    unwords [ if c `elem` guessed then [c] else "_" | c <- word ]

giveHint word hint hintCount =
    case hintCount of
        0 -> putStrLn ("Hint: " ++ hint)
        1 -> putStrLn ("Letter revealed: " ++ [head word])
        2 -> putStrLn ("Another letter: " ++ [word !! 1])
        _ -> putStrLn "No more hints."

drawHangman attempts = do
    let stage = 6 - attempts
    putStrLn ""
    case stage of
        0 -> putStrLn " +---+\n |   |\n     |\n     |\n     |\n     |\n======="
        1 -> putStrLn " +---+\n |   |\n O   |\n     |\n     |\n     |\n======="
        2 -> putStrLn " +---+\n |   |\n O   |\n |   |\n     |\n     |\n======="
        3 -> putStrLn " +---+\n |   |\n O   |\n/|   |\n     |\n     |\n======="
        4 -> putStrLn " +---+\n |   |\n O   |\n/|\\  |\n     |\n     |\n======="
        5 -> putStrLn " +---+\n |   |\n O   |\n/|\\  |\n/    |\n     |\n======="
        _ -> putStrLn " +---+\n |   |\n O   |\n/|\\  |\n/ \\  |\n     |\n======="

rank score
    | score >= 200 = "Legend"
    | score >= 120 = "Gold"
    | score >= 60  = "Silver"
    | otherwise    = "Bronze"

endGame name score startTime = do
    endTime <- getCurrentTime
    let timeTaken = realToFrac (diffUTCTime endTime startTime) :: Double
    printf "Time: %.2f seconds\n" timeTaken

    let playerRank = rank score
    putStrLn ("Rank: " ++ playerRank)

    appendFile "leaderboard.txt"
        (name ++ " - " ++ show score ++ " - " ++ playerRank ++ "\n")

    showLeaderboard
    playAgain

showLeaderboard :: IO ()
showLeaderboard = do
    putStrLn "\nTOP 5 PLAYERS"
    putStrLn "----------------"

    appendFile "leaderboard.txt" ""
    contents <- readFile "leaderboard.txt"

    let entries = filter (not . null) (lines contents)
    let sorted  = take 5 $ reverse $ sortOn extractScore entries

    mapM_ putStrLn sorted

extractScore line =
    case words line of
        (_:"-":score:_) -> read score
        _ -> 0

playAgain :: IO ()
playAgain = do
    putStrLn "\nPlay again?"
    putStrLn "1. Yes"
    putStrLn "2. Menu"

    c <- getLine

    case c of
        "1" -> startGame
        _   -> menu