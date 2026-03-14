import System.IO
import System.Directory
import Data.List
import Data.Maybe

data SeatType = Regular | Premium | VIP deriving (Show, Read, Eq)

data Booking = Booking
  { userName :: String
  , movieName :: String
  , seatType :: SeatType
  , seatsBooked :: Int
  , totalPrice :: Double
  } deriving (Show, Read)

movies :: [String]
movies = ["Avengers", "Inception", "Interstellar", "Joker"]

regularSeats, premiumSeats, vipSeats :: Int
regularSeats = 50
premiumSeats = 30
vipSeats = 20

price :: SeatType -> Int -> Double
price Regular s = fromIntegral s * 150
price Premium s = fromIntegral s * 250
price VIP s = fromIntegral s * 400

getSeatType :: Int -> Maybe SeatType
getSeatType 1 = Just Regular
getSeatType 2 = Just Premium
getSeatType 3 = Just VIP
getSeatType _ = Nothing

header :: IO ()
header = do
    putStrLn "======================================"
    putStrLn "      ONLINE MOVIE BOOKING SYSTEM     "
    putStrLn "======================================"

showMovies :: IO ()
showMovies = do
    putStrLn "\n========== AVAILABLE MOVIES =========="
    mapM_ putStrLn (zipWith (\i m -> show i ++ ". " ++ m) [1..] movies)
    putStrLn "======================================"

saveBooking :: Booking -> IO ()
saveBooking b = appendFile "bookings.txt" (show b ++ "\n")

viewBookings :: IO ()
viewBookings = do
    exists <- doesFileExist "bookings.txt"
    if not exists
        then putStrLn "No bookings yet."
        else do
            content <- readFile "bookings.txt"
            length content `seq` putStrLn content

cancelBooking :: IO ()
cancelBooking = do
    exists <- doesFileExist "bookings.txt"
    if not exists
        then putStrLn "No bookings found."
        else do
            putStrLn "Enter your name to cancel:"
            name <- getLine

            content <- readFile "bookings.txt"
            let bs = lines content
            let newBs = filter (not . isInfixOf name) bs

            length newBs `seq` writeFile "bookings.txt" (unlines newBs)
            putStrLn "Booking cancelled if existed."

getRemainingSeats :: IO (Int,Int,Int)
getRemainingSeats = do
    exists <- doesFileExist "bookings.txt"
    if not exists
        then return (regularSeats, premiumSeats, vipSeats)
        else do
            content <- readFile "bookings.txt"
            let bs = map read (lines content) :: [Booking]

            let r = sum [seatsBooked b | b<-bs, seatType b==Regular]
            let p = sum [seatsBooked b | b<-bs, seatType b==Premium]
            let v = sum [seatsBooked b | b<-bs, seatType b==VIP]

            return (regularSeats-r, premiumSeats-p, vipSeats-v)

showAvailableSeats :: IO ()
showAvailableSeats = do
    (r,p,v) <- getRemainingSeats
    putStrLn "\nAvailable Seats:"
    putStrLn ("Regular : " ++ show r)
    putStrLn ("Premium : " ++ show p)
    putStrLn ("VIP     : " ++ show v)

checkSeats :: SeatType -> Int -> IO Bool
checkSeats st n = do
    (r,p,v) <- getRemainingSeats
    case st of
        Regular -> return (n<=r)
        Premium -> return (n<=p)
        VIP -> return (n<=v)

bookTicket :: IO ()
bookTicket = do
    putStrLn "Enter Name:"
    name <- getLine

    showMovies
    putStrLn "Choose movie number:"
    mc <- readLn

    let movie = if mc>0 && mc<=length movies
                then movies!!(mc-1)
                else "Unknown"

    showAvailableSeats

    putStrLn "Seat Type: 1.Regular 2.Premium 3.VIP"
    sc <- readLn

    case getSeatType sc of
        Nothing -> putStrLn "Invalid Seat Type"
        Just st -> do
            putStrLn "Enter number of seats:"
            ns <- readLn

            ok <- checkSeats st ns

            if ok then do
                let b = Booking name movie st ns (price st ns)

                putStrLn "\n===== BOOKING CONFIRMED ====="
                print b
                saveBooking b
            else
                putStrLn "Not enough seats."

menu :: IO ()
menu = do
    header
    putStrLn "\n1.Book Ticket"
    putStrLn "2.View Bookings"
    putStrLn "3.Cancel Booking"
    putStrLn "4.Exit"
    putStrLn "Enter choice:"
    ch <- readLn

    case ch of
        1 -> bookTicket >> menu
        2 -> viewBookings >> menu
        3 -> cancelBooking >> menu
        4 -> putStrLn "Thank you!"
        _ -> putStrLn "Invalid" >> menu

main :: IO ()
main = do
    hSetEncoding stdout utf8
    putStrLn "Welcome to Online Movie Booking System"
    menu
