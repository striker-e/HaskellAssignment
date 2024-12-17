import System.Random
import Data.List
import Data.Maybe
import Debug.Trace


--Data type for suits
--Data type for ranks.
--Data type for cards which has both a suit and a rank.
--Deck variable / function which has a list of cards.

data Suit = Hearts | Diamonds | Spades | Clubs 
            deriving (Read, Show, Enum, Eq, Ord)

data Rank = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace
            deriving (Read, Show, Enum, Eq, Ord)

data Card = Card { suit :: Suit, rank ::Rank  } deriving (Show)

deck :: [Card]
deck = [ Card suit rank |  suit <- enumFrom Hearts, rank <- enumFrom Two]

--Main function takes in argument deck and returns IO()

displayDeck :: [Card] -> IO()

displayDeck [] = putStrLn ""
displayDeck (card:restOfDeck) = do 
                             putStrLn (show card)
                             displayDeck restOfDeck                 

--Data type for player, need to store their name, hand, chips, dealer or not, different playing behaviours.
--REFACTORING TO DO: Add Different player behaviours.
data PlayerStrategy = RandomPlayer | PassivePlayer | SmartPlayer | AggressivePlayer | Human deriving (Eq,Show)

newtype Chips = Chips Int deriving (Show, Eq, Num, Ord, Real, Enum,Integral)
data Player = Player {name :: String, hand :: [Card], chips :: Chips, dealer :: Bool, active :: Bool, strat :: PlayerStrategy} deriving (Show)
instance (Eq Player) where 
  (Player name1 _ _ _ _ _) == (Player name2 _ _ _ _ _) = name1 == name2
data HandState = PreFlop  | Flop | Turn | River | ShowDown | HandOver deriving (Show, Eq)
--playerBet is a int, chip tuples. Maps an index where the player sits at to their bet.
-- data PlayerBet = PlayerBet { index :: Int, betChips :: Chips} deriving (Show)
-- data ActiveBets = ActiveBets [PlayerBet] deriving (Show)

data GameState = GameState {activePlayers :: [Player], gameDeck :: [Card], communityCards :: [Card], pot :: Chips, 
gameBets :: [Chips], dealerPosition :: Int, smallBlind :: Int, bigBlind :: Int, highestBet :: Chips,
winners :: [Player], handState :: HandState} deriving (Show)

cmp :: (a, Int) -> (a, Int) -> Ordering
cmp (_,y1) (_,y2) = compare y1 y2
shuffledDeck :: IO [Card]
shuffledDeck= do
  gen <- newStdGen
  let randomNumbers = randoms gen :: [Int]
  return [card | (card, _) <- sortBy cmp (zip deck randomNumbers)] 
  -- randomNumbers = randoms (mkStdGen 1234) :: [Int]

dealCards :: Int -> [Card] -> ([Card], [Card])
dealCards n deck = splitAt n deck

data Ranking = HighCard | OnePair | TwoPair | ThreeOfAKind | Straight | Flush | FullHouse | FourOfAKind | StraightFlush | RoyalFlush 
 deriving (Eq, Enum, Show, Ord)

isRoyalFlush :: [Card] -> Bool
isRoyalFlush cards | length cards < 5 = False
isRoyalFlush [cardOne,cardTwo,cardThree,cardFour,cardFive]  = 

            sameSuit [cardOne, cardTwo, cardThree, cardFour, cardFive]
            && rank cardOne == Ten
            && rank cardTwo == Jack
            && rank cardThree == Queen
            && rank cardFour == King
            && rank cardFive == Ace

--Returns sorted enum list of cards.
cardsToEnum :: [Card] -> [Int]
cardsToEnum cards = [fromEnum (rank card) | card <- sortCardHand cards]

consecutiveCards :: [Card] -> Bool
consecutiveCards cards = answer
                          where
                           enumSortedCards = cardsToEnum cards
                           firstElem = head enumSortedCards
                           lastElem = last enumSortedCards
                           answer = (sum [firstElem..lastElem] ) == (sum enumSortedCards)

--We can check if cards are consecutive by sorting cards by rank, then converting them into list of enum ints.
--Take the first and last value of that list,

isStraightFlush :: [Card] -> Bool
isStraightFlush cards = (sameSuit cards) && (consecutiveCards cards)

-- isFourOfAKind :: [Card] -> [Rank]-> Bool
-- isFourOfAKind [lastCard] differentRanks | length differentRanks <= 2 = True
--                                         | otherwise = False
--                                            where differentRanks = ((rank x):differentRanks)
 

-- isFourOfAKind (x:restOfCards) differentRanks = isFourOfAKind restOfCards ((rank x):differentRanks)
isXOfAKind :: [Card] -> [Card] -> Int -> Maybe Rank
isXOfAKind originalDeck [] y = Nothing
isXOfAKind originalDeck (x:restOfCards)  y | length (findIndices (\card -> rank card == rank x) originalDeck ) == y = Just (rank x)
                                           | otherwise = isXOfAKind originalDeck restOfCards y

--Is any pair should be implemented to check for pairs of any rank
isXOfAKindExcludingRank :: [Card] -> [Card] -> Int -> Rank-> Maybe Rank
isXOfAKindExcludingRank originalDeck [] y rankToExclude = Nothing
isXOfAKindExcludingRank originalDeck (x:restOfCards) y rankToExclude = 
                                                                        if (rank x /= rankToExclude && instances >= y) then
                                                                            Just (rank x)
                                                                        else 
                                                                            isXOfAKindExcludingRank originalDeck restOfCards y rankToExclude
                                                                        where 
                                                                         instances = length (findIndices (\card -> rank card == rank x) originalDeck )

isFullHouse :: [Card] -> Bool
isFullHouse cards = answer
                    where
                        possibleRank = isXOfAKind cards cards 3 
                        answer = isJust(possibleRank) && isJust(isXOfAKindExcludingRank cards cards 2 (fromJust possibleRank))

isFlush :: [Card] -> Bool
isFlush cards = sameSuit cards

isTwoPair :: [Card] -> Bool
isTwoPair cards = answer 
                   where 
                    possibleRank = isXOfAKind cards cards 2
                    answer = isJust(possibleRank) && isJust(isXOfAKindExcludingRank cards cards 2 (fromJust possibleRank))

cmpCard :: Card -> Card -> Ordering
cmpCard cardOne cardTwo = compare (rank cardOne) (rank cardTwo)

--For each card index in the deck, we split the deck on both sides of it, merge them.
--Then calculate a random index to insert it into, split the deck at this index and insert it here.
sortCardHand :: [Card] -> [Card]
sortCardHand cards = sortBy cmpCard cards

--Always sort the card list first.

--Test data for card hands.
testCardHand = [Card Hearts Ace, Card Hearts King, Card Hearts Queen, Card Hearts Jack, Card Hearts Ten]
consecutiveTestCardHand = [Card Hearts Two, Card Hearts Three, Card Hearts Four, Card Hearts Seven, Card Hearts Six]
testBadCardHand = [Card Hearts Ace, Card Hearts Queen, Card Hearts Queen, Card Hearts Jack, Card Spades Ten]

sameSuit :: [Card] -> Bool
sameSuit [x,y] = suit x == suit y
sameSuit (x:y:cards) = suit x == suit y && sameSuit (y:cards)

evaluateHand :: [Card] -> Ranking
evaluateHand cards | isRoyalFlush sortedCards = RoyalFlush
                   | isStraightFlush sortedCards = StraightFlush
                   | isJust(isXOfAKind cards cards 4) = FourOfAKind
                   | isFullHouse cards = FullHouse --Doesn't need sorted cards.
                   | isFlush cards = Flush
                   | consecutiveCards sortedCards = Straight
                   | isJust(isXOfAKind cards cards 3) = ThreeOfAKind
                   | isTwoPair cards = TwoPair
                   | isJust(isXOfAKind cards cards 2) = OnePair
                   | otherwise = HighCard
                    where sortedCards = sortCardHand cards

--Never used, forgot about it?
-- cmpPlayer :: Player -> Player-> Ordering
-- cmpPlayer playerOne playerTwo = compare (evaluateHand (hand playerOne)) (evaluateHand (hand playerTwo))

allCardsOfNotRank :: [Card] -> Rank -> [Card] -> [Card]
allCardsOfNotRank [] excludeRank builtUpList = builtUpList
allCardsOfNotRank (x:restOfCards) excludeRank builtUpList = resultCards
                                       where 
                                        resultCards | rank x /= excludeRank = allCardsOfNotRank restOfCards excludeRank builtUpList++[x]
                                                    | otherwise = allCardsOfNotRank restOfCards excludeRank builtUpList

-- Functions below to determine the winner between two tied players given the type of hand they both have.
--If below functions return Nothing, it means its a tie.
compareTieStraightFlush :: Player -> Player -> Maybe Player
compareTieStraightFlush playerOne playerTwo = answer
    where
    playerOneHand = reverse (sortCardHand (hand playerOne))
    playerTwoHand = reverse (sortCardHand (hand playerTwo))
    playerOneHighCard = rank (head playerOneHand)
    playerTwoHighCard = rank (head playerTwoHand)
    answer | playerOneHighCard == playerTwoHighCard
                = Nothing
           | playerOneHighCard > playerTwoHighCard 
                = Just playerOne
           | otherwise = Just playerTwo

compareTieXOfAKindNoKickers:: Player -> Player -> Int -> Maybe Player
compareTieXOfAKindNoKickers playerOne playerTwo x = answer
 where
    playerOneKindRank = fromJust (isXOfAKind (hand playerOne) (hand playerOne) x)
    playerTwoKindRank = fromJust (isXOfAKind (hand playerTwo) (hand playerTwo) x)
    answer | playerOneKindRank > playerTwoKindRank 
             = Just playerOne
           | playerOneKindRank < playerTwoKindRank 
             = Just playerTwo
           | otherwise = playerTwoResult 
             where  
                playerOneKickerRank = rank (head (allCardsOfNotRank (hand playerOne) playerOneKindRank []))
                playerTwoKickerRank = rank (head (allCardsOfNotRank (hand playerTwo) playerTwoKindRank []))
                playerTwoResult | playerOneKickerRank > playerTwoKickerRank 
                                   = Just playerOne 
                                 | playerOneKickerRank < playerTwoKickerRank
                                   = Just playerTwo
                                 | otherwise = Nothing

compareTieFourOfAKind :: Player -> Player -> Maybe Player
compareTieFourOfAKind playerOne playerTwo = compareTieXOfAKindNoKickers playerOne playerTwo 4

compareTieXOfAKind :: Player -> Player -> Int -> Maybe Player
compareTieXOfAKind playerOne playerTwo x = winner
                                              where
                                                playerOneKindRank = fromJust(isXOfAKind (hand playerOne) (hand playerOne) x)
                                                playerTwoKindRank = fromJust(isXOfAKind (hand playerTwo) (hand playerTwo) x)
                                                playerOneKickers = allCardsOfNotRank (hand playerOne) playerOneKindRank []
                                                playerTwoKickers = allCardsOfNotRank (hand playerTwo) playerTwoKindRank []
                                                winner = 
                                                   determineWinnerViaKickers (playerOne, playerOneKickers) (playerTwo, playerTwoKickers)

compareTieThreeOfAKind :: Player -> Player -> Maybe Player 
compareTieThreeOfAKind playerOne playerTwo = compareTieXOfAKind playerOne playerTwo 3

compareTieFullHouse :: Player -> Player -> Maybe Player
compareTieFullHouse playerOne playerTwo = compareTieXOfAKindNoKickers playerOne playerTwo 3

compareTieFlush :: Player -> Player -> Maybe Player
compareTieFlush playerOne playerTwo = 
    determineWinnerViaKickers (playerOne, reverse (sortCardHand (hand playerOne))) 
                   (playerTwo, reverse(sortCardHand (hand playerTwo)))

compareTieTwoPair :: Player -> Player -> Maybe Player
compareTieTwoPair playerOne playerTwo = winner
                                         where
 --Need to determine first pair's rank and remove this from both players hands
  playerOneFirstPairRank = fromJust (isXOfAKind (hand playerOne) (hand playerTwo) 2)
  playerTwoFirstPairRank = fromJust (isXOfAKind (hand playerTwo) (hand playerTwo) 2)
  playerOneCardsExcludingFirstPair = allCardsOfNotRank (hand playerOne) playerOneFirstPairRank []
  playerTwoCardsExcludingFirstPair = allCardsOfNotRank (hand playerTwo) playerTwoFirstPairRank []
  playerOneSecondPairRank = fromJust (isXOfAKind playerOneCardsExcludingFirstPair playerOneCardsExcludingFirstPair 2)
  playerTwoSecondPairRank = fromJust (isXOfAKind playerTwoCardsExcludingFirstPair playerTwoCardsExcludingFirstPair 2)

  --Compare p1 and p2 highest ranks against each other.
  pOnesRanks = [playerOneFirstPairRank, playerOneSecondPairRank]
  pTwosRanks = [playerTwoFirstPairRank, playerTwoSecondPairRank]

  pOneKickerCard =  head (allCardsOfNotRank playerOneCardsExcludingFirstPair playerOneSecondPairRank [])
  pTwoKickerCard =  head (allCardsOfNotRank playerTwoCardsExcludingFirstPair playerTwoSecondPairRank [])

  winner | maximum pOnesRanks > maximum pTwosRanks = Just playerOne
         | maximum pOnesRanks < maximum pTwosRanks = Just playerTwo
         | minimum pOnesRanks > minimum pTwosRanks = Just playerOne
         | minimum pOnesRanks < minimum pTwosRanks = Just playerTwo
         | rank pOneKickerCard > rank pTwoKickerCard = Just playerOne
         | rank pOneKickerCard < rank pTwoKickerCard = Just playerTwo
         | otherwise = Nothing

compareTieOnePair :: Player -> Player -> Maybe Player
compareTieOnePair playerOne playerTwo = compareTieXOfAKind playerOne playerTwo 2

--Partial function however, requires reversed and sorted input to work.
--Helper function if all other special cases considered, we take remaining kicker cards and determine winner.
determineWinnerViaKickers :: (Player, [Card]) -> (Player, [Card]) -> Maybe Player
determineWinnerViaKickers (_, []) (_, []) = Nothing --Reached the end of both players hands.
determineWinnerViaKickers (playerOne, x:restOfHandOne) (playerTwo, y:restOfHandTwo) | rank x > rank y = Just playerOne
                                                                            | rank x < rank y = Just playerTwo
                                                                            | otherwise =
 determineWinnerViaKickers (playerOne, restOfHandOne) (playerTwo, restOfHandTwo)

--Test for this
pChips = Chips 10
p = Player "A" [Card Hearts Ten, Card Spades Ten, Card Hearts Jack, 
               Card Diamonds Jack, Card Diamonds Six] pChips False
q = Player "B" [Card Diamonds Ten, Card Clubs Ten, 
               Card Diamonds Queen, Card Spades Queen, Card Diamonds Seven] pChips False

-- Two pairs test 
testForKickerCards = [Card Hearts Five, Card Diamonds Five, Card Diamonds Six, Card Spades Six, Card Clubs Seven]
-- print :: String -> IO()
-- print word = putStrLn
determineBestPlayer :: Player -> Player -> Maybe Player--Takes two players and returns the player with the better hand.(&&)
determineBestPlayer playerOne playerTwo = winner
    where
    winner | evaluateHand (hand playerOne) > evaluateHand (hand playerTwo) =
                Just playerOne
            | evaluateHand (hand playerOne ) < evaluateHand (hand playerTwo) = 
                Just playerTwo
            | otherwise = playerTwoResult
                where
                evaluatedHand = evaluateHand (hand playerOne)
                playerTwoResult | evaluatedHand == StraightFlush || evaluatedHand == Straight
                                    = compareTieStraightFlush playerOne playerTwo
                                    | evaluatedHand == FourOfAKind
                                    = compareTieFourOfAKind playerOne playerTwo
                                    | evaluatedHand == FullHouse
                                    = compareTieFullHouse playerOne playerTwo
                                    | evaluatedHand == Flush || evaluatedHand == HighCard
                                    = compareTieFlush playerOne playerTwo
                                    | evaluatedHand == ThreeOfAKind 
                                    = compareTieThreeOfAKind playerOne playerTwo
                                    | evaluatedHand == OnePair = 
                                      compareTieOnePair playerOne playerTwo
                                    | evaluatedHand == TwoPair
                                    = compareTieTwoPair playerOne playerTwo
                                    | evaluatedHand == RoyalFlush
                                    = Nothing         

determineWinner :: [Player] -> [Player] -> [Player]
determineWinner [] winners = trace "Determined winners are:" winners 
determineWinner (x:restOfPlayers) winners = answer
                                             where
                                                answer | null winners =
                                                    determineWinner restOfPlayers (winners ++[x])
                                                       | isNothing result = 
                                                    determineWinner restOfPlayers (winners ++[x])
                                                       | isJust result && ( (name (fromJust result)) == name x) =
                                                    determineWinner restOfPlayers [x]
                                                       | isJust result && ( (name (fromJust result)) == headOfList) =
                                                    determineWinner restOfPlayers winners
                                                 where 
                                                  result = determineBestPlayer x (head winners)
                                                  headOfList = name (head winners)

setPlayerCards :: Player -> [Card] -> Player
setPlayerCards player playerNewHand 
 = player {hand = playerNewHand}

updateStatePlayers :: GameState -> [Player] -> GameState 
updateStatePlayers gameState updatedPlayers = gameState {activePlayers = updatedPlayers}

updateStateDeck :: GameState -> [Card] -> GameState
updateStateDeck gameState updatedDeck = gameState {gameDeck = updatedDeck}

updatePlayerChips :: Player -> Chips -> Player
updatePlayerChips player updatedChips= player {chips = updatedChips}

updateStateBet :: GameState -> Chips -> GameState
updateStateBet gameState updatedHighestBet = gameState {highestBet = updatedHighestBet}

-- data PlayerBet = PlayerBet { index :: Int, betChips :: Chips}
-- data ActiveBets = ActiveBets [PlayerBet]

-- data GameState = GameState {activePlayers :: [Player], gameDeck :: [Card], communityCards :: [Card], pot :: Chips, 
-- gameBets :: ActiveBets, dealerPosition :: Int, smallBlind :: Int, bigBlind :: Int}

--Deck, list of players, returns modified list of players and modified deck.
dealHoleCards :: [Card] -> [Player] -> ([Card], [Player]) -> ([Card], [Player])
dealHoleCards _ [] builtUpData = builtUpData --We've gone through all players, return updated data.
dealHoleCards deck (x:restOfPlayers) (newDeck, newPlayers) = dealHoleCards updatedDeck restOfPlayers (updatedDeck,newPlayers++[updatedPlayer])
 where 
  result = dealCards 2 deck
  updatedDeck = snd result
  updatedPlayer = setPlayerCards x (fst result)

getNthPlayer :: (GameState, Int) -> Player
setNthPlayer :: (Player, Int, GameState) -> GameState

getNthPlayer (gameState,n)= nthPlayer 
 where 
  allPlayers = activePlayers gameState
  (before, nthPlayer:after) = splitAt n allPlayers

setNthPlayer (updatedPlayer, n, gameState) = updatedGameState 
 where 
  allPlayers = activePlayers gameState
  (before, _:after) = splitAt n allPlayers
  updatedGameState = updateStatePlayers gameState (before ++ [updatedPlayer] ++ after)

getNthBet :: (GameState, Int) -> Chips
setNthBet :: (Chips, Int, GameState) -> GameState
setGameBets :: (GameState, [Chips]) -> GameState

setGameBets (gameState, updatedChipList) = gameState { gameBets = updatedChipList}

getNthBet (gameState,n) | n > (length allChips)-1 = nthBet
                        | otherwise = nthBet
 where 
  allChips = gameBets gameState
  (before, nthBet:after) = splitAt n allChips

setNthBet (updatedBet, n, gameState) = updatedGameState 
 where 
  allChips = gameBets gameState
  (before, nthChip:after) = splitAt n allChips
  updatedGameState = setGameBets (gameState, (before ++ [updatedBet] ++ after))
-- setNthPlayerDealerValue :: (GameState, Int) -> GameState
-- setNthPlayerDealerValue = updatedGameState 
--  where 
--   players = activePlayers updatedGameState

--Returns updated player list.
updateNthPlayerMinusChips :: Int -> [Player] -> Chips -> [Player]
updateNthPlayerMinusChips n players newChip = before ++ [updatedPlayer] ++ after
 where 
  (before, nthPlayer:after) = splitAt n players
  updatedChipCount = max zeroChips ((chips nthPlayer) - newChip) --Minimum chips player can have is 0.
  updatedPlayer = updatePlayerChips nthPlayer updatedChipCount

data PlayerAction =  Call | Fold | Raise| Check | Bet
    deriving (Enum, Bounded, Show, Eq)

getRandomPlayerAction :: IO PlayerAction
getRandomPlayerAction = do --fromEnum (maxBound :: PlayerAction)) set 2 to this again when want fold again.
    randomIndex <- randomRIO (fromEnum (minBound :: PlayerAction),2)
    return $ toEnum randomIndex

--Return nothing if the player fails to bet this much.
callPlayer :: (Int, GameState) -> Maybe GameState
callPlayer (n, gameState) | playerBalance >= amountToPay = 
                            let updatedPlayer = player { chips = (playerBalance - amountToPay)}
                                updatedGameState = setNthPlayer(updatedPlayer, n,gameState)
                                updatedGameState0 = updatedGameState{ pot = (pot updatedGameState) + amountToPay}
                                updatedGameState1 = setNthBet(highestBet updatedGameState0, n, updatedGameState0)
                            in trace "Player had enough chips" Just updatedGameState1
                          | playerBalance < amountToPay = Nothing
                          where 
                            playersCurrentBet = getNthBet(gameState,n)
                            amountToPay = (highestBet gameState) - playersCurrentBet
                            player = getNthPlayer(gameState, n)
                            playerBalance = chips player

raisePlayer :: (Int, GameState) -> Maybe GameState
raisePlayer (n, gameState) | playerBalance >= amountToPay = 
                             let updatedPlayer = player {chips = (playerBalance - amountToPay)}
                                 updatedGameState = setNthPlayer(updatedPlayer, n, gameState)
                                 updatedGameState0 = updatedGameState{pot = (pot updatedGameState) + amountToPay}
                                 updatedHighestBet = (highestBet updatedGameState0) * 2
                                 updatedGameState1 = setNthBet(updatedHighestBet, n,updatedGameState0)
                                 updatedGameState2 = updatedGameState1 {highestBet = updatedHighestBet}
                              in trace ("Player has enough chips to raise, new highest bet is:" ++ show updatedHighestBet)
                              Just updatedGameState2 
                            | playerBalance < amountToPay = Nothing
                            where 
                              player = getNthPlayer(gameState, n)
                              playersCurrentBet = getNthBet(gameState,n)
                              amountToPay = ((highestBet gameState) * 2) - playersCurrentBet
                              playerBalance = chips player 

foldPlayer :: (Int, GameState) -> Maybe GameState
foldPlayer (playerIndex,gameState) = updatedGameState
 where 
  nthPlayer = getNthPlayer(gameState, playerIndex)
  updatedPlayer = nthPlayer {active = False}
  updatedGameState = Just (setNthPlayer(updatedPlayer,playerIndex,gameState))

processNthPlayer :: (PlayerAction, Int,GameState) -> IO GameState
processNthPlayer (action, n, gameState) | not (active player) = return gameState
                                        | (action == Raise || action == Call) && isJust(applyActionOnPlayer) = 
                                          return (fromJust(applyActionOnPlayer))
                                        | action == Raise && isNothing(applyActionOnPlayer) = 
                                            case () of 
                                                _| (strat player) == Human -> do
                                                   putStrLn "You are too poor to raise, please call or fold."
                                                   choice <- getPlayerAction Human
                                                   processNthPlayer (choice, n, gameState)
                                                 | otherwise -> 
                                                   processNthPlayer (Call,n,gameState)
                                                  -- trace "Player ain't got no chips for a raise, trying to do a call." 
                                            -- case (strat player) of 
                                            --    _| (strat player) == Human -> do
                                            --       choice <- getPlayerAction 
                                            --       processNthPlayer (choice, n, gameState)
                                            --     | otherwise -> 
                                            --       processNthPlayer (Call,n,gameState)
                                        | action == Call && isNothing(applyActionOnPlayer) = 
                                            case () of 
                                                  _| (strat player) == Human -> do
                                                    putStrLn "You are too poor to call, kill yourself i mean fold."
                                                    choice <- getPlayerAction Human
                                                    processNthPlayer (choice, n, gameState)
                                                   | otherwise -> do
                                                     putStrLn ("Player" ++ show (name player) ++ "can't afford to pay, what a loser!")
                                                     processNthPlayer (Fold,n,gameState)
                                            -- trace "Player ain't go no chips for a call" processNthPlayer (Fold, n, gameState)
                                        | action == Fold = return $ fromJust(applyActionOnPlayer)
                                        where
                                          
                                          player = trace ("Player:" ++ show( getNthPlayer(gameState, n)) ) getNthPlayer(gameState, n)
                                          applyActionOnPlayer | action == Call = trace "Calling:" callPlayer(n, gameState)
                                                              | action == Raise = trace "Raising:" raisePlayer(n, gameState)
                                                              | action == Fold = trace "Folding:" foldPlayer(n, gameState)

--Returns winner's index if only one person remaining.
allExceptOneFolded :: GameState -> Maybe (Int)
allExceptOneFolded gameState | length remainingPlayers == 1 = Just (head remainingPlayers)
                             | otherwise = Nothing
                            where 
                              players = activePlayers gameState
                              remainingPlayers = [index | (x,index) <- (zip players [0..]), active x]

allPlayersMatched :: (GameState,Maybe Chips) -> Bool
allPlayersMatched (gameState,optionalLimit) = check betsAndPlayers [] (matchNumber)
 where 
  matchNumber | isNothing optionalLimit = highestBet gameState
              | otherwise = fromJust optionalLimit
  allBets = trace ("Game Bets:" ++ show (gameBets gameState) ++ "\n Players:" ++ show(activePlayers gameState))gameBets gameState
  allPlayers = activePlayers gameState
  betsAndPlayers = zip allPlayers allBets 
  check :: [(Player, Chips)] -> [Player]-> Chips -> Bool 
  check [] builtUpPlayers highestBet  | length builtUpPlayers >= 2 = True --We only continue to round if we have at least 2 players matching bet
                                     | otherwise = False --Otherwise we return false and eventually determine winner.
  check ((player,pBet):restOfPlayers) builtUpPlayers highestBet  | (active player) && (pBet == highestBet) = 
                                                                      check restOfPlayers (builtUpPlayers ++ [player]) highestBet 
                                                                 | (active player) && (pBet /= highestBet) = 
                                                                      False
                                                                 | otherwise = check restOfPlayers builtUpPlayers highestBet 
getAggressivePlayerAction :: IO PlayerAction
getAggressivePlayerAction = do 
  randomIndex <- randomRIO(1::Int,10)
  case (randomIndex) of 
          _| randomIndex >= 6 && (randomIndex <= 10) ->
             return Raise
           | (randomIndex > 2) && (randomIndex < 6) ->
             return Call
           | otherwise ->
             return Fold

getPassivePlayerAction :: IO PlayerAction
getPassivePlayerAction = do
  randomIndex <- randomRIO(fromEnum(minBound::PlayerAction), 1)
  return $ toEnum randomIndex

getPlayerAction :: PlayerStrategy -> IO PlayerAction
getPlayerAction strat = 
  case (strat) of 
       _| strat == RandomPlayer ->
         getRandomPlayerAction
        | strat == PassivePlayer -> 
          getPassivePlayerAction
        | strat == AggressivePlayer ->
          getAggressivePlayerAction 
        | strat == Human -> do
          putStrLn "Would you like to 'Raise','Call' or 'Fold'"
          choice <- getLine
          case (choice) of 
               _| choice == "Raise" ->
                  return Raise
                | choice == "Call" ->
                  return Call
                | choice == "Fold" ->
                  return Fold
                | otherwise -> do
                  putStrLn "Enter valid choice, only 'Raise', 'Call' or 'Fold'"
                  getPlayerAction Human

--Get a player action based on their strat.
-- getPlayerAction :: PlayerStrategy -> IO PlayerAction
-- getPlayerAction strat | strat == RandomPlayer = 
--                         getRandomPlayerAction
--                       | strat == PassivePlayer = 
--                         getPassivePlayerAction
--                       | strat == AggressivePlayer =
--                         getAggressivePlayerAction
--                       | strat == Human do
--                         let putStrLn "Would you like to 'Raise','Call' or 'Fold'"
--                         choice <- getLine 
                      -- | otherwise = result --Smart player not implemented yet.

--Either check or bet.
getFlopInitialPlayerAction :: PlayerStrategy -> IO PlayerAction
getFlopInitialPlayerAction strat = do
  if (strat == RandomPlayer)
    then do
      randomNo <- randomRIO(4::Int,5::Int)
      return $ case randomNo of
        4-> Check
        5-> Bet
  else do
    case (strat) of
          _| strat == PassivePlayer ->
            return Check
           | strat == AggressivePlayer -> do
             randomNo <- randomRIO(1::Int, 10::Int)
             case (randomNo) of
                    _| randomNo > 3 ->
                      return Bet
                    | otherwise ->
                      return Check
           | strat == Human -> do
              putStrLn("Do you wish to check or bet?\n")
              choice <- getLine 
              case (choice) of 
                       _| choice == "Check" ->
                          return Check
                        | choice == "Bet" ->
                          return Bet
                        | otherwise -> do
                          putStrLn "Invalid choice, either 'Check' or 'Bet'"
                          getFlopInitialPlayerAction(Human)
       

--Will take in list of players and recursively raise, bet, all in each player until all of them have 
--folded or all of them have the same bets.

--Initially called with highestBet = bigBlindRequirement as this is the highest bet, 
--If someone raises, this highest bet should be updated.
--As we go along, the player bets list tuple should also be updated to represent correct 
--bets for each player.
updateAllPlayers :: (Int, GameState) -> IO GameState
updateAllPlayers (startPlayerIndex,gameState) = do
  let retrievedHighestBet = highestBet gameState
  let players = activePlayers gameState
  let newStartPlayerIndex = startPlayerIndex `mod` length players
  let player = getNthPlayer(gameState,newStartPlayerIndex)
  let isThereAWinner = allExceptOneFolded(gameState)

  case () of 
            _| not (active player) -> 
               updateAllPlayers(newStartPlayerIndex+1, gameState)
             | allPlayersMatched(gameState, Nothing) ->
               let resetPlayerBets = replicate (length players) 0
                   newGameState = gameState{gameBets = resetPlayerBets, highestBet = (Chips 0)}
                   newGameState2 = transitionGameState newGameState
                in trace ("All players have agreed upon a single bet, move on to new stage")
                   return newGameState2
             | isJust(isThereAWinner) ->
                --Pay the winner.(&&)
                let theWinner = getNthPlayer(gameState, fromJust(isThereAWinner))
                    paidPlayer = trace ("Paying the player" ++ show(pot gameState)) theWinner{chips = (chips theWinner) + (pot gameState)}
                    -- paidPlayerList = trace ("arg1:" ++ 
                    --                  show (paidPlayer) ++ 
                    --                  " arg2:" ++ 
                    --                  show(activePlayers gameState)++
                    --                  " arg3:" ++ show(fromJust(isThereAWinner)))
                    --                  setNthPlayerViaList(paidPlayer, activePlayers gameState, fromJust(isThereAWinner))
                    paidPlayerList = setNthPlayerViaList(paidPlayer, activePlayers gameState, fromJust(isThereAWinner))
                    updatedGameState = trace "about t update game state" gameState {handState = HandOver, 
                                                  winners = [getNthPlayer(gameState, fromJust(isThereAWinner))],
                                                  activePlayers = paidPlayerList
                                                  }
                in trace "returned" return updatedGameState
              | isNothing isThereAWinner -> do
                randomPlayerAction <- getPlayerAction(strat player)
                updatedGameState <-  processNthPlayer(randomPlayerAction,newStartPlayerIndex,gameState)
                updateAllPlayers(newStartPlayerIndex+1, updatedGameState)

--Change to return GameState, temporarily says we return players.
preFlopRound :: GameState -> IO GameState
preFlopRound gameState = do
  
      --Initialise a list of length as many players there are with all 0 bets.
  let playerBets = replicate (length (activePlayers gameState)) 0
      betsInitialisedGameState = gameState { gameBets = playerBets}
      --Deal 2 cards to each player.
      cardsAndPlayers = dealHoleCards(gameDeck betsInitialisedGameState) (activePlayers betsInitialisedGameState) ([],[])
      newGameState = (betsInitialisedGameState {gameDeck = (fst cardsAndPlayers)}) {activePlayers = (snd cardsAndPlayers)}

      newGameState2 = updateStateBet newGameState bigBlindRequirement --
      
      --Makes guy at dealer position and updates his dealer attribute.
      dealerPositionIndex = dealerPosition newGameState2 
      playerAtDealerPosition = getNthPlayer (newGameState2, dealerPositionIndex)
      updatedPlayerDealer = playerAtDealerPosition {dealer = True}
      newGameState3 = setNthPlayer(updatedPlayerDealer, dealerPositionIndex, newGameState2)

  -- done Actually set the player at dealer position to dealer attribute to true

      --Get small blind and dealer position.
      smallBlindIndex = smallBlind newGameState3
      bigBlindIndex = bigBlind newGameState3
      players = activePlayers newGameState3
      --Subtract small blind fee from person small blind position
      updatedPlayers0 = updateNthPlayerMinusChips smallBlindIndex players smallBlindRequirement
      --Subtract big blind fee from person at big blind position
      updatedPlayers1 = updateNthPlayerMinusChips bigBlindIndex updatedPlayers0 bigBlindRequirement

      newGameState4 = newGameState3 { activePlayers = updatedPlayers1, pot = bigBlindRequirement + smallBlindRequirement}
      newGameState5 = setNthBet(bigBlindRequirement, bigBlind newGameState4, newGameState4)
      newGameState6 = setNthBet(smallBlindRequirement, smallBlind newGameState4, newGameState5)
    
      --Runs preflop update on gameState
      in updateAllPlayers(bigBlindIndex + 1,newGameState6) 

dealCommunityCards :: GameState -> GameState
dealCommunityCards gameState = answer 
 where 
  answer | handState gameState == Flop = 
          --If we are in the flop stage, deal 3 community cards.
           let (newCommunityCards, newGameDeck) = dealCards 3 (gameDeck gameState)
               updatedGameState = gameState {gameDeck = newGameDeck, communityCards = newCommunityCards}
           in updatedGameState
           --If for river or turn, we only need to deal 1 community card.
         | (handState gameState == Turn) || ((handState gameState) == River) = 
           let (newCommunityCards, newGameDeck) = dealCards 1 (gameDeck gameState)
               updatedGameState = gameState { gameDeck = newGameDeck, communityCards = (communityCards gameState) ++ newCommunityCards}
           in updatedGameState

processInitialPlayer :: (GameState, Int, Int) -> IO (GameState,Maybe Int)
processInitialPlayer (gameState, position, lastPos)= do
  let initialPlayerIndex = position `mod` (length(activePlayers gameState))
      lastPlayerIndex = lastPos `mod` (length(activePlayers gameState))
      player = getNthPlayer(gameState, initialPlayerIndex)
  if not (active player) then --If this player is out of the game, skip him and move to the next player left of the dealer.
    processInitialPlayer (gameState,initialPlayerIndex+1, lastPos)
  else
    do
    randomPlayerAction <- getFlopInitialPlayerAction(strat player)
    if (randomPlayerAction == Check) then --If guy checks, pass the opportunity to the next player.
        --If this player checks, check if he is the last player who needs to check for everybody to match.
        if ((initialPlayerIndex == lastPlayerIndex) && allPlayersMatched(gameState, Just zeroChips)) then
          
          trace ("Player:" ++  show (name player) ++ "also matched, he's the last guy") 
          return (transitionGameState gameState, Nothing)
        else -- He is not the last player or not everyone has bet the same amount.
          trace ("Player" ++ name player ++ "checked" ++
                "current index:" ++ show(initialPlayerIndex ) 
                ++ "last index:" ++ show(lastPlayerIndex))
                processInitialPlayer(gameState, initialPlayerIndex+1,lastPlayerIndex)
    else do
      --Check if this player can even do a free bet if he can't, force him to check.
      if (chips player == 0) then
        trace ("Player" ++ show (name player) ++" can't do initial bet, he is broke. Forcing him to check:")  processInitialPlayer(gameState, initialPlayerIndex+1, lastPlayerIndex)
      else do
        newHighestBet <- generateFreeBet player
        let updatedPlayer = trace ("The player " ++ name player ++ ":"++ show initialPlayerIndex ++ 
                                  " decided to bet: " ++ show newHighestBet ++ 
                                  ", initial chips: " ++ show (chips player) ++ 
                                  ", remaining chips: " ++ show ((chips player) - newHighestBet)
                                  )
                            player {chips = (chips player) - newHighestBet}
            --Update the remaining chips of the player if he bets, game highest bet and the gameBets array and the pot.
            updatedGame = setNthPlayer(updatedPlayer, initialPlayerIndex, gameState)
            updatedGame0 = updatedGame {pot = (pot updatedGame) + newHighestBet, highestBet = newHighestBet}
            in return  ((setNthBet(newHighestBet, initialPlayerIndex, updatedGame0)), Just position)
 
chipsToInt :: Chips -> Int
chipsToInt (Chips x) = x
--Returns a bet that the player can afford. 
generateFreeBet :: Player -> IO Chips
generateFreeBet player = do
  let balance = chips player
  randomBet <- randomRIO(1, chipsToInt balance)
  return (Chips randomBet)

--Take the index, look up player at index, check if he's valid, return this index if valid, otherwise increment.
nextValidFromDealer :: ([Player],Int,Int) -> Int
nextValidFromDealer (players, index,direction) | active playerAtIndex = safeIndex
                                               | otherwise = nextValidFromDealer(players, safeIndex + direction,direction)
                                                where 
                                                  safeIndex = (index + length(players)) `mod` length(players)
                                                  (before, playerAtIndex:after) = splitAt safeIndex players

runRound :: GameState -> IO GameState
runRound gameState = do
  let updatedGameState = trace ("In flop round now, dealing community cards, game state:" ++ show (handState gameState)) (dealCommunityCards gameState)
      pls = activePlayers updatedGameState --alias
      nextValidPlayerLeftOfDealer = nextValidFromDealer(pls,(dealerPosition updatedGameState) + 1, 1)
  (newGameState,position) <- trace ("Dealer pos:" ++ show (dealerPosition updatedGameState)
                                    ++ " initial index." ++ show (nextValidPlayerLeftOfDealer)
                                    ++ " last index:" ++ show (nextValidFromDealer(pls,nextValidPlayerLeftOfDealer-1,-1))
                                   ) 
                                    processInitialPlayer(updatedGameState, 
                                                        nextValidPlayerLeftOfDealer,
                                                        nextValidFromDealer(pls,nextValidPlayerLeftOfDealer-1,-1)
                                                        )
  --If we are still in the flop round.
  case() of 
            _| handState newGameState == handState gameState->
               trace ("We are still in the" ++ show (handState newGameState ) ++ " need to process this round.")
               updateAllPlayers(fromJust(position)+1, newGameState)
             | otherwise ->
               trace ("Moved on to next round" ++ show (handState newGameState ) ) return newGameState

transitionGameState :: GameState -> GameState
transitionGameState gameState | state == PreFlop = 
                                gameState { handState = Flop}
                              | state == Flop = 
                                gameState { handState = Turn}
                              | state == Turn = 
                                gameState {handState = River}
                              | state == River = 
                                gameState {handState = ShowDown}
                              | state == ShowDown =
                                gameState {handState = HandOver}
                              where 
                                state = handState gameState

checkWinner :: GameState -> Maybe [Player]
checkWinner gameState | handState gameState == HandOver = 
                        trace ("Got winner:" ++ show (winners gameState))
                        Just (winners gameState)
                      | otherwise = Nothing

setNthPlayerViaList :: (Player, [Player],Int) -> [Player]
setNthPlayerViaList (updatedPlayer, players, n) = trace ("middle player was:" ++ show (midPl))before ++ [updatedPlayer] ++ after
 where 
  (before, midPl:after) = trace "within set n player via list" splitAt n players

resetPlayers :: [Player] -> [Player]
resetPlayers [] = []
resetPlayers (x:players) = newPlayer:resetPlayers(players)
  where
    newPlayer = x {hand = [], dealer = False, active = (chips x > 0)}

reset :: GameState -> IO GameState
reset gameState = do
  --Filter out broke players, reset all normal players hands.
  --Reset pot to 0, reset gameBets
  --Reset all player hands, the ones who have zero chips need to be set to inactive. Set everybody's dealer attribute to false.
  let players = resetPlayers(activePlayers gameState)
      resetBets = replicate (length (players)) 0
      newDealerPos = (dealerPosition gameState + 1) `mod` length (players)
      newSmallBlindPos = (smallBlind gameState + 1) `mod` length (players)
      newBigBlindPos = (bigBlind gameState + 1) `mod` length (players)
      --Set new dealer.
      playerAtDealerPos = getNthPlayer(gameState, newDealerPos)
      setDealerPlayer = playerAtDealerPos{dealer = True}
      newPlayers = setNthPlayerViaList(setDealerPlayer, players, newDealerPos)
  newShuffledGameDeck <- shuffledDeck
  let newGameState = gameState{gameBets = resetBets, pot = 0, winners = [], handState = PreFlop, 
      dealerPosition = newDealerPos, smallBlind = newSmallBlindPos, bigBlind = newBigBlindPos, communityCards = [],
      gameDeck = newShuffledGameDeck, activePlayers = newPlayers, highestBet = (Chips 0)}
  return newGameState

strongerHand :: ([Card],[Card]) -> [Card]
strongerHand (handOne, handTwo)| length handOne == 0 = handTwo
                             | length handTwo == 0 = handOne
                             | h1Rank > h2Rank = handOne
                             | h2Rank > h1Rank = handTwo
                             | h1Rank == h2Rank = handOne --Either hand is ok!
                        where 
                          h1Rank = evaluateHand handOne
                          h2Rank = evaluateHand handTwo

--Returns the strongest hand card list the player can form.
getStrongestHands :: ([[Card]], [Card]) -> [Card]
getStrongestHands ([], winningHand) = winningHand
getStrongestHands ((x:restOfHands),winningHand) = getStrongestHands (restOfHands, strongestHand)
                                                where 
                                                  strongestHand = strongerHand(x,winningHand)
combinations :: Int -> [a] -> [[a]]
combinations 0 _  = [[]]
combinations _ [] = []
combinations n (x:xs) =
  (map (x:) (combinations (n-1) xs)) ++ (combinations n xs)

computeStrongestHands :: ([Player], [Card]) -> [Player]
computeStrongestHands ([x], commCards) = [newPlayer]
  where 
    longHand = trace "Computing strongest hands for each player" hand x ++ (commCards) 
    cardCombinations = combinations 5 longHand
    newPlayer = x{hand = getStrongestHands(cardCombinations,[])}
computeStrongestHands (x:players,commCards) = newPlayer:computeStrongestHands(players,commCards)
 where 
  longHand = hand x ++ (commCards) 
  cardCombinations = combinations 5 commCards
  newPlayer = x{hand = getStrongestHands(cardCombinations,[])}

removePlayer:: ([Player], Player) -> [Player]
removePlayer ([], _) = []
removePlayer (x:restOfPlayers, target) | x == target = restOfPlayers
                                       | otherwise = [x] ++ removePlayer(restOfPlayers, target)

splitPotAcrossMultipleWinners :: ([Player], [Player],Chips) -> [Player]
splitPotAcrossMultipleWinners ([], [],_) = []
splitPotAcrossMultipleWinners (x:players, winners, remainingPot) | (active x) && (any (\y -> x==y) winners) = 
                                                                     let income | remainingPot == 0 = 0
                                                                                | otherwise = 
                                                                                  trace ("Paying player:" ++ show(name x) ++ show(remainingPot `div` (Chips (length winners))))
                                                                                  remainingPot `div` (Chips (length winners)) --Explicit cast.
                                                                         updatedPlayer = x{chips = (chips x) + income} 
                                                                         remainingWinners = removePlayer(winners,updatedPlayer) --Remove this player from the winners list. 
                                                                     in [updatedPlayer] ++ splitPotAcrossMultipleWinners(players, remainingWinners, remainingPot - income)
                                                                   | otherwise = [x] ++ splitPotAcrossMultipleWinners(players, winners, remainingPot)

showDownRound :: GameState -> GameState
showDownRound gameState | length (winners gameState) == 1 = 
                          let player = head (winners gameState)
                              indexN = elemIndex player (winners gameState) --Get the one guy who won's position.
                              updatedPlayer = player {chips = (chips player) + pot gameState}
                              newGameState = setNthPlayer(updatedPlayer,fromJust(indexN), gameState)
                          in newGameState
                        | otherwise = 
                          let playersWithStrongHands = 
                                computeStrongestHands ((filter (\x -> active x) (activePlayers gameState)),
                                communityCards gameState)
                              determinedWinners = determineWinner playersWithStrongHands []
                              newPlayers = splitPotAcrossMultipleWinners (activePlayers gameState, determinedWinners, pot gameState)
                              determinedWinnersIndices = trace ("Indices of winners:" ++ show ([head (findIndices (\y -> y==x) (activePlayers gameState)) | x <- determinedWinners]) )
                                                         [head (findIndices (\y -> y==x) (activePlayers gameState)) | x <- determinedWinners]
                              --Update player and winner list.                          
                              newGameState = gameState{activePlayers = newPlayers, winners = determinedWinners,handState = HandOver}
                          in trace ("Card combos:" ++ show (computeStrongestHands ((filter (\x -> active x) (activePlayers gameState)),
                                communityCards gameState)) ) newGameState

  --Take all winners. If just 1 winner, give this guy all the pot money. Prep for new round (Set pot to 0. Initialise all bets to zero, 
  --update new dealer and small blind, big blind positions)
  -- If multiple winners, we need to use their hole cards, comm cards and determine the best possible permutation (highest rank) 5 card set
  -- Then compare this against other players best possible permutation. But we just need to set their hand to the best permutation and 
  --pass into determineWinners which will give us a list of players. We then split the pot amongst these players and prep for new round.
bettingRound :: GameState -> IO GameState
bettingRound gameState = do
  case () of 
          _| handState gameState == PreFlop -> trace "Made it out alive"
             preFlopRound gameState
           | (handState gameState == Flop)
             || (handState gameState == Turn)
             || (handState gameState == River) ->
             runRound gameState 
           | handState gameState == ShowDown ->
             return (showDownRound gameState)

onePlayerToRuleThemAll :: [Player] -> Maybe Player
onePlayerToRuleThemAll gamePlayers | isWinner = 
                                     let actualWinner = find (\a -> (chips a) /= zeroChips ) gamePlayers
                                     in actualWinner
                                    | otherwise = Nothing
                                  where 
                                    --The count of people with zero chips should equal to length of players minus 1. 
                                    --So everybody except one person has zero chips.
                                    isWinner = length ([x | x <- gamePlayers, chips x == zeroChips]) == (length gamePlayers) -1

cmpPlayer :: Player -> Player -> Ordering
cmpPlayer playerOne playerTwo = compare (chips playerOne) (chips playerTwo)

sortPlayersByChips :: [Player] -> [Player]
sortPlayersByChips players = sortBy cmpPlayer players

--Refactoring TO DO: 
--ADD Functionality for ties. Currently only accounts for scenario
--where we have just one winner.
gameLoop :: (GameState,Int, Int)-> IO GameState
gameLoop (gameState, maxNoRounds, noTimesRun) | maxNoRounds == noTimesRun = 
                                                let winner = last (sortPlayersByChips (activePlayers gameState))
                                                    newGameState = trace ("Reached 100 rounds, the richest player is:" ++ 
                                                                          show (last (sortPlayersByChips (activePlayers gameState))) ++ 
                                                                          " list of players to verify this:" ++ 
                                                                          show (activePlayers gameState)
                                                                          )
                                                                   gameState{winners = [winner]}
                                                in return newGameState  
gameLoop (gameState, maxNoRounds, noTimesRun) = do

  updatedGame <- trace "Finna run a  betting round" bettingRound gameState
  if (isJust (checkWinner updatedGame)) --If at any point, we have a winner. We prep the game for a new hand and run a new hand.
    then do
      --Lets check whether one player has all the chips and everybody else has zero.
      if (isJust(onePlayerToRuleThemAll (activePlayers gameState))) then do
          let theRuler   = fromJust(onePlayerToRuleThemAll(activePlayers gameState))
              finalState = trace ("It took us:" ++ show (noTimesRun) ++ " rounds, winner is:" ++ show(onePlayerToRuleThemAll(activePlayers gameState))) 
                           updatedGame {winners = [theRuler]}
          return finalState

      else do
          resetGameState <- trace ("Resetting game state,community cards were:"
                            ++ show(communityCards updatedGame) ++ " pot was:" ++ show (pot updatedGame) ++ "Preparing new hand, redealing,reshuffling...")
                            reset updatedGame
          gameLoop(resetGameState, maxNoRounds, noTimesRun + 1)
  else -- Continue current hand until we do have actual winners.
    gameLoop(updatedGame, maxNoRounds,noTimesRun)
 
a = Player "A" [] pChips True True RandomPlayer
b = Player "B" [] pChips False False RandomPlayer        
c = Player "C" [] pChips False True RandomPlayer
d = Player "D" [] startingChips False False RandomPlayer
e = Player "E" [] startingChips False False RandomPlayer
f = Player "F" [] startingChips False True RandomPlayer

testPlayers :: [Player]
testPlayers = [a,b,c,d,e,f]  

startingChips :: Chips
startingChips = 100

smallBlindRequirement :: Chips
smallBlindRequirement = 1

zeroChips :: Chips
zeroChips = 0

bigBlindRequirement :: Chips
bigBlindRequirement = smallBlindRequirement * 2

initialiseGameState :: IO GameState
initialiseGameState = do 
    shuffledDeck <- shuffledDeck
    return $ GameState testPlayers shuffledDeck [] zeroChips [] 0 1 2 bigBlindRequirement [] PreFlop

main :: IO()
main = do
  gameState  <- initialiseGameState
  gs <- gameLoop(gameState, 100,0)
  print gs

