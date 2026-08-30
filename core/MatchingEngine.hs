-- | A simple matching engine for Treo Market
-- 
-- This module implements a basic limit order book matching engine for the
-- Treo Market simulation. It handles orders for committees, goods, and
-- derivative stregdollars (𝓕'$).

module MatchingEngine where

import Data.List (sortBy, delete, insert, insertBy)
import Data.Maybe (isJust, fromJust, isNothing)
import Data.Ord (comparing)
import qualified Data.Map as Map

-- | Order side: Buy or Sell
data Side = Buy | Sell deriving (Show, Eq, Ord, Read)

-- | Order type: Limit or Market
data OrderType = Limit | Market deriving (Show, Eq, Ord, Read)

-- | An order in the market
data Order = Order {
    orderId :: Int,
    side :: Side,
    orderType :: OrderType,
    symbol :: String,      -- Committee name, good name, or "𝓕'$" for derivative stregdollars
    quantity :: Int,       -- Number of shares/units
    price :: Maybe Int,    -- Price in 𝓕'$ (Nothing for market orders)
    memberId :: String     -- Member identifier
} deriving (Show, Eq)

-- | Order book for a single symbol
data OrderBook = OrderBook {
    bids :: [Order],       -- Buy orders sorted by price descending
    asks :: [Order]        -- Sell orders sorted by price ascending
} deriving (Show)

-- | The matching engine state
data MatchingEngine = MatchingEngine {
    orderBooks :: Map.Map String OrderBook,
    nextOrderId :: Int,
    memberBalances :: Map.Map String Int  -- Member ID -> 𝓕'$ balance
} deriving (Show)

-- | Initialize a new matching engine
newEngine :: MatchingEngine
newEngine = MatchingEngine {
    orderBooks = Map.empty,
    nextOrderId = 1,
    memberBalances = Map.empty
}

-- | Initialize an empty order book
emptyOrderBook :: OrderBook
emptyOrderBook = OrderBook {
    bids = [],
    asks = []
}

-- | Create a new limit order
newLimitOrder :: Side -> String -> Int -> Int -> String -> Order
newLimitOrder side' symbol' quantity' price' memberId' =
    Order {
        orderId = 0,  -- Will be set by the engine
        side = side',
        orderType = Limit,
        symbol = symbol',
        quantity = quantity',
        price = Just price',
        memberId = memberId'
    }

-- | Create a new market order
newMarketOrder :: Side -> String -> Int -> String -> Order
newMarketOrder side' symbol' quantity' memberId' =
    Order {
        orderId = 0,
        side = side',
        orderType = Market,
        symbol = symbol',
        quantity = quantity',
        price = Nothing,
        memberId = memberId'
    }

-- | Add an order to the engine
addOrder :: MatchingEngine -> Order -> (MatchingEngine, [Trade])
addOrder engine order = 
    let orderWithId = order { orderId = nextOrderId engine }
        engineWithId = engine { nextOrderId = nextOrderId engine + 1 }
    in case orderType order of
        Market -> processMarketOrder engineWithId orderWithId
        Limit -> processLimitOrder engineWithId orderWithId

-- | Process a market order (matches immediately)
processMarketOrder :: MatchingEngine -> Order -> (MatchingEngine, [Trade])
processMarketOrder engine order@(Order { side = Buy }) = 
    matchOrder engine order (getAsks engine (symbol order))
processMarketOrder engine order@(Order { side = Sell }) = 
    matchOrder engine order (getBids engine (symbol order))

-- | Process a limit order (may be added to book if not fully matched)
processLimitOrder :: MatchingEngine -> Order -> (MatchingEngine, [Trade])
processLimitOrder engine order@(Order { side = Buy, price = Just priceVal }) = 
    let matchingAsks = filter (\(Order { price = Just askPrice }) -> askPrice <= priceVal) (getAsks engine (symbol order))
    in if null matchingAsks
        then addToBook engine order
        else matchOrder engine order matchingAsks
processLimitOrder engine order@(Order { side = Sell, price = Just priceVal }) = 
    let matchingBids = filter (\(Order { price = Just bidPrice }) -> bidPrice >= priceVal) (getBids engine (symbol order))
    in if null matchingBids
        then addToBook engine order
        else matchOrder engine order matchingBids
processLimitOrder engine order = addToBook engine order

-- | Match an order against existing orders
matchOrder :: MatchingEngine -> Order -> [Order] -> (MatchingEngine, [Trade])
matchOrder engine _ [] = (engine, [])
matchOrder engine incomingOrder@(Order { quantity = 0 }) _ = (engine, [])
matchOrder engine incomingOrder matchingOrders = 
    let firstMatch = head matchingOrders
        (matchedQty, remainingIncoming, remainingMatch) = 
            if quantity firstMatch >= quantity incomingOrder
            then (quantity incomingOrder, incomingOrder { quantity = 0 }, 
                  firstMatch { quantity = quantity firstMatch - quantity incomingOrder })
            else (quantity firstMatch, incomingOrder { quantity = quantity incomingOrder - quantity firstMatch },
                  firstMatch { quantity = 0 })
        
        trade = Trade {
            tradeId = nextOrderId engine,
            buyOrderId = if side incomingOrder == Buy then orderId incomingOrder else orderId firstMatch,
            sellOrderId = if side incomingOrder == Sell then orderId incomingOrder else orderId firstMatch,
            tradeSymbol = symbol incomingOrder,
            tradeQuantity = matchedQty,
            tradePrice = fromJust (price firstMatch)  -- Use the resting order's price
        }
        
        updateBook book = book {
            asks = if side firstMatch == Sell then replaceOrder (asks book) remainingMatch else asks book,
            bids = if side firstMatch == Buy then replaceOrder (bids book) remainingMatch else bids book
        }
        
        -- Update the engine state
        engineAfterTrade = engine {
            nextOrderId = nextOrderId engine + 1,
            memberBalances = updateBalances (memberBalances engine) trade
        }
        
        -- Remove or update the matched order
        updatedBook = updateOrderInBook engineAfterTrade (symbol incomingOrder) remainingMatch
        engineWithUpdatedBook = updatedBook {
            orderBooks = Map.adjust updateBook (symbol incomingOrder) (orderBooks updatedBook)
        }
        
        -- Continue matching with remaining quantity
        remainingMatching = tail matchingOrders
    in if quantity remainingIncoming > 0
        then matchOrder engineWithUpdatedBook remainingIncoming remainingMatching
        else (engineWithUpdatedBook, [trade])

-- | Helper to replace or remove an order from a list
replaceOrder :: [Order] -> Order -> [Order]
replaceOrder [] _ = []
replaceOrder (x:xs) newOrder
    | orderId x == orderId newOrder = if quantity newOrder > 0 then newOrder : xs else xs
    | otherwise = x : replaceOrder xs newOrder

-- | Update balances after a trade
updateBalances :: Map.Map String Int -> Trade -> Map.Map String Int
updateBalances balances trade = 
    let buyMember = getMemberId (buyOrderId trade) balances
        sellMember = getMemberId (sellOrderId trade) balances
        totalCost = tradeQuantity trade * tradePrice trade
        updatedBalances = Map.adjust (subtract totalCost) buyMember balances
    in Map.adjust (+ totalCost) sellMember updatedBalances

-- | Get member ID from order ID (simplified - in reality we'd track this)
getMemberId :: Int -> Map.Map String Int -> String
getMemberId _ _ = "unknown"

-- | Add an order to the order book
addToBook :: MatchingEngine -> Order -> (MatchingEngine, [Trade])
addToBook engine order = 
    let symbol' = symbol order
        currentBook = Map.findWithDefault emptyOrderBook symbol' (orderBooks engine)
        newBook = case side order of
            Buy -> currentBook { bids = insertBy (comparing price) order (bids currentBook) }
            Sell -> currentBook { asks = insertBy (comparing price) order (asks currentBook) }
        newEngine = engine { 
            orderBooks = Map.insert symbol' newBook (orderBooks engine) 
        }
    in (newEngine, [])

-- | Get bids for a symbol
getBids :: MatchingEngine -> String -> [Order]
getBids engine symbol' = 
    case Map.lookup symbol' (orderBooks engine) of
        Just book -> bids book
        Nothing -> []

-- | Get asks for a symbol
getAsks :: MatchingEngine -> String -> [Order]
getAsks engine symbol' = 
    case Map.lookup symbol' (orderBooks engine) of
        Just book -> asks book
        Nothing -> []

-- | Update an order in the book
updateOrderInBook :: MatchingEngine -> String -> Order -> MatchingEngine
updateOrderInBook engine symbol' order = 
    case Map.lookup symbol' (orderBooks engine) of
        Just book -> 
            let updatedBids = replaceOrder (bids book) order
                updatedAsks = replaceOrder (asks book) order
            in engine { 
                orderBooks = Map.insert symbol' (book { bids = updatedBids, asks = updatedAsks }) (orderBooks engine) 
            }
        Nothing -> engine

-- | Trade result
data Trade = Trade {
    tradeId :: Int,
    buyOrderId :: Int,
    sellOrderId :: Int,
    tradeSymbol :: String,
    tradeQuantity :: Int,
    tradePrice :: Int
} deriving (Show, Eq)

-- | Get the current order book for a symbol
getOrderBook :: MatchingEngine -> String -> OrderBook
getOrderBook engine symbol' = 
    Map.findWithDefault emptyOrderBook symbol' (orderBooks engine)

-- | Get the best bid price for a symbol
bestBid :: MatchingEngine -> String -> Maybe Int
bestBid engine symbol' = 
    case bids (getOrderBook engine symbol') of
        [] -> Nothing
        (x:_) -> price x

-- | Get the best ask price for a symbol
bestAsk :: MatchingEngine -> String -> Maybe Int
bestAsk engine symbol' = 
    case asks (getOrderBook engine symbol') of
        [] -> Nothing
        (x:_) -> price x

-- | Initialize a member with a balance
initializeMember :: MatchingEngine -> String -> Int -> MatchingEngine
initializeMember engine memberId' balance = 
    engine { memberBalances = Map.insert memberId' balance (memberBalances engine) }

-- | Get member balance
getBalance :: MatchingEngine -> String -> Int
getBalance engine memberId' = 
    Map.findWithDefault 0 memberId' (memberBalances engine)
