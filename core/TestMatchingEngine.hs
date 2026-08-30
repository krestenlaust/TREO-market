-- | Simple test cases for the MatchingEngine

module Main where

import MatchingEngine

-- | Test the basic matching engine functionality
main :: IO ()
main = do
    putStrLn "=== Treo Market Matching Engine Test ==="
    
    -- Initialize the engine
    let engine0 = newEngine
    
    -- Initialize some members with 𝓕'$ balances
    let engine1 = initializeMember engine0 "alice" 1000
    let engine2 = initializeMember engine1 "bob" 1000
    let engine3 = initializeMember engine2 "charlie" 500
    
    putStrLn "\nInitial balances:"
    putStrLn $ "Alice: " ++ show (getBalance engine3 "alice") ++ " 𝓕'$"
    putStrLn $ "Bob: " ++ show (getBalance engine3 "bob") ++ " 𝓕'$"
    putStrLn $ "Charlie: " ++ show (getBalance engine3 "charlie") ++ " 𝓕'$"
    
    -- Alice places a limit buy order for "TREOEN" committee shares at 10 𝓕'$ each
    let order1 = newLimitOrder Buy "TREOEN" 5 10 "alice"
    let (engine4, trades1) = addOrder engine3 order1
    putStrLn "\nAlice places buy order for 5 TREOEN @ 10 𝓕'$"
    putStrLn $ "Trades: " ++ show trades1
    
    -- Bob places a limit sell order for "TREOEN" at 12 𝓕'$ each
    let order2 = newLimitOrder Sell "TREOEN" 3 12 "bob"
    let (engine5, trades2) = addOrder engine4 order2
    putStrLn "\nBob places sell order for 3 TREOEN @ 12 𝓕'$"
    putStrLn $ "Trades: " ++ show trades2
    
    -- Charlie places a limit sell order for "TREOEN" at 8 𝓕'$ each (should match with Alice)
    let order3 = newLimitOrder Sell "TREOEN" 2 8 "charlie"
    let (engine6, trades3) = addOrder engine5 order3
    putStrLn "\nCharlie places sell order for 2 TREOEN @ 8 𝓕'$"
    putStrLn $ "Trades: " ++ show trades3
    
    -- Check the order book state
    let treoenBook = getOrderBook engine6 "TREOEN"
    putStrLn "\nTREOEN Order Book:"
    putStrLn $ "Bids: " ++ show (bids treoenBook)
    putStrLn $ "Asks: " ++ show (asks treoenBook)
    
    -- Bob places a market buy order for 1 TREOEN (should match with remaining sell orders)
    let order4 = newMarketOrder Buy "TREOEN" 1 "bob"
    let (engine7, trades4) = addOrder engine6 order4
    putStrLn "\nBob places market buy order for 1 TREOEN"
    putStrLn $ "Trades: " ++ show trades4
    
    -- Check final order book
    let finalBook = getOrderBook engine7 "TREOEN"
    putStrLn "\nFinal TREOEN Order Book:"
    putStrLn $ "Bids: " ++ show (bids finalBook)
    putStrLn $ "Asks: " ++ show (asks finalBook)
    
    -- Test with goods (beverages)
    let order5 = newLimitOrder Buy "Cola" 10 5 "alice"
    let (engine8, _) = addOrder engine7 order5
    putStrLn "\nAlice places buy order for 10 Cola @ 5 𝓕'$"
    
    let order6 = newLimitOrder Sell "Cola" 5 4 "bob"
    let (engine9, trades6) = addOrder engine8 order6
    putStrLn "Bob places sell order for 5 Cola @ 4 𝓕'$"
    putStrLn $ "Trades: " ++ show trades6
    
    -- Check Cola order book
    let colaBook = getOrderBook engine9 "Cola"
    putStrLn "\nCola Order Book:"
    putStrLn $ "Bids: " ++ show (bids colaBook)
    putStrLn $ "Asks: " ++ show (asks colaBook)
    
    -- Test best bid/ask
    putStrLn "\nBest prices:"
    putStrLn $ "TREOEN - Best Bid: " ++ show (bestBid engine9 "TREOEN") ++ ", Best Ask: " ++ show (bestAsk engine9 "TREOEN")
    putStrLn $ "Cola - Best Bid: " ++ show (bestBid engine9 "Cola") ++ ", Best Ask: " ++ show (bestAsk engine9 "Cola")
    
    putStrLn "\n=== Test Complete ==="
