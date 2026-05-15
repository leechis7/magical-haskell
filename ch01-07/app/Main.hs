module Main where

import Data.Bifoldable (biList, bifoldl1)
import Data.List
import System.IO

data CardValue = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace deriving (Eq, Enum)

data CardSuite = Clubs | Spades | Diamonds | Hearts deriving (Eq, Enum)

data Card = Card CardValue CardSuite deriving (Eq)

type Deck = [Card]

instance Show CardValue where
  show c = ["2", "3", "4", "5", "6", "7", "8", "9", "10", "J", "Q", "K", "A"] !! fromEnum c

instance Show CardSuite where
  show Spades = "♠"
  show Hearts = "♥"
  show Diamonds = "♦"
  show Clubs = "♣"

instance Show Card where
  show (Card a b) = show a ++ show b

fullDeck :: Deck
fullDeck = [Card x y | y <- [Clubs .. Hearts], x <- [Two .. Ace]]

smallDeck = [Card Ace Spades, Card Two Clubs, Card Jack Hearts]

main = print smallDeck >> putStrLn "Press Enter to deal the full deck" >> getLine >> mapM_ print fullDeck
