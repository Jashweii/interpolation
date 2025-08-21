{-# LANGUAGE BlockArguments #-}
module Main (main) where
import String ()
import Interpolation
import Test.Hspec (hspec, describe, it)
import Test.QuickCheck (property)

-- The literal
example_1_literal :: String
example_1_literal = "This is ${an} example"

-- The result of the literal for a given "an" (no context)
example_1_no_context :: a -> Interpolation '[Uninterpolated "This is ", a, Uninterpolated " example"]
example_1_no_context an = Uninterpolated `ICons` an `ICons` Uninterpolated `ICons` INull

-- The result of the literal for a given "an" (context)
example_1_context :: a -> Interpolation '[Uninterpolated "This is ", Arg a, Uninterpolated " example"]
example_1_context an = Uninterpolated `ICons` Arg an "an" `ICons` Uninterpolated `ICons` INull

-- What you would expect it to interpolate as (string)
example_1_string_expectation :: Show a => a -> String
example_1_string_expectation an = "This is " <> shows an " example"




-- The literal
example_2_literal :: String
example_2_literal = "This is ${an} more ${extensive} ${example}"

-- The result of the literal for a given "an" (no context)
example_2_no_context :: a -> b -> c -> Interpolation '[Uninterpolated "This is ", a, Uninterpolated " more ", b, Uninterpolated " ", c]
example_2_no_context an extensive example = Uninterpolated `ICons` 
    an `ICons` 
    Uninterpolated `ICons` 
    extensive `ICons` 
    Uninterpolated `ICons` 
    example `ICons` 
    INull

-- The result of the literal for a given "an" (context)
example_2_context :: a -> b -> c -> Interpolation '[Uninterpolated "This is ", Arg a, Uninterpolated " more ", Arg b, Uninterpolated " ", Arg c]
example_2_context an extensive example = Uninterpolated `ICons` 
    Arg an "an" `ICons` 
    Uninterpolated `ICons` 
    Arg extensive "extensive" `ICons` 
    Uninterpolated `ICons` 
    Arg  example "example" `ICons` 
    INull

-- What you would expect it to interpolate as (string)
example_2_string_expectation :: (Show a, Show b, Show c) => a -> b -> c -> String
example_2_string_expectation an extensive example = "This is " <> show an <> " more " <> show extensive <> " " <> show example




-- Type error example. No show instance, which interpolation needs.

data NoShow = NoShow

-- fails :: String
-- fails = interpolate uninterpolable

uninterpolable :: Interpolation   [Uninterpolated "This is ", NoShow, Uninterpolated " example"]
uninterpolable = example_1_no_context NoShow




-- Tests

main :: IO ()
main = hspec do
    describe "interpolate" do
        it "Double" do
            property \(x :: Double) -> 
                interpolate (example_1_no_context x) == example_1_string_expectation x
        it "Double (Context)" do
            property \(x :: Double) -> 
                interpolate (example_1_context x) == example_1_string_expectation x

        it "String" do
            property \(x :: String) -> 
                interpolate (example_1_no_context x) == example_1_string_expectation x
        it "String (Context)" do
            property \(x :: String) -> 
                interpolate (example_1_context x) == example_1_string_expectation x


        it "Double, String, Integer" do
            property \(x :: Double, y :: String, z :: Integer) ->
                interpolate (example_2_no_context x y z) == example_2_string_expectation x y z

        it "Double, String, Integer (Context)" do
            property \(x :: Double, y :: String, z :: Integer) ->
                interpolate (example_2_context x y z) == example_2_string_expectation x y z
    
    describe "debug-print" do
        it "Double" do
            property \(x :: Double) -> show (example_1_context x) == example_1_literal
        it "String" do
            property \(x :: String) -> show (example_1_context x) == example_1_literal


        it "Double, String, Integer" do
            property \(x :: Double, y :: String, z :: Integer) ->
                show (example_2_context x y z) == example_2_literal