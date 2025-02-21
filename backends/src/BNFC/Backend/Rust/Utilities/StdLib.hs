module BNFC.Backend.Rust.Utilities.StdLib where

import Data.Text

strTy :: Text
strTy = "::std::string::String"

vecTy :: Text
vecTy = "::std::vec::Vec"

vecNil :: Text
vecNil = "::std::vec::Vec::new"

vecPush :: Text
vecPush = "::std::vec::Vec::push"

vecSg :: Text
vecSg = "(|x| ::std::vec![x])"

posTy :: Text
posTy = "::std::ops::Range<usize>"
