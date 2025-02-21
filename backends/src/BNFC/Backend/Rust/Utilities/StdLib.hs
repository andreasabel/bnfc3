module BNFC.Backend.Rust.Utilities.StdLib where

import Data.Text

strType :: Text
strType = "::std::string::String"

vecType :: Text
vecType = "::std::vec::Vec"

vecNil :: Text
vecNil = "::std::vec::Vec::new"

vecPush :: Text
vecPush = "::std::vec::Vec::push"

vecSg :: Text
vecSg = "(|x| ::std::vec![x])"

posType :: Text
posType = "::std::ops::Range<usize>"
