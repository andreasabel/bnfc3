module BNFC.Backend.Rust.Utilities.StdLib where

import Data.Text
import Prelude ((<>))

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

boxNew :: Text
boxNew = "::std::boxed::Box::new"

posType :: Text
posType = "::std::ops::Range<usize>"

strAndPos :: Text
strAndPos = "(" <> strType <> ", " <> posType <> ")"
