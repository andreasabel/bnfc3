module BNFC.Backend.Rust.Utilities.StdLib where

import BNFC.Utils.Text
import Data.Text
import Prelude ((.))

strType :: Text
strType = "::std::string::String"

vecType :: Text
vecType = "::std::vec::Vec"

toVecType :: Text -> Text
toVecType = append vecType . encircle "<" ">"

vecNil :: Text
vecNil = "::std::vec::Vec::new"

vecCons :: Text
vecCons = "(|e, mut vec| {::std::vec::Vec::insert(&mut vec, 0, e); vec})"

vecSnoc :: Text
vecSnoc = "(|e, mut vec| {::std::vec::Vec::push(&mut vec, e); vec})"

vecPush :: Text
vecPush = "::std::vec::Vec::push"

vecSg :: Text
vecSg = "(|e| ::std::vec![e])"

vecMacro :: [Text] -> Text
vecMacro = encircle "::std::vec![" "]" . intercalate ", "

boxNew :: Text
boxNew = "::std::boxed::Box::new"

boxType :: Text
boxType = "::std::boxed::Box"

toBoxType :: Text -> Text
toBoxType = append boxType . encircle "<" ">"

posType :: Text
posType = "::std::ops::Range<usize>"

strAndPos :: Text
strAndPos = concat ["(", strType, ", ", posType, ")"]
