module BNFC.Backend.Rust.Utilities.StdLib where

import BNFC.Utils.Text
import Data.Text
import Prelude ((.), (<>))

strType :: Text
strType = "::std::string::String"

vecType :: Text
vecType = "::std::vec::Vec"

toVecType :: Text -> Text
toVecType = append vecType . encircle "<" ">"

vecNil :: Text
vecNil = "::std::vec::Vec::new"

vecCons :: Text
vecCons = "(|x, mut y| {::std::vec::Vec::insert(&mut y, 0, x); y})"

vecSnoc :: Text
vecSnoc = "(|x, mut y| {::std::vec::Vec::push(&mut y, x); y})"

vecPush :: Text
vecPush = "::std::vec::Vec::push"

vecSg :: Text
vecSg = "(|x| ::std::vec![x])"

boxNew :: Text
boxNew = "::std::boxed::Box::new"

boxType :: Text
boxType = "::std::boxed::Box"

toBoxType :: Text -> Text
toBoxType = append boxType . encircle "<" ">"

posType :: Text
posType = "::std::ops::Range<usize>"

strAndPos :: Text
strAndPos = "(" <> strType <> ", " <> posType <> ")"
