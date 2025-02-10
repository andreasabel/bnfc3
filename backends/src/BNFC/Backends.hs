-- | All backends, as constructors of @Backends@, and all backend instances
-- for those constructors.
--
-- To use: Enable DataKinds, and use the constructors as backends, such as
-- @'Haskell@ for the Haskell backend.
--
-- To develop a new backend: Add a new constructor to the (internal) @Backend@
-- type, make an @instance Backend 'Constructor@ for the constructor, and
-- import that instance here. Recompiling the front-end with this new
-- @bnfc3-backends@ library and the backend will be available!
module BNFC.Backends (module BNFC.Backends.Internal) where

import BNFC.Backend.Agda ()
import BNFC.Backend.C ()
import BNFC.Backend.CPP ()
import BNFC.Backend.Check ()
import BNFC.Backend.Haskell ()
import BNFC.Backend.Java ()
import BNFC.Backend.Latex ()
import BNFC.Backend.OCaml ()
import BNFC.Backend.Rust ()
import BNFC.Backend.Txt2Tags ()
import BNFC.Backends.Internal
