{ mkDerivation, aeson, base, bytestring, containers, dlist, doctest
, hashable, integer-logarithms, lib, mtl, scientific
, template-haskell, text, time, unordered-containers, uuid-types
, validity, validity-scientific, vector
}:
mkDerivation {
  pname = "autodocodec";
  version = "0.7.0.0";
  src = ./.;
  libraryHaskellDepends = [
    aeson base bytestring containers dlist hashable integer-logarithms
    mtl scientific template-haskell text time unordered-containers
    uuid-types validity validity-scientific vector
  ];
  testHaskellDepends = [ base doctest ];
  homepage = "https://github.com/NorfairKing/autodocodec#readme";
  description = "Self-documenting encoder and decoder";
  license = lib.licenses.mit;
}
