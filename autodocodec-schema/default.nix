{ mkDerivation, aeson, autodocodec, base, containers
, insert-ordered-containers, lib, mtl, network-uri, scientific
, text, validity, validity-aeson, validity-containers
, validity-text
}:
mkDerivation {
  pname = "autodocodec-schema";
  version = "0.2.0.2";
  src = ./.;
  libraryHaskellDepends = [
    aeson autodocodec base containers insert-ordered-containers mtl
    network-uri scientific text validity validity-aeson
    validity-containers validity-text
  ];
  homepage = "https://github.com/NorfairKing/autodocodec#readme";
  description = "Autodocodec interpreters for JSON Schema";
  license = lib.licenses.mit;
}
