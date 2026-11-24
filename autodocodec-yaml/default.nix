{ mkDerivation, autodocodec, base, bytestring, containers, lib
, libyaml, path, path-io, safe-coloured-text, scientific, text
, vector, yaml
}:
mkDerivation {
  pname = "autodocodec-yaml";
  version = "0.4.0.3";
  src = ./.;
  libraryHaskellDepends = [
    autodocodec base bytestring containers libyaml path path-io
    safe-coloured-text scientific text vector yaml
  ];
  homepage = "https://github.com/NorfairKing/autodocodec#readme";
  description = "Autodocodec interpreters for yaml";
  license = lib.licenses.mit;
}
