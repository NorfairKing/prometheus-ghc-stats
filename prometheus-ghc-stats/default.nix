{ mkDerivation, base, containers, lib, prometheus }:
mkDerivation {
  pname = "prometheus-ghc-stats";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [ base containers prometheus ];
  homepage = "https://github.com/NorfairKing/prometheus-ghc-stats#readme";
  license = lib.licenses.mit;
}
