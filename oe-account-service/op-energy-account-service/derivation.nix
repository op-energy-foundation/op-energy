{ mkDerivation, lib, base
, containers
, http-types
, hspec, text
, servant, servant-server, servant-client, servant-jsonrpc, servant-jsonrpc-client, servant-swagger, swagger2
, websockets, servant-websockets
, aeson, aeson-pretty
, bytestring
, lens
, warp
, scientific
, persistent, persistent-template, persistent-postgresql, monad-logger
, persistent-pagination
, resource-pool
, cryptohash-sha256, base16-bytestring
, bcrypt
, random
, vector
, async
, exceptions
, op-energy-api
, op-energy-account-api
, stm, stm-chans
, transformers
, prometheus-client
, prometheus-metrics-ghc
, prometheus-proc
, wai-middleware-prometheus
, clientsession
, GIT_COMMIT_HASH
, ...
}:
mkDerivation {
  pname = "op-energy-account-service";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  libraryHaskellDepends = [
    base
    op-energy-api
    op-energy-account-api
    servant servant-server servant-client servant-jsonrpc servant-jsonrpc-client servant-swagger swagger2
    websockets servant-websockets
    containers
    http-types
    aeson aeson-pretty
    text bytestring
    lens
    scientific
    persistent persistent-template persistent-postgresql monad-logger
    persistent-pagination
    resource-pool
    cryptohash-sha256 base16-bytestring
    bcrypt
    random
    vector
    exceptions
    stm stm-chans
    transformers
    warp
    monad-logger
    prometheus-client
    prometheus-metrics-ghc
    prometheus-proc
    wai-middleware-prometheus
    clientsession
  ];
  preBuild = ''
    sed -i 's/GIT_COMMIT_HASH/${GIT_COMMIT_HASH}/' src/OpEnergy/Account/Server/GitCommitHash.hs
  '';
  executableHaskellDepends = [ base warp async ];
  enableLibraryProfiling = false;
  enableExecutableProfiling = false;
  enableSharedExecutables = false;
  enableSharedLibraries = false;
  enableLibraryForGhci = false;
  enableSeparateBinOutput = false;
  testHaskellDepends = [
    base aeson containers hspec persistent text transformers
  ];
  doBenchmark = false;
  doHaddock = false; # we are not using it without sources, so not useful for now, but consumes CI ram during build
  doCheck = true; # the wallet's arithmetic and its rate limit are tested
  license = lib.licenses.bsd3;
}
