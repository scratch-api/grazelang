{
  rustPlatform,
  pkg-config,
  openssl,
  zstd,
}: {
  grazelang = rustPlatform.buildRustPackage {
    pname = "grazelang";
    version = "0.1.0";
    src = ./.;
    cargoLock.lockFile = ./Cargo.lock;
    strictDeps = true;
    nativeBuildInputs = [pkg-config];
    buildInputs = [openssl zstd];
    meta.mainProgram = "graze";
  };
}
