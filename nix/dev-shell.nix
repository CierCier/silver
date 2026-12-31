{ pkgs, silver }:
pkgs.mkShell {
  inputsFrom = [ silver ];
  packages = with pkgs; [
    cargo
    rustc
    rustfmt
    clippy
    rust-analyzer
    gdb
    openssl
    nodejs
    go
    llvmPackages_22.lld
    patchelf
    # Runs aarch64 test binaries on x86_64 hosts (run_tests.py --target).
    qemu-user
  ];

  LLVM_SYS_221_PREFIX = "${pkgs.llvmPackages_22.llvm.dev}";
  LIBCLANG_PATH = "${pkgs.llvmPackages_22.libclang.lib}/lib";
  OPENSSL_LIB_DIR = "${pkgs.lib.getLib pkgs.openssl}/lib";
  OPENSSL_DIR = "${pkgs.openssl.dev}";
  RUSTFLAGS = silver.passthru.rustflags;

  # FHS sessions (appimage-run, buildFHSEnv) export -L/usr/lib here, which links
  # the host's glibc into binaries that load this shell's older one.
  NIX_CFLAGS_LINK = "";
  # kache leaves that variable out of its key by default, so it would still serve
  # binaries that another shell linked with those flags.
  KACHE_KEY_ENV_VARS = "NIX_CFLAGS_LINK";

  # The checkout itself: a path in the store would hold a copy, if any, and
  # without a sysroot the tools find a Silver installed on the machine.
  shellHook = ''
    root=$(git rev-parse --show-toplevel 2>/dev/null) && export SILVER_SYSROOT="$root"
    unset root
  '';
}
