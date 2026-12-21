{
  pkgs ? import <nixpkgs> { },
}:
with pkgs;
mkShell {
  nativeBuildInputs = [
    pkg-config
    autoreconfHook
    python3
    qt5.qttools.dev
  ];

  buildInputs = [
    openssl
    db5
    util-linux
    boost
    zlib
    libevent
    miniupnpc
    qt5.qtbase
    qrencode
  ];

  QT_PLUGIN_PATH = lib.makeSearchPath qt5.qtbase.qtPluginPrefix [
    qt5.qtbase.bin
    qt5.qtwayland.bin
  ];

  LRELEASE = "${qt5.qttools.dev}/bin/lrelease";
  LUPDATE = "${qt5.qttools.dev}/bin/lupdate";
}
