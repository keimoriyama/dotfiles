# LaTeX 原稿で引用している文献が実在するかを調べる linter。
{pkgs}:
pkgs.rustPlatform.buildRustPackage {
  pname = "bibcheck";
  version = "0.1.0";
  src = pkgs.lib.cleanSource ./.;

  cargoLock.lockFile = ./Cargo.lock;

  nativeBuildInputs = [pkgs.makeWrapper];

  # PDF を直接指す URL のタイトルを読むのに pdftotext を使う。
  postInstall = ''
    wrapProgram $out/bin/bibcheck \
      --prefix PATH : ${pkgs.lib.makeBinPath [pkgs.poppler-utils]}
  '';

  meta = with pkgs.lib; {
    description = "Linter that checks whether papers cited in LaTeX sources actually exist";
    license = licenses.mit;
    mainProgram = "bibcheck";
    platforms = platforms.unix;
  };
}
