class Oatp < Formula
  desc "Orchestrate automated theorem provers from Lean 4 and the CLI"
  homepage "https://github.com/jonaprieto/oatp"
  license "Apache-2.0"

  on_macos do
    if Hardware::CPU.arm?
      url "https://github.com/jonaprieto/oatp/releases/download/v0.7.16/oatp-0.7.16-macos-arm64.tar.gz"
      sha256 "19427994fb3f5d78c0a47af6fa18dca57a0b6a0fc68bdd7590b095283480a3a4"
    else
      url "https://github.com/jonaprieto/oatp/releases/download/v0.7.16/oatp-0.7.16-macos-x86_64.tar.gz"
      sha256 "2f05786134dc66cd471ff28501a5ecfeb6953a8e0f3abbd23a30b6723c3a1ad7"
    end
  end

  on_linux do
    if Hardware::CPU.intel?
      url "https://github.com/jonaprieto/oatp/releases/download/v0.7.16/oatp-0.7.16-linux-x86_64.tar.gz"
      sha256 "2230101bb26f533af377fa2b85a804664f08131d9d37110f3075eab72ba72903"
    else
      odie "oatp currently publishes Linux x86_64 binaries only"
    end
  end

  def install
    bin.install "oatp"
  end

  test do
    assert_match "oatp version #{version}", shell_output("#{bin}/oatp --version")
  end
end
