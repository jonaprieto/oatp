class Oatp < Formula
  desc "Orchestrate automated theorem provers from Lean 4 and the CLI"
  homepage "https://github.com/jonaprieto/oatp"
  license "Apache-2.0"

  on_macos do
    if Hardware::CPU.arm?
      url "https://github.com/jonaprieto/oatp/releases/download/v0.7.15/oatp-0.7.15-macos-arm64.tar.gz"
      sha256 "93e006742c3916ebd3dfecfc07b225c3b1ac0f3d70f8eb4a72f34776c76ea1e0"
    else
      url "https://github.com/jonaprieto/oatp/releases/download/v0.7.15/oatp-0.7.15-macos-x86_64.tar.gz"
      sha256 "0b0e31d78b3ece3a79b7749b96fd7bd89600fec34562ac37e6c5de1210315016"
    end
  end

  on_linux do
    if Hardware::CPU.intel?
      url "https://github.com/jonaprieto/oatp/releases/download/v0.7.15/oatp-0.7.15-linux-x86_64.tar.gz"
      sha256 "5dbc0e76693c6d2468c0db7d9b681be9637c3577e2d852b9c69341f0622ac436"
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
