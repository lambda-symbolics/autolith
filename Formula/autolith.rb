class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.74.1/autolith-v0.74.1-arm64-darwin.tar.gz"
      sha256 "3609014e67b47a83951229d45ad5ac7f18a3167770c15391b857490ce1864da5"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.74.1/autolith-v0.74.1-x86_64-darwin.tar.gz"
      sha256 "e476b63781c85bfcc1727a6e9fa8b635be72beefb8abe2d125b954c4afd78576"
    end
  end

  def install
    payload = Pathname(Dir["autolith-*"].first || ".")
    (libexec/"payload").install Dir["#{payload}/*"]
    bin.install_symlink libexec/"payload/bin/autolith"
  end

  def caveats
    <<~EOS
      Autolith keeps conversations, images, and settings in
      ~/.local/share/autolith by default. Use `brew upgrade autolith`
      to update this installation.
    EOS
  end

  test do
    assert_match "version=#{version}\n", shell_output("#{bin}/autolith --autolith-release-probe")
  end
end
