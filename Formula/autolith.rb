class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.77.0/autolith-v0.77.0-arm64-darwin.tar.gz"
      sha256 "8a10cb54ccc3bb8bdbc20838a9d33c165b4a4c7eb3af19b1170956d3f03dcf94"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.77.0/autolith-v0.77.0-x86_64-darwin.tar.gz"
      sha256 "c347d13816970cbf99da7caeced703947bf6b09cc21ae6b9fbae6e4b2f9fcd28"
    end
  end

  def install
    payload = Pathname(Dir["autolith-*"].first || ".")
    (libexec/"payload").install Dir["#{payload}/*"]
    bin.install_symlink libexec/"payload/bin/autolith"
    bin.install_symlink libexec/"payload/bin/autolithd"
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
