class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.73.2/autolith-v0.73.2-arm64-darwin.tar.gz"
      sha256 "24ed859c1ace63eeb1ced5b99fd8c196c8a667b3f82b0cb35ec17d6ed9caf4af"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.73.2/autolith-v0.73.2-x86_64-darwin.tar.gz"
      sha256 "9601082cdcebaf919439fb4e64dd356142832b40393ec018cd4340e109cd931e"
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
