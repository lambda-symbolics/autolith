class Autolith < Formula
  desc "Self-modifying Common Lisp agent"
  homepage "https://github.com/lambda-symbolics/autolith"
  license "ISC"

  depends_on :macos
  depends_on "openssl@4"

  on_macos do
    on_arm do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.73.0/autolith-v0.73.0-arm64-darwin.tar.gz"
      sha256 "f717302b6d76396347ccb83b08bddecde70391edf461493db380a93423224f41"
    end

    on_intel do
      url "https://github.com/lambda-symbolics/autolith/releases/download/v0.73.0/autolith-v0.73.0-x86_64-darwin.tar.gz"
      sha256 "2f994f85d4bc4cb0868323ff643191e7d41f4799355a06872bc19ff64d1f399b"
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
