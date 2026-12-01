function rand --description 'Some ways to create a decent random string'
    openssl rand -hex 20

    # ruby -rsecurerandom -e 'puts SecureRandom.hex(20)'

    # A random binary byte array encoded in base64
    # openssl rand -base64 32
end
