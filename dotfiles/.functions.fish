function s-line
    test -z "$argv[1]"; and echo "Error [s-line]: arg1 must be a string"; and return 1
    set line $argv[1]
    set item (string split -m 1 '=' $line)
    eval set -gx $item[1] $item[2]
end

function s --description "Export environment variables from a file"
    test -z "$argv[1]"; and echo "Error: arg1 must be a file path"; and return 1
    set envFile $argv[1]
    for line in (cat $envFile)
        if test -n $line
            # Another option is to just do "export $line", but that doesn't
            # expand ~, and probably some other things.
            s-line "$line"
        end
    end
end

function grep --description 'Override grep'
    command egrep --color=auto $argv
end

function rand --description 'Some ways to create a decent random string'
    ruby -rsecurerandom -e 'puts SecureRandom.hex(20)'

    # A random binary byte array encoded in base64
    # openssl rand -base64 32
end

function myip --description "What is my ip address?"
    # curl ifconfig.co
    # curl icanhazip.com
    # for more info: http -b ifconfig.co/json
    curl https://checkip.amazonaws.com/
end

# Ruby
# -----------------------------------------------------------------------------

function ruby-uninstall-gems
    for gem in (gem list --no-versions)
        gem uninstall $gem -aIx
    end
end

# Golang
# -----------------------------------------------------------------------------

function godocwkspc --description 'Serve godoc http for the current Go workspace'
    for p in (string split : (go env GOPATH))
        if string match --regex $p* (pwd)
            echo "Current Go workspace is: $p"
            echo "Visit: http://localhost:8000/pkg/"
            godoc -http=localhost:8000 -goroot $p
        end
    end
end

# Python
# -----------------------------------------------------------------------------

function newenv --description "Destroy and re-create a venv"
    deactivate && rm -rf .venv && python -m venv .venv && source .venv/bin/activate.fish && pip install -U pip setuptools
end

# AWS
# -----------------------------------------------------------------------------

function clear_aws
    set -e AWS_ACCESS_KEY_ID
    set -e AWS_SECRET_ACCESS_KEY
    set -e AWS_SESSION_TOKEN
    set -e AWS_DEFAULT_REGION
    set -e AWS_DEFAULT_PROFILE
    set -e AWS_PROFILE
end

function clear-s3-bucket --description "Clear one S3 bucket"
    set bucket $argv[1]
    test -z "$argv[1]"; and echo "Error: arg1 must be a string"; and return 1

    echo "Checking bucket $bucket"
    set objects (aws s3api list-objects-v2 --bucket $bucket --delimiter /)
    if count $objects >/dev/null
        set_color red
        echo "$bucket has objects. Deleting..."
        set_color normal
        aws s3api delete-bucket-policy --bucket $bucket
        aws s3 rm --recursive --only-show-errors s3://$bucket
    else
        set_color green
        echo "$bucket is empty." set_color normal
    end
end

function sso --description "Set credentials for an AWS account using AWS SSO"
    test -z "$argv[1]"; and echo "arg1 must be an AWS account num"; and return
    set accountId $argv[1]
    set tokenFile ~/.aws/sso/cache/b9d131856200283be9603e59dc49f1dc50aa7c62.json

    # TODO: Check for token expiration; if expired, run "aws sso login"
    set token (cat $tokenFile | jq -r '.accessToken')

    set roles (aws --region us-east-1 sso list-account-roles \
        --account-id $accountId \
        --access-token $token \
        | jq -r '.roleList[].roleName')

    # TODO: prompt to select role
    set role $roles[1]

    set creds (aws --region us-east-1 sso get-role-credentials \
        --role-name $role \
        --account-id $accountId \
        --access-token $token)

    set -l accessKey (echo $creds | jq -r '.roleCredentials.accessKeyId')
    set -l secretKey (echo $creds | jq -r '.roleCredentials.secretAccessKey')
    set -l sessionToken (echo $creds | jq -r '.roleCredentials.sessionToken')

    source (echo "\
set -gx AWS_ACCESS_KEY_ID \"$accessKey\"
set -gx AWS_SECRET_ACCESS_KEY \"$secretKey\"
set -gx AWS_SESSION_TOKEN \"$sessionToken\"\
" | psub)
end

# Kubernetes
# -----------------------------------------------------------------------------

alias k kubectl
alias kn "kubectl config set-context (kubectl config current-context) --namespace"
