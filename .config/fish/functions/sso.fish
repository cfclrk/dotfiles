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
