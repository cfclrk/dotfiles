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
        echo "$bucket is empty."
        set_color normal
    end
end
