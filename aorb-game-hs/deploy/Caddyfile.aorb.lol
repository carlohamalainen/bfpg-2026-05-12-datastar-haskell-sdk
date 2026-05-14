aorb.lol {
    log {
        output stderr
        format json
    }

    reverse_proxy localhost:12500
}
