# health

Health data from your phone. `M-x health:pair-phone` shows how to pair one, with a link to tap on the phone. `M-x health:show` lists each measurement there is data for.

A source plugin, such as `health-life-dashboard`, reads what a phone app sends. The phone posts to a server of its own, on `127.0.0.1:8737`, which takes data and returns none. Set `health/receiver:public-address` to the address the phone reaches it by, such as an HTTPS address of a proxy, or `health/receiver:address` to an address of this machine.
