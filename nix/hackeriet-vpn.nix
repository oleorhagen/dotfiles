{
  config,
  pkgs,
  fetchFromGitHub,
  ...
}:

{
  networking.wg-quick.interfaces.wg0 = {
    configFile = "/home/oleorhagen/private/hackeriet/blade.hackeriet.no/wg0.conf";
    # Optional: automatically start on boot
    autostart = true;
  };
}

# {
#   networking.wg-quick.interfaces = {
#     wg0 = {
#       address = [
#         "fd31:bf08:57cb::9/128"
#         "192.168.26.9/32"
#       ];
#       # use dnscrypt, or proxy dns as described above
#       dns = [ "127.0.0.1" ];
#       privateKeyFile = config.age.secrets.wg-key-laptop.path;
#       peers = [
#         {
#           # bt wg conf
#           publicKey = "ejmbag/fcc9OLp8K62zfV0NCbp056DnA0qpNixLXwCo=";
#           allowedIPs = [
#             "fd31:bf08:57cb::8/128"
#             "192.168.26.8/32"
#           ];
#           endpoint = "192.168.1.56:51820";
#         }
#       ];
#     };
#   };
# }
