# do not import this module, unless you want a visitor on your machine
{
  config,
  lib,
  mlib,
  ...
}:
let
  cfg = config.meow.ssh;

  inherit (mlib) mkOpt mkEnOpt;
  inherit (lib.types) bool;
in
{
  options = {
    meow.ssh = {
      key = mkOpt bool true { description = "Insert *my* ssh key in authorizedKeys."; };
      rootKey = mkEnOpt "Also give root the key.";
    };
  };
  config = {
    services.openssh = {
      enable = true;
      settings = {
        PermitRootLogin = "prohibit-password";
        PasswordAuthentication = false;
        # pam would still take passwords through this
        KbdInteractiveAuthentication = false;
      };
    };

    users.users =
      let
        ed25519 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBKwHM/9spQfyeNIl/p8N8XBuoKj8UrhuhhlbEwkrgjZ thunder@disroot.org";
        mldsa44 = "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAHU8IAIpAf4hsVhS1eR0+je7KOKTdZAb8sEGOxCHyKS863mgr4K6N+yBJvqHRs0e5im33uHI00u31bwSTMphSQV/P00RTBHjXTxZdbCBjsve3Q+9NqpmlL9WkKTKnoarxqvbNsjps4WeoP3uvaPjRU4N9Mro8CTlrYS5NewzTLp/INnNtVmeBP7dtpVIxzLZAWsZ2FxaoHzJS5AutosdnrxAXK8pKTtVXec3Ra7xLnAddHfqKurGQByUXwCqs2S57YyPR9fZr8eqmjLVrW49jtqPldWUJi/oL5yMope1UDE/EfPk4lxAKWWTg5110HSJtgtmuKcInFXgdHESkKQ8rxT4NUKUwekEiAsxv2qion3/Ggc9xzL7ZwbjbKIAZdDShfC44ly8IdMMDg/OnVpqy6ZZlqt52yU2ElGf5gO0VPgDmh7unT2q/4lcWBtzuRYPZfVig8Qob8/tj10tJjJNhHmeuQ7SBFXY9tr90y773alZUOp367WmVbmYAlB0jFzuAw2yKcvqiPLIELKMweVvcusapL6eIJliGW4u07I/OWuFYZIvXHj55jmwD9qHVc3poLU7ltDXCVchwwpNXG/5X4nwQ+JtorsYZZ4U+e8fG80MaH1HCNd4kl3e83Z9RcB8CEtUmUweIRCUfzGAV4SVQKiOPOv0ZZ3IKryTcjiIN6prDzXateoOJSPuW+lpIM/w8VG112PGqKnBzUTJ/s+CBgTiHoO3bUoP5SBYulT0pzySAIxraxs0zj3qUhiDVouAcxwgfZBN5CVTpWKI7tDkLs8sAVrWWzGC8dyf5f/bOcwCPaO9suXU+2dCALnkeguD+H7gz5V9xvQ4usIAIYmejgdt/U6n9nIurV7cwYU6lZ8CeFbWZBQaEoFdpcB12bgOKW5STKboFWJY+AY9+9cZYqQakzNSBSPU7VQziasxHBXGiy1q5xnROgC+5khT3FwF6zJwCxImAXH0cm2G4f5YnFNz68v/R32wdhbOK6zKm9L22sHLZAFBk/vKC332KGS0cDOHqjb7AjerkNUnNEzP/+J3VtWs4pkfCjE5QfVtnRkTQIbTSWxpEOdjjyEqBZryvIfK3Lm7pGJPZERAUClE9XP1wGGZSvcJfOG4uMXSdlXX1qKJIvL4DNYwenE29SYLpm6KiTsPNNCcLTsohdRyg+7or5HQQji8xrnd65qBA0WcPYss+NKjpKokYGcl7Ffr6/SQYywwUb/pg5Pck4GkzxUQa+N0toEYegYYQdsSSJIJCwB1S5qIaOxWxtkfWZqhNTfogzXCQGRziEnkU2FzyUheyjV0ujzONu4rSTRoOZKzlKFoXe2nujHXLODWA/UUp8uYYqeEOSBnge+4jq9UIpvaS4VWxZKP/qyJyZpNEh4zHz8pe6cUcZbv+zvP2F/l7uBRmUcD4ZPvrY2cwm/rdmDlQMcHk+Li3LfOFbfpbxttQq9oJiV1aexQX4PHU+JNu1uksUHQFMN84ZjW4putN+6pRTEZzYjy3Ci7jxkhPoEM9nsgm8oqt8UXBbCBh4zv9FA7ncv5s/j3B1BIi0cFwTRWslH4EeeU2O8y2FkSn4jIo6OPyRgJAi9kJKyrLcbwAVM94PVZ4AwttfXiQOueEAy4lkwai4Zz+HUywswqUa0wWKQi9dGnpZSg58dIoVzRrhkLZeKvMvkwHmGiZMqYdyhtzV3syul0zF8cGrhqQTF2lTzMkmFkEsYd8vrEfweRfQSsIGtzh30Wu2QwDEKVjbi86P88U1U/cNFRLWPq79k3IogGJca1vgOvPXk1wfp4Q thunder@meowcloud.net";
        inherit (lib) mkIf mkMerge;
      in
      mkMerge [
        (mkIf cfg.rootKey {
          root.openssh.authorizedKeys.keys = [
            ed25519
            mldsa44
          ];
        })
        # 'mkIf cfg.key [key]' tries to create the user
        (mkIf cfg.key {
          "${config.meow.user}".openssh.authorizedKeys.keys = [
            ed25519
            mldsa44
          ];
        })
      ];
  };
}
