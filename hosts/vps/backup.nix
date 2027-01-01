{ config, ... }:
let
  inherit (config.meow.impermanence) persist;
in
{
  config = {
    systemd.tmpfiles.rules = [ "d ${persist}/.snapshots 0700 root root -" ];

    # server2 pulls snapshots with this
    services.btrbk.sshAccess = [
      {
        key = "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVApUHRvcdjCm2yqE1dakM1IDCeNwcNCxcNejFy8ReZpTTg+8zDVwi6KzJxI6ffALKy0pEquGVSVtO6M0u1IG+uDOHfjAB29prdlyMuYuX3sthlnh1Bvnuqiz2PJt/RfCAAVuD/fgiVlkzPN/b8uYxCpxAhIaeNZDipD7T1R6OYLKqCjnNIEfD1X/KT3GMV9IwWSFELIkx5cKyxpwbQpwQwS17ipKFI6A6FQdIz1Qf7uDk8a7ixdPqLyDLFtEGo66RpHn+8UcHbBmuc1UXHU05PutHuelekGvUaWS65JbgK0LRuOhOQzWg9aYkOZ4rC4ErYV5CkO2CpUSIhLaXMAeUPIDyvknhlWtrCm/UIt5bOKVkp8xvupUiXqkbEt7tgj75sHmq8NN5+h4bXGp/mYNkpe4GLCxT/2VkMGNIc2YlZor/GpWp8Qc7LkDvrnE2T8yN88MUn4nNWgnaV0eEgl3uaBTmSm+Uoltw3BS7+BGoviRiiQsZVgUFNLcPoEgT35+iYPCVdYCzvDqClSKdBPIlBqyKkXyiciNJoSUWzlqXGNM349eiPX+lhYZhzP9hf8jcAQe2DdqVN82721l0TSV8WKsB3uCE9aQiVMLxdTHMq3Y/3+6OlNLm/Pt9c2iT0cd+uzzoWWh8KMyXfx/zSyRRu7y2+36amGArChw2f+gSqlY6/7jIVLjaT+TbdmNxLoY/GwZlP4aOu9QIODlRHCdE4C/fnafrUduu3SgCx2opUOM9wGqQT0Lu2+qmQxsxg5u2Roi7FwR3Eh7LCcK0jXjMANN0gJfW+jEeWbRrhuJ7qpbUvkg76rr9LZcYEoq/9l3pcwLooh8fTHhJwe83SM0nZcAu1wRpUmi1FpyB2nf7jhKBfjHc5ZwdNlTZnoTURPS2gSV0iO5iwinGv/zmiqGBpgddCFzmHyf8cf/MemXjZ6yMO13WGvN2S+srneuPQNQr4ZGPGOhIlpZybj+ueiOpWAC2yl7z+yQj6wLSuiFebrKhmnV17bH3FXgSal5Vi7NiviKLNvHKoIxNOk8Uu6YH4s2c5vaimIVgx3rjgeHdV5G5Ih4IDrYhD73Dn3gJDu26vuW4qOiWNgsYBMVMM3ZS18UMcPO3+J2+2Mfo8O4lw7lYdaEWWDZKjJjBDeXo9ms+v9otnMFSgQKw5+rAP1Swjv6tFfcMadp4KxDx7X4d8/Hs/NpswYl7MZ0CJSLAcsapGHIRtunfSSKzmR1z1+ekST9Z8aLcNz78sONUGOrZcKHkpLyq4tcZkbEXJ5j9CTGNwb9Rvj+88wqzAL0rhaAuIYTkRLG6dSBju76bxBTpbJkNRmjVe1Ip7YfRMeJrDTp9L9kD+sAiIIG+SbcOpJOANzJtfUPWaK68X50ne5fKOWq7GHJOooLFvRm/74ZhDXkKS3re9/jNCEhv+nMnoTQ6EvAqO7RP5q1syQr51FrGs/2hPwG1Fm83Y6Z2ISr7lrSWvg768AISlomQZ/guevGrp6vE233+50a7H5Jf76oGOVDroXbzQTCgQvj67Kd3kP2eBcRgPJoTBLjYE2IOrjOdV2+GQS0SffIThY7m/6XlKmanMtdepOUGdN2fqXviBJ06s8rB6nOQyLdEHxdc9KbT5cUsJ2ZqNk6Gdn0zyln1o6yISQtZLYN2y/rjbT7glrZq77gwRIgbw1AXF67EXe12x+FcQlzFe9jAYWxXFuwcv6Vzvz9lLT2YWXgRcsWbhpHYtYGbM1GcpOJeqUFAb9JtIviG3w9TuY6yDlmNgnr7WFI1wQ358w3riOJc9ukhzO0tq btrbk@server2";
        roles = [
          "info"
          "source"
          "delete"
        ];
        extraArgs = [
          "--restrict-path"
          persist
        ];
      }
    ];

    meow.impermanence.directories = [
      {
        path = config.services.postgresqlBackup.location;
        user = "postgres";
        group = "postgres";
        permissions = "0700";
      }
    ];

    services.postgresqlBackup = {
      enable = true;
      compression = "zstd";
      startAt = "02:30";
    };
  };
}
