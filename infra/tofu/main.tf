terraform {
  required_providers {
    porkbun = {
      source  = "marcfrederick/porkbun"
      version = "~> 1.3"
    }
    hcloud = {
      source  = "hetznercloud/hcloud"
      version = "~> 1.71"
    }
  }
}

# PORKBUN_API_KEY and PORKBUN_SECRET_API_KEY come from infra/porkbun.env
provider "porkbun" {}

# HCLOUD_TOKEN comes from infra/hetzner.env
provider "hcloud" {}

# set from infra by the tofu wrapper
variable "vps_v4" {
  type = string
}

variable "vps_v6" {
  type = string
}

locals {
  domain = "meowcloud.net"
  # explicit records keep the wildcard from catching their _acme-challenge names
  # nya is the internal zone, home.idm is the proxied home kanidm
  names = {
    apex     = ""
    nya      = "nya"
    idm      = "idm"
    home_idm = "home.idm"
    oauth    = "oauth"
    mail     = "mail"
  }
  addresses = {
    a    = var.vps_v4
    aaaa = var.vps_v6
  }
  records = {
    for pair in setproduct(keys(local.names), keys(local.addresses)) :
    "${pair[0]}_${pair[1]}" => {
      subdomain = local.names[pair[0]]
      type      = upper(pair[1])
      content   = local.addresses[pair[1]]
    }
  }
}

resource "porkbun_dns_record" "vps" {
  for_each  = local.records
  domain    = local.domain
  subdomain = each.value.subdomain
  type      = each.value.type
  content   = each.value.content
}

resource "porkbun_dns_record" "wildcard" {
  domain    = local.domain
  subdomain = "*"
  type      = "CNAME"
  content   = local.domain
}

# keeps the wildcard from catching the challenge for *.meowcloud.net
resource "porkbun_dns_record" "acme_challenge" {
  domain    = local.domain
  subdomain = "_acme-challenge"
  type      = "TXT"
  content   = "placeholder"
}

resource "porkbun_dns_record" "mx" {
  domain    = local.domain
  subdomain = ""
  prio      = 10
  type      = "MX"
  content   = "${local.names.mail}.${local.domain}"
}

resource "porkbun_dns_record" "spf" {
  domain    = local.domain
  subdomain = ""
  type      = "TXT"
  content   = "v=spf1 mx include:spf.smtp2go.com -all"
}

resource "porkbun_dns_record" "dkim" {
  domain    = local.domain
  subdomain = "mail._domainkey"
  type      = "TXT"
  content   = "v=DKIM1; k=rsa; p=MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEAyTFxqgrYFTRKqZ0Hdi/6C/eAo/D2iaRvAzskY1ie19jaT66meVIjB13LYGsTaMikRwSVHBcfsM1A5VH8t8/OfRdS/aitLX/wEczy0aDejvtIUGkyBWlGOC9Y46zRWTOYfaZHgGE5MHxXVNwT8yDScI+HP4IH5ctxd1svYwmiWq7i+okVnuwbjhwVHNoUi+Z7xJvmLwdETfr8VE5KJplseh1U9F1SafOuKcruZE0ZAAKWnGgC/adT/6JAu/b17a4NcpAoozJ4iKaj4Eby4b1ArmG/MxSON5XE47duFpZIUXy/NllqW7d/KgimE1uFa4+m8nY2L6l6gAXsaaSXR1VhhQIDAQAB"
}

resource "porkbun_dns_record" "dmarc" {
  domain    = local.domain
  subdomain = "_dmarc"
  type      = "TXT"
  content   = "v=DMARC1; p=none"
}

resource "porkbun_dns_record" "smtp2go_return" {
  domain    = local.domain
  subdomain = "em1332041"
  type      = "CNAME"
  content   = "return.smtp2go.net"
}

resource "porkbun_dns_record" "smtp2go_dkim" {
  domain    = local.domain
  subdomain = "s1332041._domainkey"
  type      = "CNAME"
  content   = "dkim.smtp2go.net"
}

resource "porkbun_dns_record" "smtp2go_track" {
  domain    = local.domain
  subdomain = "smtp2gouselesstrack"
  type      = "CNAME"
  content   = "track.smtp2go.net"
}

data "hcloud_servers" "all" {}

locals {
  vps_id = one([for s in data.hcloud_servers.all.servers : s.id if s.ipv4_address == var.vps_v4])
}

resource "hcloud_rdns" "vps" {
  for_each   = local.addresses
  server_id  = local.vps_id
  ip_address = each.value
  dns_ptr    = "mail.${local.domain}"
}

# atproto
resource "porkbun_dns_record" "handle" {
  domain     = "meowcloud.net"
  subdomain  = "_atproto.thunder"
  type       = "TXT"
  content    = "did=did:plc:jmnkug5wk5sjr6dhljfkjewu"
}