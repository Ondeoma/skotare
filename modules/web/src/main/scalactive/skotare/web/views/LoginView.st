<script lang="scala">
import skotare.web.*
import sbirds.web.parts.LoginCard

// ログインの画面（本番は OIDC の IdP へ. 開発用のログインは、DEV_LOGIN=true で IdP がないときだけ）
def dev = Store.config.mapC(_.exists(_.devLogin))
def oidc = Store.config.mapC(_.exists(_.oidc))

def mounted(): Unit = pageTitle("ログイン")
</script>

<template>
  <LoginCard :dev="dev.v" :oidc="oidc.v" :admin="None" />
</template>
