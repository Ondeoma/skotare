package skotare.app

/**
 * 画面の CSP の値（sbirds-lib の Spa.pageCsp に移したときに、出していた値が 1 文字も変わらないことを確かめる.
 * 期待する値は、移す前の実装で出していたもの）.
 */
class CspSpec extends munit.FunSuite {
  private val html = "<html><head><script>var t = 1</script></head></html>"
  private val hash = "'sha256-" + java.util.Base64.getEncoder.encodeToString(
    java.security.MessageDigest.getInstance("SHA-256").digest("var t = 1".getBytes("UTF-8"))
  ) + "'"
  private val rum = "https://rum.example.com"
  private val sso = sbirds.http.SecurityHeaders.ssoOrigin.fold("")(" " + _)

  test("CSP 1: Main.spaCsp(html, Some(rum), Some(http://localhost:9100/realms/x))") {
    val r = s" $rum"
    assertEquals(
      Main.spaCsp(html, Some(rum), Some("http://localhost:9100/realms/x")),
      s"default-src 'self'; script-src 'self' $hash$r; style-src 'self' 'unsafe-inline'; img-src 'self' data: blob: https: http://localhost:9100; connect-src 'self'$r$sso; object-src 'none'; base-uri 'self'; frame-ancestors 'none'; form-action 'self'"
    )
  }

  test("CSP 2: Main.spaCsp(html, None, None)") {
    val r = ""
    assertEquals(
      Main.spaCsp(html, None, None),
      s"default-src 'self'; script-src 'self' $hash$r; style-src 'self' 'unsafe-inline'; img-src 'self' data: blob: https:; connect-src 'self'$r$sso; object-src 'none'; base-uri 'self'; frame-ancestors 'none'; form-action 'self'"
    )
  }
}
