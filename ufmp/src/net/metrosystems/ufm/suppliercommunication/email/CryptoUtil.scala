package net.metrosystems.ufm.suppliercommunication.email

import javax.crypto.Cipher
import javax.crypto.spec.{IvParameterSpec, SecretKeySpec}
import java.util.Base64
import java.security.SecureRandom
import net.metrosystems.base.web.{ RootApp, RootAppConstants }

object CryptoUtil {
  
  /*** SECRET_KEY,IV for decryption using AES encryption algorithm***/
  
  private val SECRET_KEY = RootApp.isMailSmtpAuthPwdEncryptKey.getBytes("UTF-8")
  private val IV = new IvParameterSpec(RootApp.isMailSmtpAuthPwdEncryptIV.getBytes("UTF-8"))

  /*** decrypt password ***/
  def decrypt(encryptedTextWithSalt: String): String = {
    val parts = encryptedTextWithSalt.split(":")
    if (parts.length != 2) throw new IllegalArgumentException("Invalid encrypted format")
    val encryptedText = parts(0)
    val salt = parts(1)
    val keySpec = new SecretKeySpec(SECRET_KEY, "AES")
    val cipher = Cipher.getInstance("AES/CBC/PKCS5Padding")
    cipher.init(Cipher.DECRYPT_MODE, keySpec, IV)
    val decryptedBytes = cipher.doFinal(Base64.getDecoder.decode(encryptedText))
    new String(decryptedBytes, "UTF-8").substring(salt.length)
  }

}