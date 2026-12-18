/*
 * Copyright 2026 HM Revenue & Customs
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package uk.gov.hmrc.vapingdutyfinance.models.transactions

import play.api.libs.json.{JsError, JsPath, JsString, JsSuccess, Json}
import uk.gov.hmrc.vapingdutyfinance.base.SpecBase
import uk.gov.hmrc.vapingdutyfinance.models.MainTransactionType

class FinancialTransactionSpec extends SpecBase {

  private val UNKNOWN_CODE       = "9999"
  private val TOTAL_AMOUNT_FIELD = "totalAmount"
  private val POSTING_DATE_FIELD = "postingDate"
  private val t = testOutstandingReturnTransaction

  private val transactionsWithCode: Seq[(FinancialTransaction, String)] = Seq(
    t -> MainTransactionType.Return.code,
    LatePaymentInterest(t.chargeReference, t.outstandingAmount, t.clearedAmount, t.clearedDate, t.dueDate) ->
      MainTransactionType.LatePaymentInterest.code,
    CentralAssessment(t.chargeReference, t.outstandingAmount, t.clearedAmount, t.clearedDate, t.dueDate, t.periodKey, t.periodFromDate) ->
      MainTransactionType.CentralAssessment.code,
    CentralAssessmentInterest(t.chargeReference, t.outstandingAmount, t.clearedAmount, t.clearedDate, t.dueDate) ->
      MainTransactionType.CentralAssessmentInterest.code,
    testPaymentOnAccountTransaction -> MainTransactionType.PaymentOnAccount.code
  )

  private val mainTransactionPath = JsPath \ FinancialTransaction.MAIN_TRANSACTION_FIELD
  // The subtype's own format writes no main transaction code; only the FinancialTransaction format adds it
  private val returnJsonWithoutCode = Json.toJsObject(t)

  "FinancialTransaction format must" - {
    transactionsWithCode.foreach { case (transaction, code) =>
      s"write main transaction $code and read it back as ${transaction.getClass.getSimpleName}" in {
        val json = Json.toJson(transaction)

        (json \ FinancialTransaction.MAIN_TRANSACTION_FIELD).as[String] mustBe code
        json.validate[FinancialTransaction] mustBe JsSuccess(transaction)
      }
    }

    "fail to read a transaction with an unknown main transaction code" in {
      val json = returnJsonWithoutCode + (FinancialTransaction.MAIN_TRANSACTION_FIELD -> JsString(UNKNOWN_CODE))

      json.validate[FinancialTransaction] mustBe
        JsError(mainTransactionPath, FinancialTransaction.UNKNOWN_MAIN_TRANSACTION_ERROR)
    }

    "write a payment on account with only its total amount, posting date and main transaction code" in {
      Json.toJsObject(testPaymentOnAccountTransaction: FinancialTransaction).keys mustBe
        Set(TOTAL_AMOUNT_FIELD, POSTING_DATE_FIELD, FinancialTransaction.MAIN_TRANSACTION_FIELD)
    }

    "fail to read a transaction with no main transaction code" in {
      returnJsonWithoutCode.validate[FinancialTransaction] mustBe
        JsError(mainTransactionPath, FinancialTransaction.MISSING_MAIN_TRANSACTION_ERROR)
    }
  }

  "FinancialTransactionsResponse format must" - {
    "write and read back every transaction and the balance" in {
      Json.toJson(testTransactionsResponse).validate[FinancialTransactionsResponse] mustBe JsSuccess(testTransactionsResponse)
    }
  }
}
