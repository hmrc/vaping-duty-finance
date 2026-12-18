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

import play.api.libs.json.*
import uk.gov.hmrc.vapingdutyfinance.models.MainTransactionType

import java.time.LocalDate

sealed trait FinancialTransaction {
  def chargeReference: Option[String]
  def outstandingAmount: BigDecimal
  def clearedAmount: BigDecimal
  def clearedDate: Option[LocalDate]
  def dueDate: Option[LocalDate]
}

final case class Return(
  chargeReference: Option[String],
  outstandingAmount: BigDecimal,
  clearedAmount: BigDecimal,
  clearedDate: Option[LocalDate],
  dueDate: Option[LocalDate],
  periodKey: Option[String],
  periodFromDate: Option[LocalDate]
) extends FinancialTransaction

final case class LatePaymentInterest(
  chargeReference: Option[String],
  outstandingAmount: BigDecimal,
  clearedAmount: BigDecimal,
  clearedDate: Option[LocalDate],
  dueDate: Option[LocalDate]
) extends FinancialTransaction

final case class CentralAssessment(
  chargeReference: Option[String],
  outstandingAmount: BigDecimal,
  clearedAmount: BigDecimal,
  clearedDate: Option[LocalDate],
  dueDate: Option[LocalDate],
  periodKey: Option[String],
  periodFromDate: Option[LocalDate]
) extends FinancialTransaction

final case class CentralAssessmentInterest(
  chargeReference: Option[String],
  outstandingAmount: BigDecimal,
  clearedAmount: BigDecimal,
  clearedDate: Option[LocalDate],
  dueDate: Option[LocalDate]
) extends FinancialTransaction

final case class PaymentOnAccount(
  chargeReference: Option[String],
  outstandingAmount: BigDecimal,
  clearedAmount: BigDecimal,
  clearedDate: Option[LocalDate],
  dueDate: Option[LocalDate],
  totalAmount: BigDecimal,
  postingDate: Option[LocalDate],
  contractObjectType: Option[String]
) extends FinancialTransaction

object Return {
  given format: OFormat[Return] = Json.format[Return]
}

object LatePaymentInterest {
  given format: OFormat[LatePaymentInterest] = Json.format[LatePaymentInterest]
}

object CentralAssessment {
  given format: OFormat[CentralAssessment] = Json.format[CentralAssessment]
}

object CentralAssessmentInterest {
  given format: OFormat[CentralAssessmentInterest] = Json.format[CentralAssessmentInterest]
}

object PaymentOnAccount {
  given format: OFormat[PaymentOnAccount] = Json.format[PaymentOnAccount]
}

object FinancialTransaction {
  // The ETMP main transaction code, which tells consumers which subtype each transaction is
  val MAIN_TRANSACTION_FIELD: String = "mainTransaction"

  private val RETURN_CODE                      = MainTransactionType.Return.code
  private val LATE_PAYMENT_INTEREST_CODE       = MainTransactionType.LatePaymentInterest.code
  private val CENTRAL_ASSESSMENT_CODE          = MainTransactionType.CentralAssessment.code
  private val CENTRAL_ASSESSMENT_INTEREST_CODE = MainTransactionType.CentralAssessmentInterest.code
  private val PAYMENT_ON_ACCOUNT_CODE          = MainTransactionType.PaymentOnAccount.code

  val UNKNOWN_MAIN_TRANSACTION_ERROR: String = "error.unknown.mainTransaction"
  val MISSING_MAIN_TRANSACTION_ERROR: String = "error.path.missing"

  given format: OFormat[FinancialTransaction] = new OFormat[FinancialTransaction] {
    override def reads(json: JsValue): JsResult[FinancialTransaction] =
      (json \ MAIN_TRANSACTION_FIELD).validateOpt[String].flatMap {
        case Some(RETURN_CODE)                      => json.validate[Return]
        case Some(LATE_PAYMENT_INTEREST_CODE)       => json.validate[LatePaymentInterest]
        case Some(CENTRAL_ASSESSMENT_CODE)          => json.validate[CentralAssessment]
        case Some(CENTRAL_ASSESSMENT_INTEREST_CODE) => json.validate[CentralAssessmentInterest]
        case Some(PAYMENT_ON_ACCOUNT_CODE)          => json.validate[PaymentOnAccount]
        case Some(_)                                => JsError(mainTransactionPath, UNKNOWN_MAIN_TRANSACTION_ERROR)
        case None                                   => JsError(mainTransactionPath, MISSING_MAIN_TRANSACTION_ERROR)
      }

    override def writes(transaction: FinancialTransaction): JsObject = transaction match {
      case t: Return                    => withCode(Json.toJsObject(t), RETURN_CODE)
      case t: LatePaymentInterest       => withCode(Json.toJsObject(t), LATE_PAYMENT_INTEREST_CODE)
      case t: CentralAssessment         => withCode(Json.toJsObject(t), CENTRAL_ASSESSMENT_CODE)
      case t: CentralAssessmentInterest => withCode(Json.toJsObject(t), CENTRAL_ASSESSMENT_INTEREST_CODE)
      case t: PaymentOnAccount          => withCode(Json.toJsObject(t), PAYMENT_ON_ACCOUNT_CODE)
    }

    private val mainTransactionPath: JsPath = JsPath \ MAIN_TRANSACTION_FIELD

    private def withCode(json: JsObject, code: String): JsObject =
      json + (MAIN_TRANSACTION_FIELD -> JsString(code))
  }
}
