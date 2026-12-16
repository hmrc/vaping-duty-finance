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

package uk.gov.hmrc.vapingdutyfinance.models

import play.api.libs.json.{JsObject, JsSuccess, Json}
import uk.gov.hmrc.vapingdutyfinance.base.SpecBase

class OutstandingPaymentSpec extends SpecBase {

  private val CENTRAL_ASSESSMENT_JSON = "CentralAssessment"
  private val PERIOD_KEY_FIELD = "periodKey"
  private val PERIOD_FROM_DATE_FIELD = "periodFromDate"

  private val centralAssessmentPayment: OutstandingPayment =
    testOutstandingPayment.copy(mainTransaction = MainTransactionType.CentralAssessment)

  private val centralAssessmentPaymentJson: JsObject = Json.obj(
    "chargeReference" -> centralAssessmentPayment.chargeReference,
    "amountDue" -> centralAssessmentPayment.amountDue,
    "dueDate" -> centralAssessmentPayment.dueDate,
    "status" -> centralAssessmentPayment.status.toString,
    "mainTransaction" -> CENTRAL_ASSESSMENT_JSON,
    PERIOD_KEY_FIELD -> centralAssessmentPayment.periodKey,
    PERIOD_FROM_DATE_FIELD -> centralAssessmentPayment.periodFromDate
  )

  private val paymentWithoutPeriod: OutstandingPayment =
    centralAssessmentPayment.copy(periodKey = None, periodFromDate = None)

  private val paymentWithoutPeriodJson: JsObject =
    centralAssessmentPaymentJson - PERIOD_KEY_FIELD - PERIOD_FROM_DATE_FIELD

  "OutstandingPayment" - {
    "must serialise a central assessment payment, including its period, to JSON" in {
      Json.toJson(centralAssessmentPayment) mustBe centralAssessmentPaymentJson
    }

    "must deserialise a central assessment payment, including its period, from JSON" in {
      centralAssessmentPaymentJson.validate[OutstandingPayment] mustBe JsSuccess(centralAssessmentPayment)
    }

    "must omit the period fields from JSON when they are not present" in {
      Json.toJson(paymentWithoutPeriod) mustBe paymentWithoutPeriodJson
    }

    "must deserialise JSON without the period fields" in {
      paymentWithoutPeriodJson.validate[OutstandingPayment] mustBe JsSuccess(paymentWithoutPeriod)
    }
  }
}
