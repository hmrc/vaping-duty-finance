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

import play.api.libs.json.{JsError, JsNumber, JsString, JsSuccess, Json}
import uk.gov.hmrc.vapingdutyfinance.base.SpecBase

class MainTransactionTypeSpec extends SpecBase {

  private val CENTRAL_ASSESSMENT_CODE = "4062"
  private val CENTRAL_ASSESSMENT_DESCRIPTION = "Central Assessment"
  private val CENTRAL_ASSESSMENT_JSON = "CentralAssessment"
  private val CENTRAL_ASSESSMENT_INTEREST_CODE = "4063"
  private val CENTRAL_ASSESSMENT_INTEREST_DESCRIPTION = "Central Assessment Interest"
  private val CENTRAL_ASSESSMENT_INTEREST_JSON = "CentralAssessmentInterest"
  private val UNKNOWN_CODE = "9999"
  private val UNKNOWN_JSON = "UnknownTransactionType"
  private val NON_STRING_JSON = 4062

  private val expectedCodes: Map[MainTransactionType, String] = Map(
    MainTransactionType.PaymentOnAccount          -> "0060",
    MainTransactionType.Return                    -> "4060",
    MainTransactionType.LatePaymentInterest       -> "4061",
    MainTransactionType.CentralAssessment         -> CENTRAL_ASSESSMENT_CODE,
    MainTransactionType.CentralAssessmentInterest -> CENTRAL_ASSESSMENT_INTEREST_CODE
  )

  private val expectedDescriptions: Map[MainTransactionType, String] = Map(
    MainTransactionType.PaymentOnAccount          -> "Payment on Account",
    MainTransactionType.Return                    -> "Return",
    MainTransactionType.LatePaymentInterest       -> "Late Payment Interest",
    MainTransactionType.CentralAssessment         -> CENTRAL_ASSESSMENT_DESCRIPTION,
    MainTransactionType.CentralAssessmentInterest -> CENTRAL_ASSESSMENT_INTEREST_DESCRIPTION
  )

  "MainTransactionType" - {

    "all must contain every transaction type with its expected description" in {
      MainTransactionType.all.map(t => t -> t.description).toMap mustBe expectedDescriptions
    }

    "all must contain every transaction type with its expected code" in {
      MainTransactionType.all.map(t => t -> t.code).toMap mustBe expectedCodes
    }

    "fromCode" - {
      expectedCodes.foreach { (transactionType, code) =>
        s"must return $transactionType for code $code" in {
          MainTransactionType.fromCode(code) mustBe Some(transactionType)
        }
      }

      "must return None for an unrecognised code" in {
        MainTransactionType.fromCode(UNKNOWN_CODE) mustBe None
      }
    }

    "format" - {
      Seq(
        MainTransactionType.CentralAssessment         -> CENTRAL_ASSESSMENT_JSON,
        MainTransactionType.CentralAssessmentInterest -> CENTRAL_ASSESSMENT_INTEREST_JSON
      ).foreach { (transactionType, json) =>
        s"must write $transactionType as its name" in {
          Json.toJson(transactionType) mustBe JsString(json)
        }

        s"must read $transactionType from its name" in {
          JsString(json).validate[MainTransactionType] mustBe JsSuccess(transactionType)
        }
      }

      MainTransactionType.all.foreach { transactionType =>
        s"must round-trip $transactionType" in {
          Json.toJson(transactionType).as[MainTransactionType] mustBe transactionType
        }
      }

      "must fail to read an unrecognised name" in {
        JsString(UNKNOWN_JSON).validate[MainTransactionType] mustBe a[JsError]
      }

      "must fail to read a non-string value" in {
        JsNumber(NON_STRING_JSON).validate[MainTransactionType] mustBe a[JsError]
      }
    }
  }
}
