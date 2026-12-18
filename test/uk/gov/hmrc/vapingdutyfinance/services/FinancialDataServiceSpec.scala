/*
 * Copyright 2025 HM Revenue & Customs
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

package uk.gov.hmrc.vapingdutyfinance.services

import org.mockito.ArgumentCaptor
import org.mockito.ArgumentMatchers.any
import org.mockito.Mockito.{atLeastOnce, verify, when}
import play.api.http.Status.INTERNAL_SERVER_ERROR
import uk.gov.hmrc.http.UpstreamErrorResponse
import uk.gov.hmrc.vapingdutyfinance.base.SpecBase
import uk.gov.hmrc.vapingdutyfinance.connectors.FinancialDataConnector
import uk.gov.hmrc.vapingdutyfinance.models.financialdata.*
import uk.gov.hmrc.vapingdutyfinance.models.transactions.*
import uk.gov.hmrc.vapingdutyfinance.models.{MainTransactionType, PaymentStatus}

import java.time.{Instant, LocalDate}
import scala.concurrent.Future

class FinancialDataServiceSpec extends SpecBase {

  val mockConnector: FinancialDataConnector = mock[FinancialDataConnector]

  val service = FinancialDataService(mockConnector, clock)

  private val transactionsDateFrom         = Some(LocalDate.of(2024, 1, 1))
  private val transactionsDateTo           = Some(LocalDate.of(2024, 12, 31))
  private val UNKNOWN_CODE                 = "9999"
  private val NON_VPD_CONTRACT_OBJECT_TYPE = "ZAPD"

  private val chargeMainTransactions = Seq(
    MainTransactionType.Return,
    MainTransactionType.LatePaymentInterest,
    MainTransactionType.CentralAssessment,
    MainTransactionType.CentralAssessmentInterest
  )

  private def docWithMainTransaction(code: Option[String]): DocumentDetails =
    testDocWithOutstanding.copy(
      lineItemDetails = Some(Seq(testDocWithOutstanding.lineItemDetails.get.head.copy(mainTransaction = code)))
    )

  private def transactionsFor(docs: DocumentDetails*): Future[FinancialTransactionsResponse] = {
    when(mockConnector.getFinancialData(any(), any(), any())(using any()))
      .thenReturn(Future.successful(responseWith(docs*)))

    service.getTransactions(testVpdId, transactionsDateFrom, transactionsDateTo)
  }

  private val t = testOutstandingReturnTransaction

  "FinancialDataService" - {
    "getPayments must" - {
      "return outstanding payments when connector returns success" in {
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(testResponse))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must not be empty
          result.outstanding.head.chargeReference mustBe Some("XP001286394838")
          result.outstanding.head.amountDue mustBe BigDecimal("100.0")
          result.outstanding.head.mainTransaction mustBe MainTransactionType.Return
          result.paymentOnAccount mustBe empty
          result.cleared mustBe empty
          result.totalAccountBalance mustBe Some(BigDecimal("300.0"))
        }
      }
      "return outstanding payments when connector returns success with negative amount" in {
        val testResponse: FinancialDataResponse = FinancialDataResponse(
          success = FinancialDataSuccess(
            processingDate = Instant.parse("2026-10-01T10:15:10Z"),
            financialData = Some(FinancialData(
              totalisation = Some(sampleNegativeTotalisation),
              documentDetails = Some(Seq(testDocWithOutstanding.copy(
                documentOutstandingAmount = Some(BigDecimal("-100.0")), 
                documentTotalAmount = Some(BigDecimal("-100.0")))))
            ))
          )
        )
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(testResponse))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must not be empty
          result.outstanding.head.chargeReference mustBe Some("XP001286394838")
          result.outstanding.head.amountDue mustBe BigDecimal("-100.0")
          result.outstanding.head.mainTransaction mustBe MainTransactionType.Return
          result.paymentOnAccount mustBe empty
          result.cleared mustBe empty
          result.totalAccountBalance mustBe Some(BigDecimal("-100.0"))
        }
      }

      "pass through totalisation when present in response" in {
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(testResponse))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.totalAccountBalance mustBe Some(BigDecimal("300.0"))
        }
      }

      "return empty totalisation when not present in response" in {
        val responseWithoutTotalisation = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(totalisation = None)
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(responseWithoutTotalisation))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.totalAccountBalance mustBe None
        }
      }

      "return cleared payments for documents with a cleared amount" in {
        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(totalisation = None, documentDetails = Some(Seq(testDocWithCleared))))
          )
        )
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding mustBe empty
          result.paymentOnAccount mustBe empty
          result.cleared must not be empty
          result.cleared.head.chargeReference mustBe Some("XP001286394839")
          result.cleared.head.amountPaid mustBe BigDecimal("100.0")
          result.cleared.head.clearedDate mustBe Some(LocalDate.of(2026, 10, 5))
        }
      }

      "return payment on account payments for documents with main transaction 0060" in {
        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(totalisation = None, documentDetails = Some(Seq(testDocUnallocated))))
          )
        )
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding mustBe empty
          result.cleared mustBe empty
          result.paymentOnAccount must not be empty
          result.paymentOnAccount.head.amount mustBe BigDecimal("50.0")
          result.paymentOnAccount.head.paymentDate mustBe Some(LocalDate.of(2026, 10, 1))
        }
      }

      "return all payment types when a mix of outstanding, payment on account and cleared documents are present" in {
        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(
              totalisation = Some(sampleTotalisation),
              documentDetails = Some(Seq(testDocWithOutstanding, testDocWithCleared, testDocUnallocated))
            ))
          )
        )
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding.size mustBe 1
          result.cleared.size mustBe 1
          result.paymentOnAccount.size mustBe 1
        }
      }

      "drop a document with an outstanding/cleared amount but no line items" in {
        val docWithNoLineItems = testDocWithOutstanding.copy(lineItemDetails = None)

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(totalisation = Some(sampleTotalisation), documentDetails = Some(Seq(docWithNoLineItems))))
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding mustBe empty
          result.paymentOnAccount mustBe empty
          result.cleared mustBe empty
        }
      }

      "return both outstanding and cleared amounts for a document with a partial payment" in {
        val docWithPartialPayment = testDocWithOutstanding.copy(
          documentOutstandingAmount = Some(BigDecimal("40.0")),
          documentClearedAmount = Some(BigDecimal("60.0")),
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(clearingDate = Some(LocalDate.of(2026, 10, 5)))
          ))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(totalisation = Some(sampleTotalisation), documentDetails = Some(Seq(docWithPartialPayment))))
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must not be empty
          result.outstanding.head.amountDue mustBe BigDecimal("40.0")
          result.cleared must not be empty
          result.cleared.head.amountPaid mustBe BigDecimal("60.0")
          result.cleared.head.clearedDate mustBe Some(LocalDate.of(2026, 10, 5))
          result.paymentOnAccount mustBe empty
        }
      }

      "return both outstanding and cleared amounts for a document with multiple partial payments" in {
        val docWithPartialPayments = testDocWithOutstanding.copy(
          documentOutstandingAmount = Some(BigDecimal("40.0")),
          documentClearedAmount = Some(BigDecimal("60.0")),
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(amount = Some(BigDecimal("40"))),
            testDocWithOutstanding.lineItemDetails.get.head.copy(clearingDate = Some(LocalDate.of(2026, 10, 5)), amount = Some(BigDecimal("-35"))),
            testDocWithOutstanding.lineItemDetails.get.head.copy(clearingDate = Some(LocalDate.of(2026, 10, 6)), amount = Some(BigDecimal("-25")))
          ))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(totalisation = Some(sampleTotalisation), documentDetails = Some(Seq(docWithPartialPayments))))
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must not be empty
          result.outstanding.head.amountDue mustBe BigDecimal("40.0")

          result.paymentOnAccount mustBe empty

          result.cleared must not be empty
          result.cleared.length mustBe 1 
          result.cleared.head.amountPaid mustBe BigDecimal("60.0")
          result.cleared.head.clearedDate mustBe Some(LocalDate.of(2026, 10, 6))
        }
      }

      "return an entirely empty PaymentsResponse when no documents exist" in {
        val emptyResponse = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(documentDetails = None)
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(emptyResponse))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding mustBe empty
          result.paymentOnAccount mustBe empty
          result.cleared mustBe empty
        }
      }

      "return an entirely empty PaymentsResponse when financialData itself is absent (018/no-data case)" in {
        val noDataResponse = FinancialDataResponse(
          success = FinancialDataSuccess(processingDate = Instant.parse("2026-10-01T10:15:10Z"), financialData = None)
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(noDataResponse))

        whenReady(service.getPayments(testVpdId, None, None)) { result =>
          result.outstanding mustBe empty
          result.paymentOnAccount mustBe empty
          result.cleared mustBe empty
        }
      }

      "default dateFrom to the first day of the year and dateTo to the last day of the year when dates not provided" in {
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(testResponse))

        whenReady(service.getPayments(testVpdId, None, None)) { _ =>
          val vpdIdCaptor = ArgumentCaptor.forClass(classOf[String])
          val dateFromCaptor = ArgumentCaptor.forClass(classOf[LocalDate])
          val dateToCaptor = ArgumentCaptor.forClass(classOf[LocalDate])
          verify(mockConnector, atLeastOnce()).getFinancialData(vpdIdCaptor.capture(), dateFromCaptor.capture(), dateToCaptor.capture())(using any())
          
          dateFromCaptor.getValue mustBe LocalDate.now(clock).minusYears(1)
          dateToCaptor.getValue mustBe LocalDate.now(clock)
        }
      }

      "use provided dates when supplied" in {
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(testResponse))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { _ =>
          val vpdIdCaptor = ArgumentCaptor.forClass(classOf[String])
          val dateFromCaptor = ArgumentCaptor.forClass(classOf[LocalDate])
          val dateToCaptor = ArgumentCaptor.forClass(classOf[LocalDate])
          verify(mockConnector, atLeastOnce()).getFinancialData(vpdIdCaptor.capture(), dateFromCaptor.capture(), dateToCaptor.capture())(using any())

          dateFromCaptor.getValue mustBe LocalDate.of(2024, 1, 1)
          dateToCaptor.getValue mustBe LocalDate.of(2024, 12, 31)
        }
      }

      "propagate failure when connector fails" in {
        val exception = UpstreamErrorResponse("API error", INTERNAL_SERVER_ERROR)
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.failed(exception))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31))).failed) { ex =>
          ex mustBe exception
        }
      }

      "return Due status when due date is in the future" in {
        val futureDate = LocalDate.now(clock).plusDays(10)
        val docWithFutureDueDate = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              netDueDate = Some(futureDate)
            )
          ))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(documentDetails = Some(Seq(docWithFutureDueDate)))
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding.head.status mustBe PaymentStatus.Due
        }
      }

      "return Overdue status when due date is in the past" in {
        val pastDate = LocalDate.now(clock).minusDays(10)
        val docWithPastDueDate = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              netDueDate = Some(pastDate)
            )
          ))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(documentDetails = Some(Seq(docWithPastDueDate)))
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding.head.status mustBe PaymentStatus.Overdue
        }
      }

      "return Due status when due date is None" in {
        val docWithNoDueDate = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              netDueDate = None
            )
          ))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(documentDetails = Some(Seq(docWithNoDueDate)))
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding.head.status mustBe PaymentStatus.Due
        }
      }

      "preserve decimal precision without rounding" in {
        val preciseAmount = BigDecimal("100.123456789")
        val docWithPreciseAmount = testDocWithOutstanding.copy(
          documentOutstandingAmount = Some(preciseAmount)
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(documentDetails = Some(Seq(docWithPreciseAmount)))
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding.head.amountDue mustBe preciseAmount
        }
      }

      "create a single outstanding payment when document has multiple line items" in {
        val lineItem1 = testDocWithOutstanding.lineItemDetails.get.head
        val lineItem2 = lineItem1.copy(
          itemNumber = Some("0002"),
          periodFromDate = Some(LocalDate.of(2026, 11, 1)),
          periodToDate = Some(LocalDate.of(2026, 11, 30))
        )

        val docWithMultipleLineItems = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(lineItem1, lineItem2))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(documentDetails = Some(Seq(docWithMultipleLineItems)))
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding.size mustBe 1
          result.outstanding.head.dueDate mustBe lineItem1.netDueDate
        }
      }

      "carry through mainTransaction for an interest charge with no special bucketing" in {
        val pastDate = LocalDate.now(clock).minusDays(10)
        val docWithInterestCharge = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              mainTransaction = Some("4061"),
              netDueDate = Some(pastDate)
            )
          ))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(documentDetails = Some(Seq(docWithInterestCharge)))
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must not be empty
          result.outstanding.head.mainTransaction mustBe MainTransactionType.LatePaymentInterest
          result.outstanding.head.status mustBe PaymentStatus.Overdue
          result.paymentOnAccount mustBe empty
        }
      }

      Seq(
        MainTransactionType.CentralAssessment,
        MainTransactionType.CentralAssessmentInterest
      ).foreach { transactionType =>
        s"carry through mainTransaction for a $transactionType charge with no special bucketing" in {
          val centralAssessmentChargeReference = "XC001286394840"
          val centralAssessmentAmount = BigDecimal("3000.0")
          val pastDate = LocalDate.now(clock).minusDays(10)

          val docWithCentralAssessment = testDocWithOutstanding.copy(
            chargeReferenceNumber = Some(centralAssessmentChargeReference),
            documentTotalAmount = Some(centralAssessmentAmount),
            documentOutstandingAmount = Some(centralAssessmentAmount),
            lineItemDetails = Some(Seq(
              testDocWithOutstanding.lineItemDetails.get.head.copy(
                mainTransaction = Some(transactionType.code),
                netDueDate = Some(pastDate),
                amount = Some(centralAssessmentAmount)
              )
            ))
          )

          when(mockConnector.getFinancialData(any(), any(), any())(using any()))
            .thenReturn(Future.successful(responseWith(docWithCentralAssessment)))

          whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
            result.outstanding must have size 1
            result.outstanding.head.chargeReference mustBe Some(centralAssessmentChargeReference)
            result.outstanding.head.amountDue mustBe centralAssessmentAmount
            result.outstanding.head.dueDate mustBe Some(pastDate)
            result.outstanding.head.mainTransaction mustBe transactionType
            result.outstanding.head.status mustBe PaymentStatus.Overdue
            result.outstanding.head.periodKey mustBe testDocWithOutstanding.lineItemDetails.get.head.periodKey
            result.outstanding.head.periodFromDate mustBe testDocWithOutstanding.lineItemDetails.get.head.periodFromDate
            result.paymentOnAccount mustBe empty
            result.cleared mustBe empty
          }
        }
      }

      "carry through the period key and period from date of the first line item on an outstanding payment" in {
        val periodKey = "26KK"
        val periodFromDate = LocalDate.of(2026, 11, 1)
        val docWithPeriod = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              periodKey = Some(periodKey),
              periodFromDate = Some(periodFromDate)
            )
          ))
        )

        val response = responseWith(docWithPeriod)

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must have size 1
          result.outstanding.head.periodKey mustBe Some(periodKey)
          result.outstanding.head.periodFromDate mustBe Some(periodFromDate)
        }
      }

      "leave the period key and period from date empty when the first line item has no period" in {
        val docWithoutPeriod = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              periodKey = None,
              periodFromDate = None
            )
          ))
        )

        val response = responseWith(docWithoutPeriod)

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must have size 1
          result.outstanding.head.chargeReference mustBe testDocWithOutstanding.chargeReferenceNumber
          result.outstanding.head.periodKey mustBe None
          result.outstanding.head.periodFromDate mustBe None
        }
      }

      Seq(
        "period key"       -> testDocWithOutstanding.lineItemDetails.get.head.copy(periodKey = None),
        "period from date" -> testDocWithOutstanding.lineItemDetails.get.head.copy(periodFromDate = None)
      ).foreach { case (missingField, lineItemWithoutPeriod) =>
        s"drop a central assessment with no $missingField and keep the other outstanding payments" in {
          val centralAssessmentWithoutPeriod = testDocWithOutstanding.copy(
            chargeReferenceNumber = Some("XC001286394841"),
            lineItemDetails = Some(Seq(
              lineItemWithoutPeriod.copy(mainTransaction = Some(MainTransactionType.CentralAssessment.code))
            ))
          )

          when(mockConnector.getFinancialData(any(), any(), any())(using any()))
            .thenReturn(Future.successful(responseWith(centralAssessmentWithoutPeriod, testDocWithOutstanding)))

          whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
            result.outstanding mustBe Seq(testOutstandingPayment)
          }
        }
      }

      "keep a central assessment interest charge with no period" in {
        val interestWithoutPeriod = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              mainTransaction = Some(MainTransactionType.CentralAssessmentInterest.code),
              periodKey = None,
              periodFromDate = None
            )
          ))
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(responseWith(interestWithoutPeriod)))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must have size 1
          result.outstanding.head.mainTransaction mustBe MainTransactionType.CentralAssessmentInterest
          result.outstanding.head.periodKey mustBe None
        }
      }

      "treat payment on account with VPD contract object as payment on account" in {
        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(
              totalisation = Some(sampleTotalisation),
              documentDetails = Some(Seq(testDocUnallocated))
            ))
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding mustBe empty
          result.cleared mustBe empty
          result.paymentOnAccount must not be empty
          result.paymentOnAccount.head.amount mustBe BigDecimal("50.0")
          result.paymentOnAccount.head.paymentDate mustBe Some(LocalDate.of(2026, 10, 1))
        }
      }

      "not treat payment on account with non-VPD contract object as payment on account" in {
        val nonVpdDoc = testDocUnallocated.copy(
          contractObjectType = Some("ZADP")
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(
              totalisation = Some(sampleTotalisation),
              documentDetails = Some(Seq(nonVpdDoc))
            ))
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding mustBe empty
          result.cleared mustBe empty
          result.paymentOnAccount mustBe empty
        }
      }

      "not treat payment on account with missing contract object as payment on account" in {
        val noContractObjectDoc = testDocUnallocated.copy(
          contractObjectType = None
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(
              totalisation = Some(sampleTotalisation),
              documentDetails = Some(Seq(noContractObjectDoc))
            ))
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding mustBe empty
          result.cleared mustBe empty
          result.paymentOnAccount mustBe empty
        }
      }

      "not treat non-payment-on-account with VPD contract object as payment on account" in {
        val nonPaymentOnAccountDoc = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              mainTransaction = Some("4060")
            )
          ))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = Some(FinancialData(
              totalisation = None,
              documentDetails = Some(Seq(nonPaymentOnAccountDoc))
            ))
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding must not be empty
          result.outstanding.head.mainTransaction mustBe MainTransactionType.Return
          result.cleared mustBe empty
          result.paymentOnAccount mustBe empty
        }
      }

      "drop and log an outstanding payment with an unrecognised main transaction code without failing the request" in {
        val docWithUnknownCharge = testDocWithOutstanding.copy(
          lineItemDetails = Some(Seq(
            testDocWithOutstanding.lineItemDetails.get.head.copy(
              mainTransaction = Some("9999")
            )
          ))
        )

        val response = testResponse.copy(
          success = testResponse.success.copy(
            financialData = testResponse.success.financialData.map(fd =>
              fd.copy(documentDetails = Some(Seq(docWithUnknownCharge)))
            )
          )
        )

        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(response))

        whenReady(service.getPayments(testVpdId, Some(LocalDate.of(2024, 1, 1)), Some(LocalDate.of(2024, 12, 31)))) { result =>
          result.outstanding mustBe empty
          result.paymentOnAccount mustBe empty
          result.cleared mustBe empty
        }
      }
    }

    "getTransactions must" - {
      "return a return transaction with its period for a 4060 document" in {
        whenReady(transactionsFor(testDocWithOutstanding)) { result =>
          result.transactions mustBe Seq(testOutstandingReturnTransaction)
        }
      }

      "return a late payment interest transaction for a 4061 document" in {
        whenReady(transactionsFor(docWithMainTransaction(Some(MainTransactionType.LatePaymentInterest.code)))) { result =>
          result.transactions mustBe Seq(LatePaymentInterest(
            t.chargeReference, t.outstandingAmount, t.clearedAmount, t.clearedDate, t.dueDate
          ))
        }
      }

      "return a central assessment transaction with its period for a 4062 document" in {
        whenReady(transactionsFor(docWithMainTransaction(Some(MainTransactionType.CentralAssessment.code)))) { result =>
          result.transactions mustBe Seq(CentralAssessment(
            t.chargeReference, t.outstandingAmount, t.clearedAmount, t.clearedDate, t.dueDate, t.periodKey, t.periodFromDate
          ))
        }
      }

      Seq(MainTransactionType.Return, MainTransactionType.CentralAssessment).foreach { mainTransaction =>
        Seq(
          "period key"       -> ((lineItem: LineItemDetails) => lineItem.copy(periodKey = None)),
          "period from date" -> ((lineItem: LineItemDetails) => lineItem.copy(periodFromDate = None))
        ).foreach { case (field, withoutField) =>
          s"drop a ${mainTransaction.code} document with no $field" in {
            val lineItem = testDocWithOutstanding.lineItemDetails.get.head.copy(mainTransaction = Some(mainTransaction.code))
            val doc      = testDocWithOutstanding.copy(lineItemDetails = Some(Seq(withoutField(lineItem))))

            whenReady(transactionsFor(doc)) { result =>
              result.transactions mustBe empty
            }
          }
        }
      }

      "return a central assessment interest transaction for a 4063 document" in {
        whenReady(transactionsFor(docWithMainTransaction(Some(MainTransactionType.CentralAssessmentInterest.code)))) { result =>
          result.transactions mustBe Seq(CentralAssessmentInterest(
            t.chargeReference, t.outstandingAmount, t.clearedAmount, t.clearedDate, t.dueDate
          ))
        }
      }

      "return a payment on account transaction with its total and posting date for a 0060 document" in {
        whenReady(transactionsFor(testDocUnallocated)) { result =>
          result.transactions mustBe Seq(testPaymentOnAccountTransaction)
        }
      }

      Seq(Some(NON_VPD_CONTRACT_OBJECT_TYPE), None).foreach { contractObjectType =>
        s"drop a 0060 document whose contract object type is $contractObjectType rather than the VPD one" in {
          whenReady(transactionsFor(testDocUnallocated.copy(contractObjectType = contractObjectType))) { result =>
            result.transactions mustBe empty
          }
        }
      }

      "drop a 0060 document with no total amount" in {
        whenReady(transactionsFor(testDocUnallocated.copy(documentTotalAmount = None))) { result =>
          result.transactions mustBe empty
        }
      }

      "drop a 0060 document with no posting date" in {
        whenReady(transactionsFor(testDocUnallocated.copy(postingDate = None))) { result =>
          result.transactions mustBe empty
        }
      }

      "drop a charge document that is not on the VPD contract object" in {
        whenReady(transactionsFor(testDocWithOutstanding.copy(contractObjectType = Some(NON_VPD_CONTRACT_OBJECT_TYPE)))) { result =>
          result.transactions mustBe empty
        }
      }

      "keep VPD transactions alongside a dropped non-VPD payment on account" in {
        val nonVpdDoc = testDocUnallocated.copy(contractObjectType = Some(NON_VPD_CONTRACT_OBJECT_TYPE))

        whenReady(transactionsFor(testDocWithOutstanding, testDocUnallocated, nonVpdDoc)) { result =>
          result.transactions mustBe Seq(testOutstandingReturnTransaction, testPaymentOnAccountTransaction)
        }
      }

      "drop a document with an unrecognised main transaction code without failing the request" in {
        whenReady(transactionsFor(docWithMainTransaction(Some(UNKNOWN_CODE)))) { result =>
          result.transactions mustBe empty
        }
      }

      "drop a document with no main transaction code without failing the request" in {
        whenReady(transactionsFor(docWithMainTransaction(None))) { result =>
          result.transactions mustBe empty
        }
      }

      "keep known transactions alongside a dropped unrecognised one" in {
        whenReady(transactionsFor(testDocWithOutstanding, docWithMainTransaction(Some(UNKNOWN_CODE)))) { result =>
          result.transactions mustBe Seq(testOutstandingReturnTransaction)
        }
      }

      chargeMainTransactions.foreach { mainTransaction =>
        s"drop a ${mainTransaction.code} document with no charge reference" in {
          whenReady(transactionsFor(docWithMainTransaction(Some(mainTransaction.code)).copy(chargeReferenceNumber = None))) { result =>
            result.transactions mustBe empty
          }
        }

        s"drop a ${mainTransaction.code} document with no due date" in {
          val doc = docWithMainTransaction(Some(mainTransaction.code))
          val noDueDate = doc.copy(lineItemDetails = Some(Seq(doc.lineItemDetails.get.head.copy(netDueDate = None))))

          whenReady(transactionsFor(noDueDate)) { result =>
            result.transactions mustBe empty
          }
        }
      }

      "keep valid charges alongside a dropped charge with no charge reference" in {
        whenReady(transactionsFor(testDocWithOutstanding.copy(chargeReferenceNumber = None), testDocWithCleared)) { result =>
          result.transactions mustBe Seq(testClearedReturnTransaction)
        }
      }

      "keep the signed outstanding amount of a document with a negative amount" in {
        val negativeAmount = BigDecimal("-100.0")

        whenReady(transactionsFor(testDocWithOutstanding.copy(documentOutstandingAmount = Some(negativeAmount)))) { result =>
          result.transactions mustBe Seq(testOutstandingReturnTransaction.copy(outstandingAmount = negativeAmount))
        }
      }

      "return both amounts and the latest cleared date for a partially paid document" in {
        val lineItem = testDocWithOutstanding.lineItemDetails.get.head
        val doc = testDocWithOutstanding.copy(
          documentOutstandingAmount = Some(BigDecimal("40.0")),
          documentClearedAmount = Some(BigDecimal("60.0")),
          lineItemDetails = Some(Seq(
            lineItem.copy(clearingDate = Some(LocalDate.of(2026, 10, 3))),
            lineItem.copy(clearingDate = Some(LocalDate.of(2026, 10, 7)))
          ))
        )

        whenReady(transactionsFor(doc)) { result =>
          result.transactions mustBe Seq(testOutstandingReturnTransaction.copy(
            outstandingAmount = BigDecimal("40.0"),
            clearedAmount = BigDecimal("60.0"),
            clearedDate = Some(LocalDate.of(2026, 10, 7))
          ))
        }
      }

      "return every VPD document, in the order received, with the total account balance" in {
        whenReady(transactionsFor(testDocWithOutstanding, testDocUnallocated, testDocWithCleared)) { result =>
          result mustBe testTransactionsResponse
        }
      }

      "drop a document with no line items" in {
        whenReady(transactionsFor(testDocWithOutstanding.copy(lineItemDetails = None), testDocWithCleared)) { result =>
          result.transactions mustBe Seq(testClearedReturnTransaction)
        }
      }

      "return no transactions and no balance when financial data is absent" in {
        val noData = testResponse.copy(success = testResponse.success.copy(financialData = None))
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.successful(noData))

        whenReady(service.getTransactions(testVpdId, transactionsDateFrom, transactionsDateTo)) { result =>
          result mustBe FinancialTransactionsResponse.empty
        }
      }

      "propagate failure when connector fails" in {
        val exception = UpstreamErrorResponse("API error", INTERNAL_SERVER_ERROR)
        when(mockConnector.getFinancialData(any(), any(), any())(using any()))
          .thenReturn(Future.failed(exception))

        whenReady(service.getTransactions(testVpdId, transactionsDateFrom, transactionsDateTo).failed) { ex =>
          ex mustBe exception
        }
      }
    }
  }
}
