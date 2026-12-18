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

package uk.gov.hmrc.vapingdutyfinance.base

import uk.gov.hmrc.vapingdutyfinance.models.{ClearedPayment, MainTransactionType, OutstandingPayment, PaymentOnAccount, PaymentStatus, PaymentsResponse}
import uk.gov.hmrc.vapingdutyfinance.models.financialdata.{DocumentDetails, FinancialData, FinancialDataResponse, FinancialDataSuccess, LineItemDetails, RegimeTotalisation, Totalisation}
import uk.gov.hmrc.vapingdutyfinance.models.payments.{StartPaymentRequest, StartPaymentResponse}
import uk.gov.hmrc.vapingdutyfinance.models.transactions.{FinancialTransactionsResponse, PaymentOnAccount as PaymentOnAccountTransaction, Return}

import java.time.{Clock, Instant, LocalDate, ZoneId}

trait TestData {
  val clock: Clock = Clock.fixed(Instant.ofEpochMilli(1718118467838L), ZoneId.of("UTC"))

  val testVpdId = "GBWK9653452WK"
  val testUserId = "test-user-id"
  val testCorrelationId = "f0bD1f32-de51-45cc-9B18-0520d6e3ab1a"

  val sampleRegimeTotalisation: RegimeTotalisation = RegimeTotalisation(
    totalAccountOverdue = Some(BigDecimal("100.0")),
    totalAccountNotYetDue = Some(BigDecimal("200.0")),
    totalAccountCredit = Some(BigDecimal("0.0")),
    totalAccountBalance = Some(BigDecimal("300.0"))
  )

  val sampleRegimeNegativeTotalisation: RegimeTotalisation = RegimeTotalisation(
    totalAccountOverdue = Some(BigDecimal("-100.0")),
    totalAccountNotYetDue = Some(BigDecimal("0.0")),
    totalAccountCredit = Some(BigDecimal("0.0")),
    totalAccountBalance = Some(BigDecimal("-100.0"))
  )

  val sampleTotalisation: Totalisation = Totalisation(
    regimeTotalisation = Some(sampleRegimeTotalisation)
  )

  val sampleNegativeTotalisation: Totalisation = Totalisation(
    regimeTotalisation = Some(sampleRegimeNegativeTotalisation)
  )

  // Payment fixtures shared between FinancialDataServiceSpec and FinancialDataControllerSpec.
  // testDocWithOutstanding/testDocWithCleared/testDocUnallocated are the downstream API shape,
  // testOutstandingPayment/testClearedPayment/testPaymentOnAccountMainTransaction are what they transform into.
  val testOutstandingChargeReference = "XP001286394838"
  val testClearedChargeReference     = "XP001286394839"
  val testPeriodKey                  = "26KJ"
  val testPeriodFromDate             = LocalDate.of(2026, 10, 1)

  val testDocWithOutstanding: DocumentDetails = DocumentDetails(
    documentNumber = Some("187346702498"),
    documentType = Some("TRM New Charge"),
    chargeReferenceNumber = Some(testOutstandingChargeReference),
    businessPartnerNumber = Some("100893731"),
    contractAccountNumber = Some("900726630"),
    contractAccountCategory = Some("Excise"),
    contractObjectNumber = Some("104920928302302"),
    contractObjectType = Some("ZVPD"),
    postingDate = Some(LocalDate.of(2026, 10, 1)),
    issueDate = Some(LocalDate.of(2026, 10, 1)),
    documentTotalAmount = Some(BigDecimal("100.0")),
    documentClearedAmount = Some(BigDecimal("0.0")),
    documentOutstandingAmount = Some(BigDecimal("100.0")),
    documentInterestTotals = None,
    documentPenaltyTotals = None,
    lineItemDetails = Some(Seq(LineItemDetails(
      itemNumber = Some("0001"),
      subItemNumber = Some("003"),
      mainTransaction = Some("4060"),
      subTransaction = Some("3392"),
      chargeDescription = Some("VPD Return"),
      periodFromDate = Some(testPeriodFromDate),
      periodToDate = Some(LocalDate.of(2026, 12, 31)),
      periodKey = Some(testPeriodKey),
      netDueDate = Some(LocalDate.of(2026, 10, 1)),
      formBundleNumber = Some("125435934761"),
      statisticalKey = Some("1"),
      amount = Some(BigDecimal("100.0")),
      clearingDate = None,
      clearingReason = None,
      clearingDocument = None,
      outgoingPaymentMethod = Some("B"),
      ddCollectionInProgress = Some(true)
    )))
  )

  val testDocWithCleared: DocumentDetails = testDocWithOutstanding.copy(
    documentNumber = Some("187346702499"),
    chargeReferenceNumber = Some(testClearedChargeReference),
    documentClearedAmount = Some(BigDecimal("100.0")),
    documentOutstandingAmount = Some(BigDecimal("0.0")),
    lineItemDetails = Some(Seq(
      testDocWithOutstanding.lineItemDetails.get.head.copy(
        clearingDate = Some(LocalDate.of(2026, 10, 5))
      )
    ))
  )

  val testDocUnallocated: DocumentDetails = testDocWithOutstanding.copy(
    documentNumber = Some("187346702500"),
    chargeReferenceNumber = None,
    documentTotalAmount = Some(BigDecimal("50.0")),
    documentOutstandingAmount = None,
    documentClearedAmount = None,
    lineItemDetails = Some(Seq(
      testDocWithOutstanding.lineItemDetails.get.head.copy(mainTransaction = Some("0060"))
    ))
  )

  val testResponse: FinancialDataResponse = FinancialDataResponse(
    success = FinancialDataSuccess(
      processingDate = Instant.parse("2026-10-01T10:15:10Z"),
      financialData = Some(FinancialData(
        totalisation = Some(sampleTotalisation),
        documentDetails = Some(Seq(testDocWithOutstanding))
      ))
    )
  )

  def responseWith(docs: DocumentDetails*): FinancialDataResponse =
    testResponse.copy(
      success = testResponse.success.copy(
        financialData = testResponse.success.financialData.map(_.copy(documentDetails = Some(docs)))
      )
    )

  val testOutstandingPayment: OutstandingPayment = OutstandingPayment(
    chargeReference = Some(testOutstandingChargeReference),
    amountDue = BigDecimal("100.0"),
    dueDate = Some(LocalDate.of(2026, 10, 1)),
    status = PaymentStatus.Due,
    mainTransaction = MainTransactionType.Return,
    periodKey = testDocWithOutstanding.lineItemDetails.flatMap(_.headOption).flatMap(_.periodKey),
    periodFromDate = testDocWithOutstanding.lineItemDetails.flatMap(_.headOption).flatMap(_.periodFromDate)
  )
  
  val testPaymentOnAccount: PaymentOnAccount = PaymentOnAccount(
    amount = BigDecimal("50.0"),
    paymentDate = Some(LocalDate.of(2026, 10, 1))
  )
  
  val testClearedPayment: ClearedPayment = ClearedPayment(
    chargeReference = Some(testClearedChargeReference),
    amountPaid = BigDecimal("100.0"),
    clearedDate = Some(LocalDate.of(2026, 10, 5))
  )

  val testPaymentsResponse: PaymentsResponse = PaymentsResponse(
    outstanding = Seq(testOutstandingPayment),
    paymentOnAccount = Seq(testPaymentOnAccount),
    cleared = Seq(testClearedPayment),
    totalAccountBalance = sampleRegimeTotalisation.totalAccountBalance
  )

  // Transactions built from testDocWithOutstanding, testDocWithCleared and testDocUnallocated, with no view processing applied
  val testOutstandingReturnTransaction: Return = Return(
    chargeReference = testOutstandingChargeReference,
    outstandingAmount = BigDecimal("100.0"),
    clearedAmount = BigDecimal("0.0"),
    clearedDate = None,
    dueDate = LocalDate.of(2026, 10, 1),
    periodKey = testPeriodKey,
    periodFromDate = testPeriodFromDate
  )

  val testClearedReturnTransaction: Return = testOutstandingReturnTransaction.copy(
    chargeReference = testClearedChargeReference,
    outstandingAmount = BigDecimal("0.0"),
    clearedAmount = BigDecimal("100.0"),
    clearedDate = Some(LocalDate.of(2026, 10, 5))
  )

  val testPaymentOnAccountTransaction: PaymentOnAccountTransaction = PaymentOnAccountTransaction(
    chargeReference = None,
    outstandingAmount = BigDecimal("0"),
    clearedAmount = BigDecimal("0"),
    clearedDate = None,
    dueDate = Some(LocalDate.of(2026, 10, 1)),
    totalAmount = BigDecimal("50.0"),
    postingDate = Some(LocalDate.of(2026, 10, 1)),
    contractObjectType = Some("ZVPD")
  )

  val testTransactionsResponse: FinancialTransactionsResponse = FinancialTransactionsResponse(
    transactions = Seq(testOutstandingReturnTransaction, testPaymentOnAccountTransaction, testClearedReturnTransaction),
    totalAccountBalance = sampleRegimeTotalisation.totalAccountBalance
  )

  // Payment test data
  val testVapingDutyReference = "XE123456789012"
  val testAmountInPence: Long = 33500
  val testChargeReferenceNumber = "XE1234567890AB"
  val testReturnUrl = "https://tax.gov.uk/payment-ok?paymentId={PAYMENT_ID}"
  val testBackUrl = "https://tax.gov.uk/back?paymentId={PAYMENT_ID}"
  val testJourneyId = "test-journey-id-123"
  val testNextUrl = "https://www.tax.service.gov.uk/pay/test-journey-id-123/start"

  val testStartPaymentRequest: StartPaymentRequest = StartPaymentRequest(vapingDutyReference = testVapingDutyReference, amountInPence = testAmountInPence, chargeReferenceNumber = Some(testChargeReferenceNumber), returnUrl = testReturnUrl, backUrl = testBackUrl)

  val testStartPaymentResponse: StartPaymentResponse = StartPaymentResponse(
    journeyId = testJourneyId,
    nextUrl = testNextUrl
  )
}
