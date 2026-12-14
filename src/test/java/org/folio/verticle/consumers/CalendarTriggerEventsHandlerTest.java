package org.folio.verticle.consumers;

import static org.folio.verticle.consumers.CalendarTriggerEventsHandler.TARGET_MODULE_HEADER;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.List;

import org.folio.service.calendar.CalendarTriggerService;
import org.folio.support.tags.UnitTest;
import org.junit.jupiter.api.Test;

import io.vertx.core.Vertx;
import io.vertx.kafka.client.consumer.KafkaConsumerRecord;
import io.vertx.kafka.client.producer.KafkaHeader;

@UnitTest
class CalendarTriggerEventsHandlerTest {

  private final CalendarTriggerService service = mock(CalendarTriggerService.class);
  private final CalendarTriggerEventsHandler handler = new CalendarTriggerEventsHandler(mock(Vertx.class), service);

  @Test
  void skipsTriggerForAnotherModule() {
    var kafkaRecord = kafkaRecord("mod-invoice-storage", "not even json");

    var result = handler.handle(kafkaRecord);

    assertEquals("key", result.result());
    verify(service, never()).processTrigger(any(), any(), any());
  }

  @Test
  void skipsTriggerWithoutTargetModule() {
    var kafkaRecord = kafkaRecord(null, "{}");

    var result = handler.handle(kafkaRecord);

    assertTrue(result.succeeded());
    verify(service, never()).processTrigger(any(), any(), any());
  }

  @Test
  void failsOnMalformedTrigger() {
    var kafkaRecord = kafkaRecord("mod-users", "not json");

    var result = handler.handle(kafkaRecord);

    assertTrue(result.failed());
    verify(service, never()).processTrigger(any(), any(), any());
  }

  @SuppressWarnings("unchecked")
  private static KafkaConsumerRecord<String, String> kafkaRecord(String targetModule, String value) {
    KafkaConsumerRecord<String, String> kafkaRecord = mock(KafkaConsumerRecord.class);
    var headers = targetModule == null
      ? List.of(KafkaHeader.header("x-okapi-tenant", "diku"))
      : List.of(KafkaHeader.header("x-okapi-tenant", "diku"), KafkaHeader.header(TARGET_MODULE_HEADER, targetModule));
    when(kafkaRecord.headers()).thenReturn(headers);
    when(kafkaRecord.key()).thenReturn("key");
    when(kafkaRecord.value()).thenReturn(value);
    when(kafkaRecord.topic()).thenReturn("folio.Default.diku.NOTIFICATION_CALENDAR_TRIGGER");
    return kafkaRecord;
  }

}
