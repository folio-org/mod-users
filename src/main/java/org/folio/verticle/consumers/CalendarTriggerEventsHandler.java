package org.folio.verticle.consumers;

import static org.folio.service.calendar.CalendarTriggerService.MODULE_NAME;

import java.util.Map;
import java.util.TreeMap;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.folio.kafka.AsyncRecordHandler;
import org.folio.kafka.KafkaHeaderUtils;
import org.folio.repository.CalendarUserRepository;
import org.folio.rest.jaxrs.model.CalendarTriggerEvent;
import org.folio.rest.persist.PostgresClient;
import org.folio.rest.tools.utils.TenantTool;
import org.folio.service.calendar.CalendarTriggerService;

import io.vertx.core.Future;
import io.vertx.core.Vertx;
import io.vertx.core.json.Json;
import io.vertx.kafka.client.consumer.KafkaConsumerRecord;

/**
 * Handles the calendar trigger events mod-notification-center publishes to
 * {@code {env}.Default.{tenant}.NOTIFICATION_CALENDAR_TRIGGER} and processes the ones addressed to mod-users.
 * The wrapper commits the offset when the handler completes, whether it succeeded or failed; a failed trigger is
 * logged and does not block the next ones.
 */
public class CalendarTriggerEventsHandler implements AsyncRecordHandler<String, String> {

  private static final Logger log = LogManager.getLogger(CalendarTriggerEventsHandler.class);

  static final String TARGET_MODULE_HEADER = "x-folio-target-module";

  private final Vertx vertx;
  private final CalendarTriggerService calendarTriggerService;

  public CalendarTriggerEventsHandler(Vertx vertx, CalendarTriggerService calendarTriggerService) {
    this.vertx = vertx;
    this.calendarTriggerService = calendarTriggerService;
  }

  @Override
  public Future<String> handle(KafkaConsumerRecord<String, String> kafkaRecord) {
    Map<String, String> headers = new TreeMap<>(String.CASE_INSENSITIVE_ORDER);
    headers.putAll(KafkaHeaderUtils.kafkaHeadersToMap(kafkaRecord.headers()));
    var targetModule = headers.get(TARGET_MODULE_HEADER);
    if (!MODULE_NAME.equals(targetModule)) {
      log.debug("handle:: Skipping trigger event for module: '{}' from topic: '{}'", targetModule, kafkaRecord.topic());
      return Future.succeededFuture(kafkaRecord.key());
    }
    try {
      var event = Json.decodeValue(kafkaRecord.value(), CalendarTriggerEvent.class);
      var tenantId = TenantTool.tenantId(headers);
      var repository = new CalendarUserRepository(PostgresClient.getInstance(vertx, tenantId), tenantId);
      return calendarTriggerService.processTrigger(event, repository, headers)
        .map(kafkaRecord.key());
    } catch (Exception e) {
      log.error("handle:: Failed to process trigger event from topic: '{}', offset: {}",
        kafkaRecord.topic(), kafkaRecord.offset(), e);
      return Future.failedFuture(e);
    }
  }

}
