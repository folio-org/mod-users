package org.folio.service.calendar;

import java.util.Map;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.folio.kafka.KafkaConfig;
import org.folio.kafka.KafkaTopicNameHelper;
import org.folio.kafka.services.KafkaProducerRecordBuilder;
import org.folio.rest.jaxrs.model.CalendarMatchEvent;

import io.vertx.core.Future;
import io.vertx.core.Vertx;
import io.vertx.kafka.client.producer.KafkaProducer;
import io.vertx.kafka.client.producer.KafkaProducerRecord;

/**
 * Publishes calendar match events to {@code {env}.Default.{tenant}.NOTIFICATION_CALENDAR_MATCH}.
 */
public class CalendarMatchProducer {

  private static final Logger log = LogManager.getLogger(CalendarMatchProducer.class);

  public static final String CALENDAR_MATCH_TOPIC = "NOTIFICATION_CALENDAR_MATCH";
  static final String SOURCE_MODULE_HEADER = "x-folio-source-module";

  private final Vertx vertx;
  private final KafkaConfig kafkaConfig;

  public CalendarMatchProducer(Vertx vertx, KafkaConfig kafkaConfig) {
    this.vertx = vertx;
    this.kafkaConfig = kafkaConfig;
  }

  /**
   * Sends a calendar match event, keyed by the source module.
   *
   * @param event        the match event
   * @param okapiHeaders the okapi headers of the trigger event
   * @return succeeded future once the broker acknowledged the event, failed future in another case
   */
  public Future<Void> sendMatchEvent(CalendarMatchEvent event, Map<String, String> okapiHeaders) {
    var topicName = KafkaTopicNameHelper.formatTopicName(kafkaConfig.getEnvId(),
      KafkaTopicNameHelper.getDefaultNameSpace(), event.getTenant(), CALENDAR_MATCH_TOPIC);
    KafkaProducerRecord<String, String> kafkaProducerRecord =
      new KafkaProducerRecordBuilder<String, Object>(event.getTenant())
        .key(event.getSourceModule())
        .value(event)
        .topic(topicName)
        .propagateOkapiHeaders(okapiHeaders)
        .header(SOURCE_MODULE_HEADER, event.getSourceModule())
        .build();
    KafkaProducer<String, String> producer = KafkaProducer.createShared(vertx, CALENDAR_MATCH_TOPIC + "_Producer",
      kafkaConfig.getProducerProps());
    return producer.send(kafkaProducerRecord)
      .onComplete(reply -> producer.end().onComplete(v -> producer.close()))
      .<Void>mapEmpty()
      .onSuccess(v -> log.info("sendMatchEvent:: Event with id: '{}' and {} matches has been sent to kafka topic '{}'",
        event.getId(), event.getMatches().size(), topicName))
      .onFailure(t -> log.error("sendMatchEvent:: Failed to send event with id: '{}' for trigger event: '{}' "
        + "to kafka topic '{}'", event.getId(), event.getTriggerEventId(), topicName, t));
  }

}
