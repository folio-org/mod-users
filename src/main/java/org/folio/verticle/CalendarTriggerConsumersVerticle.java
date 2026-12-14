package org.folio.verticle;

import static org.folio.event.KafkaConfigSingleton.getPropertyValue;
import static org.folio.service.calendar.CalendarTriggerService.MODULE_NAME;

import java.util.UUID;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.folio.event.KafkaConfigSingleton;
import org.folio.kafka.GlobalLoadSensor;
import org.folio.kafka.KafkaConsumerWrapper;
import org.folio.kafka.KafkaTopicNameHelper;
import org.folio.rest.tools.utils.ModuleName;
import org.folio.service.calendar.CalendarMatchProducer;
import org.folio.service.calendar.CalendarTriggerService;
import org.folio.verticle.consumers.CalendarTriggerEventsHandler;

import io.vertx.core.AbstractVerticle;
import io.vertx.core.Promise;

/**
 * Consumes {@code {env}.Default.{tenant}.NOTIFICATION_CALENDAR_TRIGGER} (and {@code {env}.Default.ALL...} when
 * mod-notification-center publishes to a tenant collection topic).
 *
 * <p>All instances and all module versions share one consumer group, {@code NOTIFICATION_CALENDAR_TRIGGER.mod-users},
 * so each event is processed once and an upgrade continues from the committed offset instead of processing again
 * every trigger still kept in Kafka. The versioned module id is passed only for tenant entitlement filtering.
 */
public class CalendarTriggerConsumersVerticle extends AbstractVerticle {

  private static final Logger log = LogManager.getLogger(CalendarTriggerConsumersVerticle.class);

  public static final String CALENDAR_TRIGGER_TOPIC = "NOTIFICATION_CALENDAR_TRIGGER";
  public static final String CHUNK_SIZE_PROPERTY = "CALENDAR_MATCH_CHUNK_SIZE";
  private static final String DEFAULT_CHUNK_SIZE = "500";

  private KafkaConsumerWrapper<String, String> consumerWrapper;

  @Override
  public void start(Promise<Void> startPromise) {
    var kafkaConfig = KafkaConfigSingleton.INSTANCE.getKafkaConfig();
    var loadLimit = Integer.parseInt(getPropertyValue("users.kafka.UsersConsumer.loadLimit", "5"));
    var chunkSize = Integer.parseInt(getPropertyValue(CHUNK_SIZE_PROPERTY, DEFAULT_CHUNK_SIZE));
    var handler = new CalendarTriggerEventsHandler(vertx,
      new CalendarTriggerService(new CalendarMatchProducer(vertx, kafkaConfig), chunkSize));
    var subscriptionDefinition = KafkaTopicNameHelper.createSubscriptionDefinition(kafkaConfig.getEnvId(),
      KafkaTopicNameHelper.getDefaultNameSpace(), CALENDAR_TRIGGER_TOPIC);

    consumerWrapper = KafkaConsumerWrapper.<String, String>builder()
      .context(context)
      .vertx(vertx)
      .kafkaConfig(kafkaConfig)
      .loadLimit(loadLimit)
      .globalLoadSensor(new GlobalLoadSensor())
      .subscriptionDefinition(subscriptionDefinition)
      .groupInstanceId(MODULE_NAME + "-" + getClass().getSimpleName() + "-" + UUID.randomUUID())
      .build();

    consumerWrapper.start(handler, MODULE_NAME, MODULE_NAME + "-" + ModuleName.getModuleVersion())
      .onSuccess(v -> log.info("start:: CalendarTriggerConsumersVerticle started, subscription pattern: '{}'",
        subscriptionDefinition.getSubscriptionPattern()))
      .onFailure(t -> log.error("start:: Failed to start CalendarTriggerConsumersVerticle", t))
      .onComplete(startPromise);
  }

  @Override
  public void stop(Promise<Void> stopPromise) {
    if (consumerWrapper == null) {
      stopPromise.complete();
      return;
    }
    consumerWrapper.stop().onComplete(stopPromise);
  }
}
