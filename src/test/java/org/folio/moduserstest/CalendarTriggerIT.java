package org.folio.moduserstest;

import static java.util.concurrent.TimeUnit.SECONDS;
import static org.folio.extensions.KafkaContainerExtension.createTopics;
import static org.folio.extensions.KafkaContainerExtension.getTopicName;
import static org.folio.support.TestConstants.TENANT_NAME;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.containsInAnyOrder;
import static org.hamcrest.Matchers.empty;
import static org.hamcrest.Matchers.everyItem;
import static org.hamcrest.Matchers.hasSize;
import static org.hamcrest.Matchers.is;
import static org.hamcrest.Matchers.lessThanOrEqualTo;

import java.time.ZoneOffset;
import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.stream.Collectors;

import org.folio.support.User;
import org.folio.support.http.UsersClient;
import org.folio.support.kafka.FakeKafkaConsumer;
import org.folio.support.kafka.TestKafkaProducer;
import org.folio.support.tags.IntegrationTest;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import io.vertx.core.Vertx;
import io.vertx.core.json.JsonArray;
import io.vertx.core.json.JsonObject;
import io.vertx.junit5.Timeout;
import io.vertx.junit5.VertxTestContext;
import io.vertx.kafka.client.consumer.KafkaConsumerRecord;

@IntegrationTest
@Timeout(value = 60, timeUnit = SECONDS)
class CalendarTriggerIT extends AbstractRestTest {

  private static final String TRIGGER_TOPIC = "NOTIFICATION_CALENDAR_TRIGGER";
  private static final String MATCH_TOPIC = "NOTIFICATION_CALENDAR_MATCH";
  private static final String CHUNK_SIZE_PROPERTY = "CALENDAR_MATCH_CHUNK_SIZE";
  private static final int CHUNK_SIZE = 2;
  private static final String TARGET_DATE_1 = "2027-01-15";
  private static final String TARGET_DATE_2 = "2027-01-22";
  private static final String OTHER_DATE = "2027-01-16";

  private static UsersClient usersClient;
  private static TestKafkaProducer kafkaProducer;
  private static FakeKafkaConsumer kafkaConsumer;

  @BeforeAll
  static void beforeAll(Vertx vertx, VertxTestContext context) {
    System.setProperty(CHUNK_SIZE_PROPERTY, Integer.toString(CHUNK_SIZE));
    createTopics(List.of(getTopicName(TENANT_NAME, TRIGGER_TOPIC), matchTopicName()));
    AbstractRestTest.beforeAll(vertx, context, false);
    usersClient = new UsersClient(okapiUrl, okapiHeaders);
    kafkaProducer = new TestKafkaProducer();
    kafkaConsumer = new FakeKafkaConsumer().consume(vertx, matchTopicName());
  }

  @AfterAll
  static void tearDown() {
    System.clearProperty(CHUNK_SIZE_PROPERTY);
    kafkaProducer.close();
    kafkaConsumer.closeAsync();
  }

  @BeforeEach
  void beforeEach() {
    usersClient.deleteAllUsers();
    kafkaConsumer.removeAllEvents();
  }

  @Test
  void publishesActiveStaffUsersExpiringOnTargetDates_inChunks() {
    var first = createUser("staff-1", "staff", true, TARGET_DATE_1);
    var second = createUser("staff-2", "staff", true, TARGET_DATE_2);
    var third = createUser("staff-3", "staff", true, TARGET_DATE_2);
    createUser("staff-inactive", "staff", false, TARGET_DATE_1);
    createUser("staff-other-date", "staff", true, OTHER_DATE);
    createUser("staff-no-expiration", "staff", true, null);
    createUser("patron-1", "patron", true, TARGET_DATE_1);
    createUser("system-1", "system", true, TARGET_DATE_1);
    createUser("shadow-1", "shadow", true, TARGET_DATE_1);
    createUser("dcb-1", "dcb", true, TARGET_DATE_1);
    var triggerId = UUID.randomUUID().toString();

    sendTrigger(triggerId, "mod-users", "UserExpirationDate");

    awaitUntilAsserted(() -> assertThat(matches(triggerId), hasSize(3)));
    var events = matchEvents(triggerId);
    assertThat(events, hasSize(2));
    events.forEach(event -> {
      assertThat(event.value().getJsonArray("matches").size(), lessThanOrEqualTo(CHUNK_SIZE));
      assertThat(event.value().getString("sourceModule"), is("mod-users"));
      assertThat(event.value().getString("tenant"), is(TENANT_NAME));
      assertThat(event.value().getString("businessDate"), is(TARGET_DATE_1));
      assertThat(header(event, "x-folio-source-module"), is("mod-users"));
    });
    var matches = matches(triggerId);
    assertThat(matches.stream().map(m -> m.getString("recordId")).toList(),
      containsInAnyOrder(first.getId(), second.getId(), third.getId()));
    assertThat(matches.stream().map(m -> m.getString("intent")).toList(), everyItem(is("UserExpirationDate")));
    assertThat(matches.stream().map(m -> m.getString("entityType")).toList(), everyItem(is("user")));
    var expected = Map.of(first.getId(), first, second.getId(), second, third.getId(), third);
    matches.forEach(match -> {
      var user = expected.get(match.getString("recordId"));
      assertThat(match.getJsonArray("assigneeUserIds"), is(new JsonArray().add(user.getId())));
      assertThat(match.getJsonObject("identifiers"), is(new JsonObject().put("username", user.getUsername())));
      assertThat(match.getString("targetDate"), is(user.getExpirationDate().toLocalDate().toString()));
      assertThat(match.containsKey("createdByUserId"), is(false));
    });
  }

  @Test
  void publishesActiveUsersWithoutType() {
    // the type is optional outside of ECS: ui-users may save it as an empty string or leave it out
    var missingType = createUser("no-type", null, true, TARGET_DATE_1);
    var emptyType = createUser("empty-type", "", true, TARGET_DATE_1);
    createUser("no-type-inactive", null, false, TARGET_DATE_1);
    createUser("empty-type-inactive", "", false, TARGET_DATE_1);
    createUser("no-type-other-date", null, true, OTHER_DATE);
    createUser("patron-1", "patron", true, TARGET_DATE_1);
    createUser("patron-upper-case", "Patron", true, TARGET_DATE_1);
    var triggerId = UUID.randomUUID().toString();

    sendTrigger(triggerId, "mod-users", "UserExpirationDate");

    awaitUntilAsserted(() -> assertThat(matches(triggerId), hasSize(2)));
    assertThat(matches(triggerId).stream().map(m -> m.getString("recordId")).toList(),
      containsInAnyOrder(missingType.getId(), emptyType.getId()));
  }

  @Test
  void matchesTargetDatesAsDaysInTenantTimeZone() {
    // ui-users stores the end of the picked day in the tenant's time zone, as UTC
    var endOfJan15InNewYork = createUserExpiringAt("ny-end-of-day", "2027-01-16T04:59:59.999Z");
    var startOfJan15InNewYork = createUserExpiringAt("ny-start-of-day", "2027-01-15T05:00:00.000Z");
    createUserExpiringAt("ny-end-of-jan-14", "2027-01-15T04:59:59.999Z");
    createUserExpiringAt("ny-start-of-jan-16", "2027-01-16T05:00:00.000Z");
    var triggerId = UUID.randomUUID().toString();

    sendTrigger(triggerId, "mod-users", "UserExpirationDate", "America/New_York");

    awaitUntilAsserted(() -> assertThat(matches(triggerId), hasSize(2)));
    var targetDates = matches(triggerId).stream()
      .collect(Collectors.toMap(m -> m.getString("recordId"), m -> m.getString("targetDate")));
    assertThat(targetDates, is(Map.of(endOfJan15InNewYork.getId(), TARGET_DATE_1,
      startOfJan15InNewYork.getId(), TARGET_DATE_1)));
  }

  @Test
  void matchesEndOfDayInTimeZoneEastOfUtc() {
    var endOfJan15InKyiv = createUserExpiringAt("kyiv-end-of-day", "2027-01-15T21:59:59.999Z");
    createUserExpiringAt("kyiv-start-of-jan-16", "2027-01-15T22:00:00.000Z");
    var triggerId = UUID.randomUUID().toString();

    sendTrigger(triggerId, "mod-users", "UserExpirationDate", "Europe/Kyiv");

    awaitUntilAsserted(() -> assertThat(matches(triggerId), hasSize(1)));
    assertThat(matches(triggerId).getFirst().getString("recordId"), is(endOfJan15InKyiv.getId()));
    assertThat(matches(triggerId).getFirst().getString("targetDate"), is(TARGET_DATE_1));
  }

  @Test
  void replayedTriggerPublishesSameMatches() {
    var first = createUser("staff-1", "staff", true, TARGET_DATE_1);
    var second = createUser("staff-2", "staff", true, TARGET_DATE_2);
    var triggerId = UUID.randomUUID().toString();

    sendTrigger(triggerId, "mod-users", "UserExpirationDate");
    awaitUntilAsserted(() -> assertThat(matches(triggerId), hasSize(2)));
    sendTrigger(triggerId, "mod-users", "UserExpirationDate");

    awaitUntilAsserted(() -> assertThat(matches(triggerId), hasSize(4)));
    assertThat(matches(triggerId).stream().map(m -> m.getString("recordId")).toList(),
      containsInAnyOrder(first.getId(), second.getId(), first.getId(), second.getId()));
  }

  @Test
  void ignoresTriggerForAnotherModuleAndUnsupportedIntent() {
    createUser("staff-1", "staff", true, TARGET_DATE_1);
    var otherModuleTriggerId = UUID.randomUUID().toString();
    var otherIntentTriggerId = UUID.randomUUID().toString();
    var triggerId = UUID.randomUUID().toString();

    sendTrigger(otherModuleTriggerId, "mod-invoice-storage", "UserExpirationDate");
    sendTrigger(otherIntentTriggerId, "mod-users", "InvoicePaymentDue");
    sendTrigger(triggerId, "mod-users", "UserExpirationDate");

    // the triggers are consumed in order, so once the last one is processed the earlier ones are done too
    awaitUntilAsserted(() -> assertThat(matches(triggerId), hasSize(1)));
    assertThat(matchEvents(otherModuleTriggerId), empty());
    assertThat(matchEvents(otherIntentTriggerId), empty());
  }

  private static User createUser(String username, String type, boolean active, String expirationDate) {
    var builder = User.builder()
      .username(username + "-" + UUID.randomUUID())
      .type(type)
      .active(active);
    if (expirationDate != null) {
      builder.expirationDate(ZonedDateTime.parse(expirationDate + "T12:00:00Z").withZoneSameInstant(ZoneOffset.UTC));
    }
    return usersClient.createUser(builder.build());
  }

  private static User createUserExpiringAt(String username, String expirationInstant) {
    return usersClient.createUser(User.builder()
      .username(username + "-" + UUID.randomUUID())
      .type("staff")
      .active(true)
      .expirationDate(ZonedDateTime.parse(expirationInstant))
      .build());
  }

  private static void sendTrigger(String triggerId, String targetModule, String intent) {
    sendTrigger(triggerId, targetModule, intent, "UTC");
  }

  private static void sendTrigger(String triggerId, String targetModule, String intent, String timeZone) {
    var event = new JsonObject()
      .put("id", triggerId)
      .put("tenant", TENANT_NAME)
      .put("targetModule", targetModule)
      .put("businessDate", TARGET_DATE_1)
      .put("timeZone", timeZone)
      .put("rules", new JsonArray().add(new JsonObject()
        .put("intent", intent)
        .put("targetDates", new JsonArray().add(TARGET_DATE_1).add(TARGET_DATE_2))));
    kafkaProducer.sendEvent(TENANT_NAME, TRIGGER_TOPIC, targetModule, event.encode(),
      Map.of("x-folio-target-module", targetModule));
  }

  private static List<KafkaConsumerRecord<String, JsonObject>> matchEvents(String triggerId) {
    return kafkaConsumer.getAllEvents(matchTopicName()).stream()
      .filter(event -> triggerId.equals(event.value().getString("triggerEventId")))
      .toList();
  }

  private static List<JsonObject> matches(String triggerId) {
    var matches = new ArrayList<JsonObject>();
    matchEvents(triggerId).forEach(event -> event.value().getJsonArray("matches")
      .forEach(match -> matches.add((JsonObject) match)));
    return matches;
  }

  private static String header(KafkaConsumerRecord<String, JsonObject> event, String name) {
    return event.headers().stream()
      .filter(header -> header.key().equalsIgnoreCase(name))
      .map(header -> header.value().toString())
      .findFirst()
      .orElse(null);
  }

  private static String matchTopicName() {
    return getTopicName(TENANT_NAME, MATCH_TOPIC);
  }

}
