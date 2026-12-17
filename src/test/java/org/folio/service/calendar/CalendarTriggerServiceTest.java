package org.folio.service.calendar;

import static org.folio.service.calendar.CalendarTriggerService.MODULE_NAME;
import static org.folio.service.calendar.CalendarTriggerService.USER_ENTITY_TYPE;
import static org.folio.service.calendar.CalendarTriggerService.USER_EXPIRATION_DATE;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.time.ZoneId;
import java.time.ZoneOffset;
import java.util.List;
import java.util.Map;
import java.util.UUID;

import org.folio.repository.CalendarUserRepository;
import org.folio.rest.jaxrs.model.CalendarMatch;
import org.folio.rest.jaxrs.model.CalendarMatchEvent;
import org.folio.rest.jaxrs.model.CalendarTriggerEvent;
import org.folio.rest.jaxrs.model.CalendarTriggerRule;
import org.folio.support.tags.UnitTest;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import io.vertx.core.Future;

@UnitTest
class CalendarTriggerServiceTest {

  private static final int CHUNK_SIZE = 2;
  private static final String FIRST_ID = "00000000-0000-0000-0000-000000000000";
  private static final List<String> TARGET_DATES = List.of("2026-12-10", "2026-12-17");

  private final CalendarUserRepository repository = mock(CalendarUserRepository.class);
  private final CalendarMatchProducer producer = mock(CalendarMatchProducer.class);
  private final Map<String, String> okapiHeaders = Map.of("x-okapi-tenant", "diku");
  private final CalendarTriggerService service = new CalendarTriggerService(producer, CHUNK_SIZE);

  @Test
  void publishesOneMatchEventPerPage() {
    var first = match("2026-12-10");
    var second = match("2026-12-17");
    var third = match("2026-12-17");
    when(repository.getStaffUsersByExpirationDate(TARGET_DATES, ZoneOffset.UTC, FIRST_ID, CHUNK_SIZE))
      .thenReturn(Future.succeededFuture(List.of(first, second)));
    when(repository.getStaffUsersByExpirationDate(TARGET_DATES, ZoneOffset.UTC, second.getRecordId(), CHUNK_SIZE))
      .thenReturn(Future.succeededFuture(List.of(third)));
    when(producer.sendMatchEvent(any(), eq(okapiHeaders))).thenReturn(Future.succeededFuture());
    var event = triggerEvent(rule(USER_EXPIRATION_DATE, TARGET_DATES));

    var result = service.processTrigger(event, repository, okapiHeaders);

    assertEquals(3, result.result());
    var captor = ArgumentCaptor.forClass(CalendarMatchEvent.class);
    verify(producer, times(2)).sendMatchEvent(captor.capture(), eq(okapiHeaders));
    var sent = captor.getAllValues();
    assertEquals(List.of(first, second), sent.get(0).getMatches());
    assertEquals(List.of(third), sent.get(1).getMatches());
    sent.forEach(matchEvent -> {
      assertEquals(event.getId(), matchEvent.getTriggerEventId());
      assertEquals("diku", matchEvent.getTenant());
      assertEquals(MODULE_NAME, matchEvent.getSourceModule());
      assertEquals(event.getBusinessDate(), matchEvent.getBusinessDate());
      matchEvent.getMatches().forEach(match -> {
        assertEquals(USER_EXPIRATION_DATE, match.getIntent());
        assertEquals(USER_ENTITY_TYPE, match.getEntityType());
      });
    });
  }

  @Test
  void stopsAtEmptyPage_whenLastPageIsFull() {
    var first = match("2026-12-10");
    var second = match("2026-12-10");
    when(repository.getStaffUsersByExpirationDate(TARGET_DATES, ZoneOffset.UTC, FIRST_ID, CHUNK_SIZE))
      .thenReturn(Future.succeededFuture(List.of(first, second)));
    when(repository.getStaffUsersByExpirationDate(TARGET_DATES, ZoneOffset.UTC, second.getRecordId(), CHUNK_SIZE))
      .thenReturn(Future.succeededFuture(List.of()));
    when(producer.sendMatchEvent(any(), eq(okapiHeaders))).thenReturn(Future.succeededFuture());

    var result = service.processTrigger(triggerEvent(rule(USER_EXPIRATION_DATE, TARGET_DATES)), repository,
      okapiHeaders);

    assertEquals(2, result.result());
    verify(producer, times(1)).sendMatchEvent(any(), any());
  }

  @Test
  void publishesNothing_whenNoUserMatches() {
    when(repository.getStaffUsersByExpirationDate(TARGET_DATES, ZoneOffset.UTC, FIRST_ID, CHUNK_SIZE))
      .thenReturn(Future.succeededFuture(List.of()));

    var result = service.processTrigger(triggerEvent(rule(USER_EXPIRATION_DATE, TARGET_DATES)), repository,
      okapiHeaders);

    assertEquals(0, result.result());
    verify(producer, never()).sendMatchEvent(any(), any());
  }

  @Test
  void skipsUnsupportedIntentAndRuleWithoutDates() {
    var event = triggerEvent(rule("InvoicePaymentDue", TARGET_DATES), rule(USER_EXPIRATION_DATE, List.of()));

    var result = service.processTrigger(event, repository, okapiHeaders);

    assertEquals(0, result.result());
    verify(repository, never()).getStaffUsersByExpirationDate(any(), any(), anyString(), anyInt());
    verify(producer, never()).sendMatchEvent(any(), any());
  }

  @Test
  void failsAndStops_whenMatchEventIsNotSent() {
    var first = match("2026-12-10");
    var second = match("2026-12-10");
    when(repository.getStaffUsersByExpirationDate(TARGET_DATES, ZoneOffset.UTC, FIRST_ID, CHUNK_SIZE))
      .thenReturn(Future.succeededFuture(List.of(first, second)));
    when(producer.sendMatchEvent(any(), eq(okapiHeaders)))
      .thenReturn(Future.failedFuture(new IllegalStateException("broker down")));

    var result = service.processTrigger(triggerEvent(rule(USER_EXPIRATION_DATE, TARGET_DATES)), repository,
      okapiHeaders);

    assertTrue(result.failed());
    verify(repository, times(1)).getStaffUsersByExpirationDate(any(), any(), anyString(), anyInt());
  }

  @Test
  void fails_whenQueryFails() {
    when(repository.getStaffUsersByExpirationDate(TARGET_DATES, ZoneOffset.UTC, FIRST_ID, CHUNK_SIZE))
      .thenReturn(Future.failedFuture(new IllegalStateException("db down")));

    var result = service.processTrigger(triggerEvent(rule(USER_EXPIRATION_DATE, TARGET_DATES)), repository,
      okapiHeaders);

    assertTrue(result.failed());
    verify(producer, never()).sendMatchEvent(any(), any());
  }

  @Test
  void queriesInTriggerTimeZone() {
    var zone = ZoneId.of("America/New_York");
    when(repository.getStaffUsersByExpirationDate(TARGET_DATES, zone, FIRST_ID, CHUNK_SIZE))
      .thenReturn(Future.succeededFuture(List.of()));
    var event = triggerEvent(rule(USER_EXPIRATION_DATE, TARGET_DATES)).withTimeZone("America/New_York");

    var result = service.processTrigger(event, repository, okapiHeaders);

    assertEquals(0, result.result());
    verify(repository).getStaffUsersByExpirationDate(TARGET_DATES, zone, FIRST_ID, CHUNK_SIZE);
  }

  @Test
  void fails_whenTimeZoneIsInvalid() {
    var event = triggerEvent(rule(USER_EXPIRATION_DATE, TARGET_DATES)).withTimeZone("Mars/Olympus_Mons");

    var result = service.processTrigger(event, repository, okapiHeaders);

    assertTrue(result.failed());
    verify(repository, never()).getStaffUsersByExpirationDate(any(), any(), anyString(), anyInt());
    verify(producer, never()).sendMatchEvent(any(), any());
  }

  @Test
  void rejectsNonPositiveChunkSize() {
    assertThrows(IllegalArgumentException.class, () -> new CalendarTriggerService(producer, 0));
  }

  private static CalendarTriggerEvent triggerEvent(CalendarTriggerRule... rules) {
    return new CalendarTriggerEvent()
      .withId(UUID.randomUUID().toString())
      .withTenant("diku")
      .withTargetModule(MODULE_NAME)
      .withBusinessDate("2026-12-10")
      .withRules(List.of(rules));
  }

  private static CalendarTriggerRule rule(String intent, List<String> targetDates) {
    return new CalendarTriggerRule().withIntent(intent).withTargetDates(targetDates);
  }

  private static CalendarMatch match(String expirationDate) {
    var id = UUID.randomUUID().toString();
    return new CalendarMatch().withRecordId(id).withTargetDate(expirationDate).withAssigneeUserIds(List.of(id));
  }

}
