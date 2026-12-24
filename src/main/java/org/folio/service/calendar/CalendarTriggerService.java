package org.folio.service.calendar;

import java.time.DateTimeException;
import java.time.ZoneId;
import java.time.ZoneOffset;
import java.util.List;
import java.util.Map;
import java.util.UUID;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.folio.repository.CalendarUserRepository;
import org.folio.rest.jaxrs.model.CalendarMatch;
import org.folio.rest.jaxrs.model.CalendarMatchEvent;
import org.folio.rest.jaxrs.model.CalendarTriggerEvent;
import org.folio.rest.jaxrs.model.CalendarTriggerRule;

import io.vertx.core.Future;

/**
 * Finds the users a calendar trigger event from mod-notification-center asks for and publishes them as calendar
 * match events, one event per page of matches. Stateless: replaying a trigger publishes the same matches.
 *
 * <p>The target dates are days in the tenant's time zone, sent in the event's timeZone (UTC when it is missing),
 * because a user's expiration date is stored as an instant at the end of the picked day in that zone.
 *
 * <p>mod-users only picks active staff users: everyone except patron, system, shadow and DCB users, so users without
 * a type are picked too.
 */
public class CalendarTriggerService {

  private static final Logger log = LogManager.getLogger(CalendarTriggerService.class);

  public static final String MODULE_NAME = "mod-users";
  static final String USER_EXPIRATION_DATE = "UserExpirationDate";
  static final String USER_ENTITY_TYPE = "user";
  private static final String FIRST_ID = "00000000-0000-0000-0000-000000000000";

  private final CalendarMatchProducer producer;
  private final int chunkSize;

  public CalendarTriggerService(CalendarMatchProducer producer, int chunkSize) {
    if (chunkSize < 1) {
      throw new IllegalArgumentException("Calendar match chunk size must be positive, got: " + chunkSize);
    }
    this.producer = producer;
    this.chunkSize = chunkSize;
  }

  /**
   * Publishes the matches of every rule of the event, one rule after another.
   *
   * @param event        the calendar trigger event
   * @param repository   the user repository of the event's tenant
   * @param okapiHeaders the okapi headers of the event
   * @return future with the number of published matches, failed when a query or a send failed
   */
  public Future<Integer> processTrigger(CalendarTriggerEvent event, CalendarUserRepository repository,
                                        Map<String, String> okapiHeaders) {
    log.info("processTrigger:: Processing trigger event with id: '{}', businessDate: '{}', timeZone: '{}', rules: {}",
      event.getId(), event.getBusinessDate(), event.getTimeZone(), event.getRules().size());
    final ZoneId zone;
    try {
      zone = zoneOf(event);
    } catch (DateTimeException e) {
      log.error("processTrigger:: Trigger event with id: '{}' has an invalid timeZone: '{}'",
        event.getId(), event.getTimeZone(), e);
      return Future.failedFuture(e);
    }
    Future<Integer> result = Future.succeededFuture(0);
    for (var rule : event.getRules()) {
      result = result.compose(total -> processRule(event, rule, zone, repository, okapiHeaders)
        .map(count -> total + count));
    }
    return result
      .onSuccess(total -> log.info("processTrigger:: Trigger event with id: '{}' processed, {} matches published",
        event.getId(), total))
      .onFailure(t -> log.error("processTrigger:: Failed to process trigger event with id: '{}'", event.getId(), t));
  }

  private Future<Integer> processRule(CalendarTriggerEvent event, CalendarTriggerRule rule, ZoneId zone,
                                      CalendarUserRepository repository, Map<String, String> okapiHeaders) {
    if (!USER_EXPIRATION_DATE.equals(rule.getIntent())) {
      log.warn("processRule:: Intent '{}' of trigger event with id: '{}' is not supported, skipping it",
        rule.getIntent(), event.getId());
      return Future.succeededFuture(0);
    }
    if (rule.getTargetDates() == null || rule.getTargetDates().isEmpty()) {
      return Future.succeededFuture(0);
    }
    return publishPages(event, rule, zone, FIRST_ID, 0, repository, okapiHeaders);
  }

  private Future<Integer> publishPages(CalendarTriggerEvent event, CalendarTriggerRule rule, ZoneId zone,
                                       String afterId, int published, CalendarUserRepository repository,
                                       Map<String, String> okapiHeaders) {
    return repository.getStaffUsersByExpirationDate(rule.getTargetDates(), zone, afterId, chunkSize)
      .compose(page -> {
        if (page.isEmpty()) {
          return Future.succeededFuture(published);
        }
        page.forEach(match -> match.withIntent(rule.getIntent()).withEntityType(USER_ENTITY_TYPE));
        return producer.sendMatchEvent(matchEvent(event, page), okapiHeaders)
          .compose(v -> page.size() < chunkSize
            ? Future.succeededFuture(published + page.size())
            : publishPages(event, rule, zone, page.getLast().getRecordId(), published + page.size(), repository,
              okapiHeaders));
      });
  }

  private static ZoneId zoneOf(CalendarTriggerEvent event) {
    return event.getTimeZone() == null ? ZoneOffset.UTC : ZoneId.of(event.getTimeZone());
  }

  private static CalendarMatchEvent matchEvent(CalendarTriggerEvent event, List<CalendarMatch> matches) {
    return new CalendarMatchEvent()
      .withId(UUID.randomUUID().toString())
      .withTriggerEventId(event.getId())
      .withTenant(event.getTenant())
      .withSourceModule(MODULE_NAME)
      .withBusinessDate(event.getBusinessDate())
      .withMatches(matches);
  }

}
