package org.folio.repository;

import static org.folio.repository.UserRepository.USER_TABLE;

import java.time.LocalDate;
import java.time.OffsetDateTime;
import java.time.ZoneId;
import java.time.ZoneOffset;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
import java.util.stream.Stream;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.folio.domain.UserType;
import org.folio.rest.jaxrs.model.CalendarMatch;
import org.folio.rest.jaxrs.model.CalendarMatchIdentifiers;
import org.folio.rest.persist.PostgresClient;

import io.vertx.core.Future;
import io.vertx.sqlclient.Row;
import io.vertx.sqlclient.Tuple;

/**
 * Finds the users a calendar trigger event asks for.
 *
 * <p>expirationDate is an instant: ui-users stores the end of the picked day in the tenant's time zone, e.g.
 * 2027-01-15 in America/New_York is stored as 2027-01-16T04:59:59.999+00:00. So a target date is matched as the
 * whole day in the tenant's time zone, not as the date part of the stored UTC value.
 */
public class CalendarUserRepository {

  private static final Logger log = LogManager.getLogger(CalendarUserRepository.class);

  static final String USERNAME = "username";

  // The format mod-users stores dates in, e.g. 2027-01-16T04:59:59.999+00:00
  private static final DateTimeFormatter STORED_FORMAT = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss.SSS'+00:00'");

  private static final String[] NOT_STAFF_TYPES =
    Stream.of(UserType.PATRON, UserType.SYSTEM, UserType.SHADOW, UserType.DCB)
      .map(UserType::getTypeName)
      .toArray(String[]::new);

  // The text bounds $1/$2 let the existing users_expirationdate_idx index, left(jsonb->>'expirationDate', 600),
  // narrow the rows; they are a day wider than the target days so a value stored with another offset is not
  // missed. Each day is then checked exactly as a timestamptz range [day_start, day_end).
  // Only active staff users are picked; the type may be missing or empty, hence the coalesce.
  private static final String SELECT_BY_EXPIRATION_DATE_SQL = """
    SELECT id, (jsonb->>'expirationDate')::timestamptz AS expiration_date, jsonb->>'username' AS username
    FROM %s.%s
    WHERE left(jsonb->>'expirationDate', 600) >= $1
      AND left(jsonb->>'expirationDate', 600) < $2
      AND EXISTS (SELECT 1 FROM unnest($3::timestamptz[], $4::timestamptz[]) AS day(day_start, day_end)
        WHERE (jsonb->>'expirationDate')::timestamptz >= day.day_start
          AND (jsonb->>'expirationDate')::timestamptz < day.day_end)
      AND lower(coalesce(jsonb->>'type', '')) <> ALL($5::text[])
      AND jsonb->>'active' = 'true'
      AND id > $6
    ORDER BY id
    LIMIT $7
    """;

  private final PostgresClient postgresClient;
  private final String tenantId;

  public CalendarUserRepository(PostgresClient postgresClient, String tenantId) {
    this.postgresClient = postgresClient;
    this.tenantId = tenantId;
  }

  /**
   * Returns a page of the active staff users whose expiration date, in the given time zone, is one of the given
   * dates, ordered by id. Users without a type count as staff.
   *
   * @param expirationDates the dates to match (YYYY-MM-DD), in the given time zone
   * @param zone            the tenant's time zone; the match's target date is the expiration date in it
   * @param afterId         id of the last user of the previous page
   * @param limit           page size
   * @return future with the matches, intent and entity type not set
   */
  public Future<List<CalendarMatch>> getStaffUsersByExpirationDate(List<String> expirationDates, ZoneId zone,
                                                                   String afterId, int limit) {
    log.debug("getStaffUsersByExpirationDate:: Fetching up to {} users after id: '{}' expiring on: {} in {}",
      limit, afterId, expirationDates, zone);
    var days = expirationDates.stream().map(LocalDate::parse).sorted().toList();
    var dayStarts = days.stream().map(day -> startOf(day, zone)).toArray(OffsetDateTime[]::new);
    var dayEnds = days.stream().map(day -> startOf(day.plusDays(1), zone)).toArray(OffsetDateTime[]::new);
    var lowerBound = STORED_FORMAT.format(dayStarts[0].minusDays(1));
    var upperBound = STORED_FORMAT.format(dayEnds[dayEnds.length - 1].plusDays(1));

    var sql = SELECT_BY_EXPIRATION_DATE_SQL.formatted(PostgresClient.convertToPsqlStandard(tenantId), USER_TABLE);
    var params = Tuple.of(lowerBound, upperBound, dayStarts, dayEnds, NOT_STAFF_TYPES,
      UUID.fromString(afterId), limit);
    return postgresClient.execute(sql, params)
      .map(rows -> {
        List<CalendarMatch> matches = new ArrayList<>(rows.size());
        rows.forEach(row -> matches.add(toMatch(row, zone)));
        return matches;
      })
      .onFailure(t -> log.error("getStaffUsersByExpirationDate:: Failed to fetch users expiring on: {} in {}",
        expirationDates, zone, t));
  }

  private static OffsetDateTime startOf(LocalDate day, ZoneId zone) {
    return day.atStartOfDay(zone).toOffsetDateTime().withOffsetSameInstant(ZoneOffset.UTC);
  }

  private static CalendarMatch toMatch(Row row, ZoneId zone) {
    var id = row.getUUID("id").toString();
    var identifiers = new CalendarMatchIdentifiers();
    var username = row.getString(USERNAME);
    if (username != null) {
      identifiers.withAdditionalProperty(USERNAME, username);
    }
    var targetDate = row.getOffsetDateTime("expiration_date").atZoneSameInstant(zone).toLocalDate();
    return new CalendarMatch()
      .withRecordId(id)
      .withTargetDate(targetDate.toString())
      .withAssigneeUserIds(List.of(id))
      .withIdentifiers(identifiers);
  }

}
