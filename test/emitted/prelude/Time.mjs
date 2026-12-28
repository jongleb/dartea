import * as Dartea_runtime from "./Dartea_runtime.mjs";
import * as Dartea_browser from "./Dartea_browser.mjs";
import * as Basics from "./Basics.mjs";
import * as Task from "./Task.mjs";
const Name = _0 => ({ TAG: "Name", _0: _0 });
const Offset = _0 => ({ TAG: "Offset", _0: _0 });
const Zone = (_0, _1) => ({ _0: _0, _1: _1 });
const Mon = "Mon";
const Tue = "Tue";
const Wed = "Wed";
const Thu = "Thu";
const Fri = "Fri";
const Sat = "Sat";
const Sun = "Sun";
const Posix = _0 => ({ _0: _0 });
const Jan = "Jan";
const Feb = "Feb";
const Mar = "Mar";
const Apr = "Apr";
const May = "May";
const Jun = "Jun";
const Jul = "Jul";
const Aug = "Aug";
const Sep = "Sep";
const Oct = "Oct";
const Nov = "Nov";
const Dec = "Dec";
const millisToPosix = eta1 => Posix(eta1);
const now = Task.map(millisToPosix, Dartea_browser.$$Time$now);
const posixToMillis = $p0 => {
  const millis = $p0._0;
  return millis;
};
const utc = Zone(0, 0);
const here = Task.map(offset => Zone(offset, 0), Dartea_browser.$$Time$offset);
const toAdjustedMinutesHelp = (defaultOffset, posixMinutes, eras) => {
  while (true) {
    if (eras === 0) {
      return posixMinutes + defaultOffset;
    } else {
      const era = eras.hd;
      const olderEras = eras.tl;
      if (era.start < posixMinutes) {
        return posixMinutes + era.offset;
      } else {
        const $s1 = defaultOffset;
        const $s2 = posixMinutes;
        const $s3 = olderEras;
        defaultOffset = $s1;
        posixMinutes = $s2;
        eras = $s3;
        continue;
      }
    }
  }
};
const toAdjustedMinutes = ($p0$1, time) => {
  const defaultOffset$1 = $p0$1._0;
  const eras$1 = $p0$1._1;
  let $s4;
  const millis$1 = time._0;
  $s4 = millis$1;
  return toAdjustedMinutesHelp(defaultOffset$1, Basics.floor(Basics.toFloat($s4) / 60000), eras$1);
};
const toCivil = minutes => {
  const rawDay = Basics.floor(Basics.toFloat(minutes) / 1440) + 719468;
  const era$1 = (((rawDay >= 0) ? rawDay : rawDay - 146096) / 146097) | 0;
  const dayOfEra = rawDay - (era$1 * 146097);
  const yearOfEra = ((((dayOfEra - ((dayOfEra / 1460) | 0)) + ((dayOfEra / 36524) | 0)) - ((dayOfEra / 146096) | 0)) / 365) | 0;
  const year = yearOfEra + (era$1 * 400);
  const dayOfYear = dayOfEra - (((365 * yearOfEra) + ((yearOfEra / 4) | 0)) - ((yearOfEra / 100) | 0));
  const mp = (((5 * dayOfYear) + 2) / 153) | 0;
  const month = mp + ((mp < 10) ? 3 : Basics.negate(9));
  return { day: (dayOfYear - ((((153 * mp) + 2) / 5) | 0)) + 1, month: month, year: year + ((month <= 2) ? 1 : 0) };
};
const toYear = (zone, time$1) => toCivil(toAdjustedMinutes(zone, time$1)).year;
const toMonth = (zone$1, time$2) => {
  const $s5 = toCivil(toAdjustedMinutes(zone$1, time$2)).month;
  switch ($s5) {
    case 1:
      return Jan;
    case 2:
      return Feb;
    case 3:
      return Mar;
    case 4:
      return Apr;
    case 5:
      return May;
    case 6:
      return Jun;
    case 7:
      return Jul;
    case 8:
      return Aug;
    case 9:
      return Sep;
    case 10:
      return Oct;
    case 11:
      return Nov;
    default:
      return Dec;
  }
};
const toDay = (zone$2, time$3) => toCivil(toAdjustedMinutes(zone$2, time$3)).day;
const toWeekday = (zone$3, time$4) => {
  const $s6 = Basics.modBy(7, Basics.floor(Basics.toFloat(toAdjustedMinutes(zone$3, time$4)) / 1440));
  switch ($s6) {
    case 0:
      return Thu;
    case 1:
      return Fri;
    case 2:
      return Sat;
    case 3:
      return Sun;
    case 4:
      return Mon;
    case 5:
      return Tue;
    default:
      return Wed;
  }
};
const toHour = (zone$4, time$5) => Basics.modBy(24, Basics.floor(Basics.toFloat(toAdjustedMinutes(zone$4, time$5)) / 60));
const toMinute = (zone$5, time$6) => Basics.modBy(60, toAdjustedMinutes(zone$5, time$6));
const toSecond = ($p0$2, time$7) => {
  let $s7;
  const millis$2 = time$7._0;
  $s7 = millis$2;
  return Basics.modBy(60, Basics.floor(Basics.toFloat($s7) / 1000));
};
const toMillis = ($p0$3, time$8) => {
  let $s8;
  const millis$3 = time$8._0;
  $s8 = millis$3;
  return Basics.modBy(1000, $s8);
};
const every = (interval, tagger) => Dartea_browser.$$Time$every(interval, millis$4 => Dartea_runtime.$$apply1(tagger, Posix(millis$4)));
const customZone = (eta1$1, eta2) => Zone(eta1$1, eta2);
const getZoneName = Dartea_browser.$$Time$getZoneName(Name, Offset);
export { Apr, Aug, Dec, Feb, Fri, Jan, Jul, Jun, Mar, May, Mon, Name, Nov, Oct, Offset, Sat, Sep, Sun, Thu, Tue, Wed, customZone, every, getZoneName, here, millisToPosix, now, posixToMillis, toDay, toHour, toMillis, toMinute, toMonth, toSecond, toWeekday, toYear, utc };
