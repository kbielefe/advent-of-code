/** Event length is data. 2025 and 2026 have 12 days. A year that is not listed is not offered. */
export const eventDays: readonly { year: number; days: number }[] = [
  { year: 2015, days: 25 },
  { year: 2016, days: 25 },
  { year: 2017, days: 25 },
  { year: 2018, days: 25 },
  { year: 2019, days: 25 },
  { year: 2020, days: 25 },
  { year: 2021, days: 25 },
  { year: 2022, days: 25 },
  { year: 2023, days: 25 },
  { year: 2024, days: 25 },
  { year: 2025, days: 12 },
  { year: 2026, days: 12 },
];

export type CalendarDay = { year: number; day: number };

export function daysIn(year: number): number | null {
  return eventDays.find((event) => event.year === year)?.days ?? null;
}

export function isEventDay(year: number, day: number): boolean {
  const days = daysIn(year);
  return days !== null && Number.isInteger(day) && day >= 1 && day <= days;
}

export function calendar(): CalendarDay[] {
  return eventDays.flatMap((event) =>
    Array.from({ length: event.days }, (_, index) => ({ year: event.year, day: index + 1 })),
  );
}

export function adjacent(year: number, day: number, delta: -1 | 1): CalendarDay | null {
  const days = calendar();
  const index = days.findIndex((item) => item.year === year && item.day === day);
  if (index < 0) return null;
  return days[index + delta] ?? null;
}

/** During a listed December, that day's number. Otherwise the first day of the latest listed year. */
export function defaultDay(now: Date): CalendarDay {
  const year = now.getUTCFullYear();
  const days = daysIn(year);
  if (days !== null && now.getUTCMonth() === 11) {
    return { year, day: Math.min(now.getUTCDate(), days) };
  }
  const latest = eventDays[eventDays.length - 1];
  if (!latest) throw new Error("no events are listed");
  return { year: latest.year, day: 1 };
}
