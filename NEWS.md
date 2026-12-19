# ZhenMeasure news

## 1.5.2

- All input formats now count missing dates against an inclusive whole-day limit. At 15 percent, a span of 60 days permits 9 missing dates, as do spans of 63 and 66 days. A span of 67 days permits 10. This fixes erroneous exclusions at exact boundaries and can change which animals reach later analyses.
- The default limit remains 15 percent. Set national_standard$max_missing_rate to change the fraction. Remove missing_rate_mode from existing configurations. The old integer_days setting is harmless and legacy now warns and uses the same whole-day rule.
- Visit and daily output formats are unchanged.

## 1.5.1

- The visit table now labels the repeated import-time total as imported_daily_feed_g. Use the daily table for final daily intake. The new raw_feed_g, feed_counted_g, feed_record_action and feed_day_range_rejected fields document how each retained visit entered the initial daily total.
- The original completeness test remains the default. Opt into an inclusive whole-day limit with config = list(national_standard = list(missing_rate_mode = "integer_days")). At a 15 percent limit, nine missing dates in sixty pass this test. Ten fail. Other eligibility checks still apply.
