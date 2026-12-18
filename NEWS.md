# ZhenMeasure news

## 1.5.1

- The visit table now labels the repeated import-time total as imported_daily_feed_g. Use the daily table for final daily intake. The new raw_feed_g, feed_counted_g, feed_record_action and feed_day_range_rejected fields document how each retained visit entered the initial daily total.
- The original completeness test remains the default. Opt into an inclusive whole-day limit with config = list(national_standard = list(missing_rate_mode = "integer_days")). At a 15 percent limit, nine missing dates in sixty pass this test. Ten fail. Other eligibility checks still apply.
