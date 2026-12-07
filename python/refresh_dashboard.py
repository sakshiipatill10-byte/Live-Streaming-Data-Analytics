import csv
import os
import re
import time
from collections import Counter
from datetime import datetime, timezone

PROJECT = r"D:\LIVE STREAMING PROJECT"
SOURCE = os.path.join(
    PROJECT, "data", "bluesky_english_stream.tsv"
)

OUT = os.path.join(PROJECT, "r", "results")
def write_tsv(name, rows):
    path = os.path.join(OUT, name)
    temp = path + ".tmp"
    with open(temp, "w", newline="", encoding="utf-8") as f:
        writer = csv.writer(f, delimiter="\t", lineterminator="\n")
        writer.writerows(rows)
    os.replace(temp, path)

def refresh():
    daily = Counter()
    hourly = Counter()
    authors = Counter()
    total = hashtags = links = long_posts = 0
    total_length = 0

    with open(SOURCE, "r", encoding="utf-8", errors="replace") as f:
        for line in f:
            parts = line.rstrip("\r\n").split("\t", 3)
            if len(parts) != 4:
                continue

            timestamp, did, uri, post_text = parts

            try:
                dt = datetime.fromisoformat(
                    timestamp.replace("Z", "+00:00")
                ).astimezone(timezone.utc)
            except ValueError:
                continue

            total += 1
            daily[dt.strftime("%Y-%m-%d")] += 1
            hourly[dt.strftime("%H")] += 1
            authors[did] += 1

            total_length += len(post_text)
            hashtags += int(bool(re.search(r"#\w+", post_text)))
            links += int(bool(re.search(
                r"https?://|www\.|\b[\w-]+\.(com|org|net|in|io|co|edu)\b",
                post_text, re.I
            )))
            long_posts += int(len(post_text) > 200)

    write_tsv("daily_posts.tsv", [
        [date, daily[date]] for date in sorted(daily)
    ])

    write_tsv("hourly_posts.tsv", [
        [hour, hourly[hour]] for hour in sorted(hourly)
    ])

    write_tsv("top_authors.tsv", [
        [did, count] for did, count in authors.most_common(10)
    ])

    average = round(total_length / total, 2) if total else 0
    write_tsv("content_metrics.tsv", [[
        total, len(authors), hashtags, links, average, long_posts
    ]])

    print(
        f"Dashboard results updated: {total:,} posts | "
        f"{len(authors):,} authors | "
        f"{datetime.now().strftime('%H:%M:%S')}",
        flush=True
    )

while True:
    try:
        refresh()
    except Exception as e:
        print("Refresh error:", e, flush=True)
    time.sleep(10)
