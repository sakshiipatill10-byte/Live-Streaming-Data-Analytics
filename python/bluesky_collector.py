import asyncio
import csv
import json
import os
from datetime import datetime, timezone

import websockets
from langdetect import detect, DetectorFactory, LangDetectException

DetectorFactory.seed = 0

PROJECT = r"D:\LIVE STREAMING PROJECT"
OUTPUT_FILE = os.path.join(PROJECT, "data", "bluesky_english_stream.tsv")

URL = (
    "wss://jetstream.us-east.bsky.network"
    "/xrpc/network.bsky.jetstream.subscribeEvents"
    "?collections=app.bsky.feed.post&kinds=commit"
)

os.makedirs(os.path.dirname(OUTPUT_FILE), exist_ok=True)

async def main():
    print("SOCIAL MEDIA LIVE DATA COLLECTOR")
    print("Language filter: English")
    print("Output:", OUTPUT_FILE)

    while True:
        try:
            async with websockets.connect(
                URL, open_timeout=30, ping_interval=20
            ) as ws:
                print("CONNECTED to Bluesky live stream.", flush=True)

                async for message in ws:
                    envelope = json.loads(message)
                    event = envelope.get("payload", {})

                    if event.get("operation") != "create":
                        continue
                    if event.get("collection") != "app.bsky.feed.post":
                        continue

                    record = event.get("record", {})
                    post_text = (
                        record.get("text", "")
                        .replace("\r", " ")
                        .replace("\n", " ")
                        .strip()
                    )

                    if len(post_text) < 20:
                        continue

                    try:
                        if detect(post_text) != "en":
                            continue
                    except LangDetectException:
                        continue

                    timestamp = record.get(
                        "createdAt",
                        datetime.now(timezone.utc).isoformat()
                    )
                    did = event.get("did", "")
                    rkey = event.get("rkey", "")
                    uri = f"at://{did}/app.bsky.feed.post/{rkey}"

                    with open(
                        OUTPUT_FILE, "a", newline="", encoding="utf-8"
                    ) as f:
                        writer = csv.writer(
                            f, delimiter="\t", lineterminator="\n"
                        )
                        writer.writerow([timestamp, did, uri, post_text])

                    print("ENGLISH POST SAVED:", post_text[:120], flush=True)

        except KeyboardInterrupt:
            print("\nCollector stopped.")
            break
        except Exception as exc:
            print("Connection error:", repr(exc), flush=True)
            print("Retrying in 5 seconds...", flush=True)
            await asyncio.sleep(5)

try:
    asyncio.run(main())
except KeyboardInterrupt:
    print("\nCollector stopped.")
