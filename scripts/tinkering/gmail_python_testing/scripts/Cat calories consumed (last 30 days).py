import json
import logging
import os
import time

from knowlons import Knowlon, KnowlonContext, events
from knowlons.knowledgemanagement import obsidian_charts
from knowlons.util import running_average_of


def initializer(context: KnowlonContext) -> Knowlon:
    disk_cache = DiskCache(os.path.join(context.vault_path, "json", f"{context.my_note.note_name}.json"))
    return behavior(disk_cache)


def behavior(disk_cache: "DiskCache") -> Knowlon:
    def knowlon(context: KnowlonContext, event: events.Event):
        if isinstance(event, events.NoteEvent):
            note = context.my_note.note_if_markdown_starts_with_pressed_button()
            if note is not None:
                properties, markdown = note
                data = disk_cache.get()
                update_note_with_chart(context.my_note, data)
                time.sleep(0.5)
                context.my_note.reset_button_at_start_of_markdown()
        elif isinstance(event, events.IncomingMqttMessage):
            if event.message.topic != f"deliberate_knowledge_accretion/[[Cat calories consumed (last 30 days)]]":
                logging.warning(f"unknown topic {event.message.topic}, expected deliberate_knowledge_accretion/[[Cat calories consumed (last 30 days)]]")

            data = {}
            message_type, payload = json.loads(event.message.payload)
            if message_type == KEY_WET_FOOD:
                data = disk_cache.put(KEY_WET_FOOD, payload)
            elif message_type == KEY_DRY_FOOD:
                data = disk_cache.put(KEY_DRY_FOOD, payload)
            else:
                logging.warning(f"unknown: {message_type}, expected {KEY_WET_FOOD} or {KEY_DRY_FOOD}")

            update_note_with_chart(context.my_note, data)

    return knowlon

###


KEY_WET_FOOD = "wet_food"
KEY_DRY_FOOD = "dry_food"


class DiskCache:
    def __init__(self, path: str):
        self.path = path

    def get(self):
        with open(self.path) as f:
            return json.load(f)

    def put(self, key, value):
        existing = {}
        try:
            with open(self.path) as fr:
                existing = json.load(fr)
        except FileNotFoundError:
            pass

        existing[key] = value

        with open(self.path, "w") as fw:
            fw.write(json.dumps(existing))

        return existing


def update_note_with_chart(my_note, data):
    if len(data) < 2:
        logging.warning(f"incomplete data, not generating chart (keys {data.keys()})")
        my_note.set_markdown(f"```json\n{json.dumps(data, indent=4)}\n```\n")
        return

    dry_food_grams_per_day = data[KEY_DRY_FOOD]
    # FIXME: be smarter about accounting for the days not perfectly overlapping
    wet_food_grams_per_day = data[KEY_WET_FOOD][-31:-1]

    # calories https://www.chewy.com/royal-canin-veterinary-diet-adult/dp/325618
    # 820 kcal/kg, 119 kcal/5.1-oz can (145 grams) (apparently it's mostly "moisture")
    #
    # corrected_weight to kcal = *119/145 (.82)
    # KIBBLE -> 3625kcal/kg ("ME"?), so *3.625

    dry_labels = [day for day, amount in dry_food_grams_per_day][-30:]
    dry_data = running_average_of([amount for day, amount in dry_food_grams_per_day])[-30:]
    dry_chart = obsidian_charts.simple_chart(dry_labels, "Dry food", dry_data)

    wet_labels = [day for day, amount in wet_food_grams_per_day]
    wet_data = [amount for day, amount in wet_food_grams_per_day]
    wet_chart = obsidian_charts.simple_chart(wet_labels, "Wet food", wet_data)

    calories_data = [dry*3.625 + wet*0.82 for dry, wet in zip(dry_data, wet_data)]
    calories_chart = obsidian_charts.simple_chart(
        wet_labels, "Calories (wet+dry)", calories_data,
        include_average=True,
        include_seven_day_average=True,
    )

    if dry_labels != wet_labels:
        logging.warning(f"labels don't overlap perfectly")

    my_note.set_markdown(
        f"""- [ ] ^button
        
# Last 30 days calories

{calories_chart}

# Breakdown

## Just kibble (approximate)

![[Kibble Measurements Actor#Last 30 Days Consumed]]

## Just wet food

![[Wet food tracking#Graph]]

# Debugging

{dry_chart}

{wet_chart}"""
    )
