"""game_state.py — the single game model: catalog loading, GameState, scoring and the one patience clock.

Owner: backend · core (D1)   Scene: Order (D1)   Imports: config, events, json, logging, math, pathlib, random, dataclasses, typing
"""

from __future__ import annotations

import json
import logging
import math
import random
from dataclasses import dataclass, field
from pathlib import Path
from typing import Final, Mapping, NoReturn, NotRequired, TypedDict

import config
from events import EventBus

_LOGGER = logging.getLogger(__name__)

# Numerical tolerance used before truncating the score to an int. The contract formula
# is decimal arithmetic (`int(1000 * (0.40*r + 0.30*q + 0.30*a))`); binary floats put
# some exact results a hair below the integer (0.10/0.0/1.0 -> 339.99999999999994), so a
# sub-nanosecond nudge is applied before `floor` to reproduce the CONTRACT §0 table.
_FLOAT_EPSILON: float = 1e-9


# ---------------------------------------------------------------------------------
# Data records (CONTRACT §5). These are the validated shapes stored in `Catalog`.
# ---------------------------------------------------------------------------------


class PlanetRecord(TypedDict):
    """One validated entry of `planets.json` (CONTRACT §5.1).

    `customer` stays the legacy single-customer alias. `customers`, when the planet
    declares one, is the validated roster in declared order and always starts with the
    alias; a planet without it keeps the original single-customer behaviour.
    """

    id: str
    name: str
    unlock_reputation: int
    customer: str
    customers: NotRequired[list[str]]
    palette: dict[str, str]
    backgrounds: dict[str, str]
    stations: list[str]
    base_patience: float
    particle_theme: list[str]
    music: str
    ambience: str
    transition: str
    recipe_ids: list[str]


class RecipeRecord(TypedDict):
    """One validated entry of `recipes.json["recipes"]` (CONTRACT §5.2)."""

    id: str
    name: str
    planet: str
    station: str
    cook_time: float
    ready_window: float
    ingredient_sequence: list[str]
    sprites: dict[str, str]
    base_sprite: str
    difficulty: int


class CustomerRecord(TypedDict):
    """One validated entry of `customers.json` (CONTRACT §5.3)."""

    id: str
    name: str
    planet: str
    anim: dict[str, str]
    voice_set: dict[str, str]
    multiplier: float


class IngredientRecord(TypedDict):
    """One validated entry of `recipes.json["ingredients"]` (CONTRACT §5.2)."""

    id: str
    name: str
    sprite_key: str
    planet: str


class CookedItem(TypedDict):
    """A collected cooking result (`GameState.cooked_item`)."""

    recipe_id: str
    quality: float


class PreparedDish(TypedDict):
    """A fully assembled dish (`GameState.prepared_dish`)."""

    recipe_id: str
    accuracy: float


# ---------------------------------------------------------------------------------
# Catalog loading
# ---------------------------------------------------------------------------------


class CatalogError(Exception):
    """Raised when a data file is missing, malformed, or internally inconsistent.

    The message always starts with `<file>: <field.path>:` so a startup failure
    points at the exact key that is wrong (CONTRACT §5, §7).
    """


def _join(path: str, key: str) -> str:
    """Return a dotted field path used in `CatalogError` messages."""
    return f"{path}.{key}" if path else key


def _fail(filename: str, path: str, message: str) -> NoReturn:
    """Raise `CatalogError` naming the file and the exact field path."""
    raise CatalogError(f"{filename}: {path}: {message}" if path else f"{filename}: {message}")


def _read_json(path: Path) -> object:
    """Read and parse one JSON file, converting every failure into `CatalogError`.

    Args:
        path: Path of the JSON file.

    Returns:
        The parsed JSON document as plain Python objects.

    Raises:
        CatalogError: If the file cannot be read or is not valid JSON.
    """
    try:
        text = path.read_text(encoding="utf-8")
    except OSError as exc:
        raise CatalogError(f"{path.name}: cannot read file: {exc}") from exc
    try:
        return json.loads(text)
    except json.JSONDecodeError as exc:
        raise CatalogError(
            f"{path.name}: invalid JSON at line {exc.lineno} column {exc.colno}: {exc.msg}"
        ) from exc


def _as_mapping(value: object, filename: str, path: str) -> dict[str, object]:
    """Return `value` as a JSON object, or raise `CatalogError`."""
    if not isinstance(value, dict):
        _fail(filename, path, f"expected an object, got {type(value).__name__}")
    return value


def _field(mapping: Mapping[str, object], key: str, filename: str, path: str) -> object:
    """Return `mapping[key]`, or raise `CatalogError` naming the missing key."""
    if key not in mapping:
        _fail(filename, _join(path, key), "missing required key")
    return mapping[key]


def _map_field(
    mapping: Mapping[str, object], key: str, filename: str, path: str
) -> dict[str, object]:
    """Return a required nested object field."""
    return _as_mapping(_field(mapping, key, filename, path), filename, _join(path, key))


def _list_field(
    mapping: Mapping[str, object], key: str, filename: str, path: str
) -> list[object]:
    """Return a required list field."""
    value = _field(mapping, key, filename, path)
    if not isinstance(value, list):
        _fail(filename, _join(path, key), f"expected a list, got {type(value).__name__}")
    return value


def _str_field(mapping: Mapping[str, object], key: str, filename: str, path: str) -> str:
    """Return a required non-empty string field."""
    value = _field(mapping, key, filename, path)
    if not isinstance(value, str) or not value.strip():
        _fail(filename, _join(path, key), "expected a non-empty string")
    return value


def _str_map_field(
    mapping: Mapping[str, object],
    key: str,
    filename: str,
    path: str,
    keys: tuple[str, ...],
) -> dict[str, str]:
    """Return a required nested object whose listed keys are all non-empty strings."""
    raw = _map_field(mapping, key, filename, path)
    field_path = _join(path, key)
    return {item: _str_field(raw, item, filename, field_path) for item in keys}


def _int_field(
    mapping: Mapping[str, object],
    key: str,
    filename: str,
    path: str,
    *,
    minimum: int | None = None,
    maximum: int | None = None,
) -> int:
    """Return a required integer field, rejecting bools and out-of-range values."""
    value = _field(mapping, key, filename, path)
    if isinstance(value, bool) or not isinstance(value, int):
        _fail(filename, _join(path, key), f"expected an integer, got {type(value).__name__}")
    if minimum is not None and value < minimum:
        _fail(filename, _join(path, key), f"expected >= {minimum}, got {value}")
    if maximum is not None and value > maximum:
        _fail(filename, _join(path, key), f"expected <= {maximum}, got {value}")
    return value


def _float_field(
    mapping: Mapping[str, object],
    key: str,
    filename: str,
    path: str,
    *,
    minimum: float | None = None,
) -> float:
    """Return a required finite number field as `float`, rejecting bools."""
    value = _field(mapping, key, filename, path)
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        _fail(filename, _join(path, key), f"expected a number, got {type(value).__name__}")
    number = float(value)
    if not math.isfinite(number):
        _fail(filename, _join(path, key), f"expected a finite number, got {number!r}")
    if minimum is not None and number < minimum:
        _fail(filename, _join(path, key), f"expected >= {minimum}, got {number!r}")
    return number


def _str_list_field(
    mapping: Mapping[str, object],
    key: str,
    filename: str,
    path: str,
    *,
    minimum: int = 1,
) -> list[str]:
    """Return a required list of non-empty strings with at least `minimum` items."""
    entries = _list_field(mapping, key, filename, path)
    field_path = _join(path, key)
    if len(entries) < minimum:
        _fail(filename, field_path, f"expected at least {minimum} item(s), got {len(entries)}")
    result: list[str] = []
    for index, entry in enumerate(entries):
        if not isinstance(entry, str) or not entry.strip():
            _fail(filename, f"{field_path}[{index}]", "expected a non-empty string")
        result.append(entry)
    return result


def _ensure_unique(values: list[str], filename: str, path: str) -> None:
    """Raise `CatalogError` if `values` contains a duplicate entry."""
    seen: set[str] = set()
    for index, value in enumerate(values):
        if value in seen:
            _fail(filename, f"{path}[{index}]", f"duplicate id {value!r}")
        seen.add(value)


def _load_planets(document: object) -> tuple[dict[str, PlanetRecord], dict[str, str]]:
    """Validate `planets.json` structurally.

    Args:
        document: Parsed `planets.json` document.

    Returns:
        The planet records keyed by id, plus the source path of each record (used by
        the cross-file linking pass to name the exact field in errors).

    Raises:
        CatalogError: On any missing key, bad type or duplicate id.
    """
    filename = "planets.json"
    root = _as_mapping(document, filename, "")
    entries = _list_field(root, "planets", filename, "")
    planets: dict[str, PlanetRecord] = {}
    paths: dict[str, str] = {}

    for index, raw in enumerate(entries):
        path = f"planets[{index}]"
        record = _as_mapping(raw, filename, path)

        planet_id = _str_field(record, "id", filename, path)
        if planet_id in planets:
            _fail(filename, _join(path, "id"), f"duplicate planet id {planet_id!r}")

        name = _str_field(record, "name", filename, path)
        unlock_reputation = _int_field(record, "unlock_reputation", filename, path, minimum=0)
        customer_id = _str_field(record, "customer", filename, path)

        # Optional roster. It must be a non-empty, duplicate-free list of non-empty ids
        # whose first entry is the legacy `customer` alias; the ids themselves are
        # resolved against the customer catalogue in `_link_planets` (that file loads
        # after planets). Absent means "single legacy customer", unchanged.
        roster: list[str] | None = None
        if "customers" in record:
            roster = _str_list_field(record, "customers", filename, path)
            roster_path = _join(path, "customers")
            _ensure_unique(roster, filename, roster_path)
            if roster[0] != customer_id:
                _fail(
                    filename,
                    f"{roster_path}[0]",
                    f"expected the legacy 'customer' alias {customer_id!r}, got {roster[0]!r}",
                )

        palette = _str_map_field(record, "palette", filename, path, ("primary", "surface", "accent"))
        backgrounds = _str_map_field(
            record, "backgrounds", filename, path, ("order", "cooking", "prep", "serving")
        )

        stations = _str_list_field(record, "stations", filename, path)
        _ensure_unique(stations, filename, _join(path, "stations"))

        base_patience = _float_field(record, "base_patience", filename, path)
        if base_patience <= 0.0:
            _fail(filename, _join(path, "base_patience"), "expected a positive number")

        particle_theme = _str_list_field(record, "particle_theme", filename, path)
        music = _str_field(record, "music", filename, path)
        ambience = _str_field(record, "ambience", filename, path)

        transition = _str_field(record, "transition", filename, path)
        if transition not in ("fade", "ripple", "portal"):
            _fail(
                filename,
                _join(path, "transition"),
                f"expected one of fade|ripple|portal, got {transition!r}",
            )

        recipe_ids = _str_list_field(record, "recipe_ids", filename, path)
        if len(recipe_ids) != config.RECIPES_PER_PLANET:
            _fail(
                filename,
                _join(path, "recipe_ids"),
                f"expected exactly {config.RECIPES_PER_PLANET} recipe ids, got {len(recipe_ids)}",
            )
        _ensure_unique(recipe_ids, filename, _join(path, "recipe_ids"))

        planet = PlanetRecord(
            id=planet_id,
            name=name,
            unlock_reputation=unlock_reputation,
            customer=customer_id,
            palette=palette,
            backgrounds=backgrounds,
            stations=stations,
            base_patience=base_patience,
            particle_theme=particle_theme,
            music=music,
            ambience=ambience,
            transition=transition,
            recipe_ids=recipe_ids,
        )
        if roster is not None:
            planet["customers"] = roster
        planets[planet_id] = planet
        paths[planet_id] = path

    return planets, paths


def _load_ingredients(
    document: object, planets: Mapping[str, PlanetRecord]
) -> dict[str, IngredientRecord]:
    """Validate `recipes.json["ingredients"]` and its planet references.

    Args:
        document: Parsed `recipes.json` document.
        planets: Already validated planets, used for the `planet` reference check.

    Returns:
        Ingredient records keyed by id.

    Raises:
        CatalogError: On any missing key, bad type or unknown planet reference.
    """
    filename = "recipes.json"
    root = _as_mapping(document, filename, "")
    raw_ingredients = _map_field(root, "ingredients", filename, "")
    ingredients: dict[str, IngredientRecord] = {}

    for ingredient_id, raw in raw_ingredients.items():
        if not isinstance(ingredient_id, str) or not ingredient_id.strip():
            _fail(filename, "ingredients", "expected non-empty string keys")
        path = f"ingredients.{ingredient_id}"
        record = _as_mapping(raw, filename, path)

        name = _str_field(record, "name", filename, path)
        sprite_key = _str_field(record, "sprite_key", filename, path)
        planet_id = _str_field(record, "planet", filename, path)
        if planet_id not in planets:
            _fail(filename, _join(path, "planet"), f"unknown planet {planet_id!r}")

        ingredients[ingredient_id] = IngredientRecord(
            id=ingredient_id,
            name=name,
            sprite_key=sprite_key,
            planet=planet_id,
        )

    return ingredients


def _load_customers(
    document: object, planets: Mapping[str, PlanetRecord]
) -> dict[str, CustomerRecord]:
    """Validate `customers.json` and its planet references.

    Args:
        document: Parsed `customers.json` document.
        planets: Already validated planets, used for the `planet` reference check.

    Returns:
        Customer records keyed by id.

    Raises:
        CatalogError: On any missing key, bad type, duplicate id or unknown planet.
    """
    filename = "customers.json"
    root = _as_mapping(document, filename, "")
    entries = _list_field(root, "customers", filename, "")
    customers: dict[str, CustomerRecord] = {}

    for index, raw in enumerate(entries):
        path = f"customers[{index}]"
        record = _as_mapping(raw, filename, path)

        customer_id = _str_field(record, "id", filename, path)
        if customer_id in customers:
            _fail(filename, _join(path, "id"), f"duplicate customer id {customer_id!r}")

        name = _str_field(record, "name", filename, path)
        planet_id = _str_field(record, "planet", filename, path)
        if planet_id not in planets:
            _fail(filename, _join(path, "planet"), f"unknown planet {planet_id!r}")

        anim = _str_map_field(
            record,
            "anim",
            filename,
            path,
            ("enter", "idle", "wait", "impatient", "happy", "eat", "leave"),
        )
        voice_set = _str_map_field(
            record, "voice_set", filename, path, ("base", "greet", "happy", "sad", "impatient")
        )
        multiplier = _float_field(record, "multiplier", filename, path)
        if multiplier <= 0.0:
            _fail(filename, _join(path, "multiplier"), "expected a positive number")

        customers[customer_id] = CustomerRecord(
            id=customer_id,
            name=name,
            planet=planet_id,
            anim=anim,
            voice_set=voice_set,
            multiplier=multiplier,
        )

    return customers


def _load_recipes(
    document: object,
    planets: Mapping[str, PlanetRecord],
    ingredients: Mapping[str, IngredientRecord],
) -> tuple[dict[str, RecipeRecord], dict[str, str]]:
    """Validate `recipes.json["recipes"]` and its planet/station/ingredient references.

    Args:
        document: Parsed `recipes.json` document.
        planets: Already validated planets.
        ingredients: Already validated ingredients.

    Returns:
        Recipe records keyed by id, plus the source path of each record.

    Raises:
        CatalogError: On any missing key, bad type, duplicate id or dangling reference.
    """
    filename = "recipes.json"
    root = _as_mapping(document, filename, "")
    entries = _list_field(root, "recipes", filename, "")
    recipes: dict[str, RecipeRecord] = {}
    paths: dict[str, str] = {}

    for index, raw in enumerate(entries):
        path = f"recipes[{index}]"
        record = _as_mapping(raw, filename, path)

        recipe_id = _str_field(record, "id", filename, path)
        if recipe_id in recipes:
            _fail(filename, _join(path, "id"), f"duplicate recipe id {recipe_id!r}")

        name = _str_field(record, "name", filename, path)

        planet_id = _str_field(record, "planet", filename, path)
        if planet_id not in planets:
            _fail(filename, _join(path, "planet"), f"unknown planet {planet_id!r}")

        station_id = _str_field(record, "station", filename, path)
        if station_id not in planets[planet_id]["stations"]:
            _fail(
                filename,
                _join(path, "station"),
                f"unknown station {station_id!r} for planet {planet_id!r}",
            )

        cook_time = _float_field(record, "cook_time", filename, path)
        if cook_time <= 0.0:
            _fail(filename, _join(path, "cook_time"), "expected a positive number")

        ready_window = _float_field(record, "ready_window", filename, path)
        if ready_window <= 0.0:
            _fail(filename, _join(path, "ready_window"), "expected a positive number")

        ingredient_sequence = _str_list_field(record, "ingredient_sequence", filename, path)
        sequence_path = _join(path, "ingredient_sequence")
        for step, ingredient_id in enumerate(ingredient_sequence):
            if ingredient_id not in ingredients:
                _fail(filename, f"{sequence_path}[{step}]", f"unknown ingredient {ingredient_id!r}")

        sprites = _str_map_field(
            record, "sprites", filename, path, ("raw", "cooking", "ready", "burnt", "dish", "icon")
        )

        base_sprite = _str_field(record, "base_sprite", filename, path)
        if base_sprite not in (
            "base_meat",
            "base_chilli",
            "base_salmon",
            "base_ice",
            "base_seaweed",
            "base_liquid",
        ):
            _fail(filename, _join(path, "base_sprite"), f"unknown base sprite {base_sprite!r}")

        difficulty = _int_field(record, "difficulty", filename, path, minimum=1, maximum=3)

        recipes[recipe_id] = RecipeRecord(
            id=recipe_id,
            name=name,
            planet=planet_id,
            station=station_id,
            cook_time=cook_time,
            ready_window=ready_window,
            ingredient_sequence=ingredient_sequence,
            sprites=sprites,
            base_sprite=base_sprite,
            difficulty=difficulty,
        )
        paths[recipe_id] = path

    return recipes, paths


def _link_planets(
    planets: Mapping[str, PlanetRecord],
    planet_paths: Mapping[str, str],
    recipes: Mapping[str, RecipeRecord],
    recipe_paths: Mapping[str, str],
    customers: Mapping[str, CustomerRecord],
) -> None:
    """Validate cross-file references owned by the planet records.

    Args:
        planets: Validated planet records.
        planet_paths: Source path per planet id, for error messages.
        recipes: Validated recipe records.
        recipe_paths: Source path per recipe id, for error messages.
        customers: Validated customer records.

    Raises:
        CatalogError: If a planet names an unknown/mismatched customer (through the
            legacy `customer` alias or any `customers` roster entry), or a `recipe_ids`
            entry is unknown or belongs to another planet.
    """
    filename = "planets.json"
    listed: set[str] = set()

    for planet_id, planet in planets.items():
        path = planet_paths[planet_id]

        customer_id = planet["customer"]
        if customer_id not in customers:
            _fail(filename, _join(path, "customer"), f"unknown customer {customer_id!r}")
        if customers[customer_id]["planet"] != planet_id:
            _fail(
                filename,
                _join(path, "customer"),
                f"customer {customer_id!r} belongs to planet "
                f"{customers[customer_id]['planet']!r}, not {planet_id!r}",
            )

        # The optional roster is checked entry by entry with the same messages as the
        # legacy alias, pointing at the exact `customers[slot]` that is wrong.
        roster = planet.get("customers")
        if roster is not None:
            roster_path = _join(path, "customers")
            for slot, roster_customer_id in enumerate(roster):
                slot_path = f"{roster_path}[{slot}]"
                roster_customer = customers.get(roster_customer_id)
                if roster_customer is None:
                    _fail(filename, slot_path, f"unknown customer {roster_customer_id!r}")
                if roster_customer["planet"] != planet_id:
                    _fail(
                        filename,
                        slot_path,
                        f"customer {roster_customer_id!r} belongs to planet "
                        f"{roster_customer['planet']!r}, not {planet_id!r}",
                    )

        for slot, recipe_id in enumerate(planet["recipe_ids"]):
            slot_path = f"{_join(path, 'recipe_ids')}[{slot}]"
            recipe = recipes.get(recipe_id)
            if recipe is None:
                _fail(filename, slot_path, f"unknown recipe {recipe_id!r}")
            if recipe["planet"] != planet_id:
                _fail(
                    filename,
                    slot_path,
                    f"recipe {recipe_id!r} belongs to planet {recipe['planet']!r}, "
                    f"not {planet_id!r}",
                )
            listed.add(recipe_id)

    for recipe_id in recipes:
        if recipe_id not in listed:
            _LOGGER.warning(
                "recipes.json: recipe %r is not listed in any planet's recipe_ids and is "
                "unreachable (declared at %s)",
                recipe_id,
                recipe_paths[recipe_id],
            )


_DEFAULT_DATA_DIR: Final[Path] = Path(__file__).resolve().parent / "data"


def load_catalog(data_dir: str | Path | None = None) -> Catalog:
    """Load and validate `planets.json`, `recipes.json` and `customers.json`.

    Args:
        data_dir: Directory holding the three JSON data files. When `None` (the
            default) the `data/` directory shipped beside this module is used, so
            loading does not depend on the process working directory.

    Returns:
        A fully validated `Catalog`.

    Raises:
        CatalogError: When a file is missing, malformed, or violates CONTRACT §5.
    """
    base = _DEFAULT_DATA_DIR if data_dir is None else Path(data_dir)
    planets_document = _read_json(base / "planets.json")
    recipes_document = _read_json(base / "recipes.json")
    customers_document = _read_json(base / "customers.json")

    planets, planet_paths = _load_planets(planets_document)
    ingredients = _load_ingredients(recipes_document, planets)
    customers = _load_customers(customers_document, planets)
    recipes, recipe_paths = _load_recipes(recipes_document, planets, ingredients)
    _link_planets(planets, planet_paths, recipes, recipe_paths, customers)

    return Catalog(planets=planets, recipes=recipes, customers=customers, ingredients=ingredients)


# ---------------------------------------------------------------------------------
# Catalog
# ---------------------------------------------------------------------------------


@dataclass(frozen=True)
class Catalog:
    """Validated, read-only view of the three JSON data files (CONTRACT §5).

    Attributes:
        planets: Planet records keyed by planet id, in file order.
        recipes: Recipe records keyed by recipe id, in file order.
        customers: Customer records keyed by customer id, in file order.
        ingredients: Ingredient records keyed by ingredient id, in file order.
    """

    planets: dict[str, PlanetRecord]
    recipes: dict[str, RecipeRecord]
    customers: dict[str, CustomerRecord]
    ingredients: dict[str, IngredientRecord]

    def planet(self, planet_id: str) -> PlanetRecord:
        """Return the planet record for `planet_id`.

        Raises:
            KeyError: If no planet with that id was loaded.
        """
        try:
            return self.planets[planet_id]
        except KeyError as exc:
            raise KeyError(f"unknown planet: {planet_id!r}") from exc

    def recipe(self, recipe_id: str) -> RecipeRecord:
        """Return the recipe record for `recipe_id`.

        Raises:
            KeyError: If no recipe with that id was loaded.
        """
        try:
            return self.recipes[recipe_id]
        except KeyError as exc:
            raise KeyError(f"unknown recipe: {recipe_id!r}") from exc

    def customer(self, customer_id: str) -> CustomerRecord:
        """Return the customer record for `customer_id`.

        Raises:
            KeyError: If no customer with that id was loaded.
        """
        try:
            return self.customers[customer_id]
        except KeyError as exc:
            raise KeyError(f"unknown customer: {customer_id!r}") from exc

    def ingredient(self, ingredient_id: str) -> IngredientRecord:
        """Return the ingredient record for `ingredient_id`.

        Raises:
            KeyError: If no ingredient with that id was loaded.
        """
        try:
            return self.ingredients[ingredient_id]
        except KeyError as exc:
            raise KeyError(f"unknown ingredient: {ingredient_id!r}") from exc

    def recipe_ids_for(self, planet_id: str) -> list[str]:
        """Return the planet's three recipe ids, in declared order.

        Raises:
            KeyError: If the planet is unknown.
        """
        return list(self.planet(planet_id)["recipe_ids"])

    def station_ids_for(self, planet_id: str) -> list[str]:
        """Return the planet's station ids, in declared order.

        Raises:
            KeyError: If the planet is unknown.
        """
        return list(self.planet(planet_id)["stations"])

    def customer_ids_for(self, planet_id: str) -> list[str]:
        """Return the planet's customer roster, in declared order.

        A planet that does not declare `customers` keeps the legacy single-customer
        behaviour: its roster is exactly `[planet["customer"]]`, so every round uses
        the original species.

        Raises:
            KeyError: If the planet is unknown.
        """
        planet = self.planet(planet_id)
        roster = planet.get("customers")
        return list(roster) if roster else [planet["customer"]]

    def multiplier_for(self, customer_id: str) -> float:
        """Return the customer's patience-drain multiplier (CONTRACT §5.3).

        The multiplier scales `patience_remaining` drain only; it never affects
        stars, score, coins or reputation.

        Raises:
            KeyError: If the customer is unknown.
        """
        return float(self.customer(customer_id)["multiplier"])


# ---------------------------------------------------------------------------------
# Scoring result
# ---------------------------------------------------------------------------------


@dataclass(frozen=True)
class Result:
    """The outcome of one `GameState.apply_result` call, for view-side animation.

    Attributes:
        stars: Stars awarded (0..3).
        score_delta: Contract score delta for the outcome (CONTRACT §0 table value,
            before the `score >= 0` floor is applied).
        coins_delta: Coins awarded.
        rep_delta: Reputation delta (CONTRACT §0 table value, before the floor).
        kind: Normalised outcome: `"3star"`, `"2star"`, `"1star"`, `"0star"` or `"left"`.
    """

    stars: int
    score_delta: int
    coins_delta: int
    rep_delta: int
    kind: str


# ---------------------------------------------------------------------------------
# Game state
# ---------------------------------------------------------------------------------


@dataclass
class GameState:
    """The mutable game model: the CONTRACT §2 fields plus the per-planet roster cursor.

    `customer_rotation` is the one additive field: it maps a planet id to the next slot
    in that planet's customer roster and is advanced by `new_order` exactly once per
    started round, so the three-customer cycle is deterministic and a `customer_id`
    never changes mid-round. Views never store their own timers here; per-round clearing
    is centralised in `reset_for_next_customer` so a scene handoff can never leak a
    partial dish.
    """

    planet_id: str = "volcanic"
    customer_id: str | None = None
    recipe_id: str | None = None
    patience_remaining: float = 0.0
    patience_max: float = 0.0
    food_state: str = "raw"
    assembled_ingredients: list[str] = field(default_factory=list)
    dish_accuracy: float = 1.0
    score: int = 0
    coins: int = 0
    reputation: int = 0
    stars_last: int = 0
    orders_completed_on_planet: int = 0
    unlocked_planets: set[str] = field(default_factory=lambda: {"volcanic"})
    cooked_item: CookedItem | None = None
    prepared_dish: PreparedDish | None = None
    cooking_quality: float = 0.0
    customers_served: int = 0
    customers_lost: int = 0
    customer_rotation: dict[str, int] = field(default_factory=dict)

    # -- round lifecycle ----------------------------------------------------------

    def new_order(
        self,
        catalog: Catalog,
        *,
        force_recipe_id: str | None = None,
        rng: random.Random | None = None,
    ) -> str:
        """Start a fresh round on `self.planet_id` and return the ordered recipe id.

        Selects the customer from the planet's roster with a deterministic per-planet
        cursor (`customer_rotation`), so the first round of every planet is the legacy
        species and each started round advances one slot, wrapping at the roster end.
        Refills patience, resets the food pipeline to `raw` and clears every per-round
        artefact. Score, coins, reputation, served/lost counters and the unlocked set
        are never touched.

        Args:
            catalog: Validated catalog the round is drawn from.
            force_recipe_id: Serve this recipe instead of a random one; must belong to
                the current planet. Used by tests and demo mode.
            rng: Caller-owned generator (CODE_STANDARDS §4). When omitted a fresh
                unseeded `random.Random` is used.

        Returns:
            The ordered recipe id.

        Raises:
            ValueError: If `self.planet_id` is unknown or still locked, or if
                `force_recipe_id` does not belong to the planet.
        """
        if self.planet_id not in catalog.planets:
            raise ValueError(f"new_order: unknown planet {self.planet_id!r}")
        if self.planet_id not in self.unlocked_planets:
            raise ValueError(
                f"new_order: planet {self.planet_id!r} is not in unlocked_planets "
                f"{sorted(self.unlocked_planets)}"
            )

        planet = catalog.planet(self.planet_id)
        candidates = catalog.recipe_ids_for(self.planet_id)

        if force_recipe_id is not None:
            if force_recipe_id not in candidates:
                raise ValueError(
                    f"new_order: recipe {force_recipe_id!r} does not belong to planet "
                    f"{self.planet_id!r}"
                )
            recipe_id = force_recipe_id
        else:
            chooser = rng if rng is not None else random.Random()
            recipe_id = chooser.choice(candidates)

        # A completed planet always routes onward; clearing the counter here keeps the
        # invariant 0 <= orders_completed_on_planet <= QUOTA across that boundary.
        if self.orders_completed_on_planet >= config.QUOTA:
            _LOGGER.debug("new_order: previous planet reached QUOTA; resetting progress counter")
            self.orders_completed_on_planet = 0

        # Single writer of `customer_id`: the planet's roster slot advances exactly once
        # per started round, so the cycle is deterministic and never changes mid-round.
        roster = catalog.customer_ids_for(self.planet_id)
        slot = self.customer_rotation.get(self.planet_id, 0)
        self.customer_id = roster[slot % len(roster)]
        self.customer_rotation[self.planet_id] = slot + 1
        self.recipe_id = recipe_id
        self.patience_max = planet["base_patience"] * config.FAST_SCALE
        self.patience_remaining = self.patience_max
        self.food_state = "raw"
        self.cooked_item = None
        self.prepared_dish = None
        self.assembled_ingredients.clear()
        self.dish_accuracy = 1.0
        self.cooking_quality = 0.0
        return recipe_id

    def reset_for_next_customer(self) -> None:
        """Clear per-round fields only, ready for the next customer (CONTRACT §6).

        Never touches `score`, `coins`, `reputation`, `customers_served`,
        `customers_lost`, `unlocked_planets` or `orders_completed_on_planet`.
        `stars_last` is left intact so the HUD keeps showing the last result until the
        next serve.
        """
        self.customer_id = None
        self.recipe_id = None
        self.patience_remaining = 0.0
        self.food_state = "raw"
        self.assembled_ingredients.clear()
        self.dish_accuracy = 1.0
        self.cooked_item = None
        self.prepared_dish = None
        self.cooking_quality = 0.0

    # -- scoring ------------------------------------------------------------------

    def _served_recipe_id(self) -> str | None:
        """Return the recipe id recorded on the dish about to be served, if any."""
        if self.prepared_dish is not None:
            return self.prepared_dish.get("recipe_id")
        if self.cooked_item is not None:
            return self.cooked_item.get("recipe_id")
        return None

    def _time_ratio(self) -> float:
        """Return `patience_remaining / patience_max` clamped to 0.0..1.0."""
        if self.patience_max <= 0.0:
            _LOGGER.warning("apply_result: patience_max is %r; time_ratio forced to 0.0", self.patience_max)
            return 0.0
        ratio = self.patience_remaining / self.patience_max
        if ratio < 0.0 or ratio > 1.0:
            _LOGGER.warning("apply_result: time_ratio %r outside 0..1; clamping", ratio)
            return min(1.0, max(0.0, ratio))
        return ratio

    def _stars_for(self, quality: float, accuracy: float, ratio: float) -> int:
        """Return the star rating for the current round (RULINGS-001 R1 + R3).

        Args:
            quality: `cooking_quality`, clamped to 0.0..1.0.
            accuracy: `dish_accuracy`, clamped to 0.0..1.0.
            ratio: Serve-time patience ratio, clamped to 0.0..1.0.

        Returns:
            `0` for a wrong dish, a burnt-origin dish or a round-less call; `1` for a
            correct dish with any rejected ingredient; otherwise `3` above 60% patience,
            `2` above 30%, `1` below.
        """
        if self.recipe_id is None:
            _LOGGER.warning("apply_result: no active round (recipe_id is None); scoring 0 stars")
            return 0

        served = self._served_recipe_id()
        if served is not None and served != self.recipe_id:
            _LOGGER.warning(
                "apply_result: wrong dish served (%r ordered, %r served); scoring 0 stars",
                self.recipe_id,
                served,
            )
            return 0

        # RULINGS-001 R1: a burnt-origin dish is exactly cooking_quality == 0.0.
        if self.food_state == "burnt" or quality == 0.0:
            return 0

        if accuracy < 1.0:
            return 1
        if ratio > config.STAR_3_PATIENCE:
            return 3
        if ratio > config.STAR_2_PATIENCE:
            return 2
        return 1

    def apply_result(self, kind: str, *, timed_out: bool = False) -> Result:
        """Score the current round and apply the CONTRACT §0 rewards.

        The star rating is recomputed from `cooking_quality`, `dish_accuracy` and the
        serve-time patience ratio; `kind` is the caller's expectation and is only used
        to report a mismatch. `timed_out=True` always takes the "left" branch because
        expiry wins over every same-frame action (CONTRACT §3).

        Exactly-once is the caller's contract: `GameState` may only carry the 19 fields
        of CONTRACT §2, so there is no round token to latch here. ServingView and the
        abort routine guard the single call per round with a view-local flag (§3
        `_aborted`, ACCEPTANCE S3).

        `customers_served` and `orders_completed_on_planet` are owned by ServingView
        (CONTRACT §2 "Written by: Serving", §6) and are intentionally not written here.

        Args:
            kind: One of `"3star"`, `"2star"`, `"1star"`, `"0star"`, `"left"`.
            timed_out: True when the customer left because patience expired.

        Returns:
            The `Result` describing stars and deltas, for view-side animation.

        Raises:
            ValueError: If `kind` is not one of the five contract values.
        """
        if kind not in ("3star", "2star", "1star", "0star", "left"):
            raise ValueError(f"apply_result: unknown kind {kind!r}")

        if kind == "left" or timed_out:
            if kind != "left":
                _LOGGER.warning(
                    "apply_result: timed_out=True with kind %r; expiry wins, applying 'left'",
                    kind,
                )
            self.stars_last = 0
            self.reputation = max(0, self.reputation + config.REP_LEFT)
            self.score = max(0, self.score + config.SCORE_LEFT)
            self.customers_lost += 1
            return Result(
                stars=0,
                score_delta=config.SCORE_LEFT,
                coins_delta=0,
                rep_delta=config.REP_LEFT,
                kind="left",
            )

        quality = _clamp_unit(self.cooking_quality, "cooking_quality")
        accuracy = _clamp_unit(self.dish_accuracy, "dish_accuracy")
        ratio = self._time_ratio()
        stars = self._stars_for(quality, accuracy, ratio)

        requested = int(kind[0])
        if requested != stars:
            _LOGGER.warning(
                "apply_result: caller expected %r but the rules produced %d star(s) "
                "(recipe=%r ratio=%.3f quality=%.2f accuracy=%.2f)",
                kind,
                stars,
                self.recipe_id,
                ratio,
                quality,
                accuracy,
            )

        weight_time, weight_quality, weight_accuracy = config.SCORE_WEIGHTS
        raw_score = config.SCORE_BASE * (
            weight_time * ratio
            + weight_quality * quality
            + weight_accuracy * accuracy
        )
        score_delta = math.floor(raw_score + _FLOAT_EPSILON)
        rep_delta = config.REP_BY_STARS[stars]
        coins_delta = config.COINS_BY_STARS[stars]

        self.stars_last = stars
        self.reputation = max(0, self.reputation + rep_delta)
        self.coins += coins_delta
        self.score += score_delta

        return Result(
            stars=stars,
            score_delta=score_delta,
            coins_delta=coins_delta,
            rep_delta=rep_delta,
            kind=f"{stars}star",
        )

    # -- progression --------------------------------------------------------------

    def check_unlocks(self, catalog: Catalog, bus: EventBus) -> list[str]:
        """Unlock every planet whose reputation threshold is now met.

        Idempotent and append-only: a planet already in `unlocked_planets` is never
        re-added and never re-emits `planet_unlocked` (RULINGS-001 R4/R6).

        Args:
            catalog: Catalog supplying planet order and `unlock_reputation`.
            bus: Bus used to emit `planet_unlocked` once per newly unlocked planet.

        Returns:
            Newly unlocked planet ids, in catalog order.
        """
        newly_unlocked: list[str] = []
        for planet_id, planet in catalog.planets.items():
            if planet_id in self.unlocked_planets:
                continue
            if self.reputation >= planet["unlock_reputation"]:
                if self.grant_unlock(planet_id, bus):
                    newly_unlocked.append(planet_id)
        return newly_unlocked

    def grant_unlock(self, planet_id: str, bus: EventBus) -> bool:
        """Add `planet_id` to `unlocked_planets` once and emit `planet_unlocked`.

        This is the single unlock writer, shared by `check_unlocks` and quota
        completion, so a planet can never emit two unlock events (RULINGS-001 R4).
        Reputation is never modified.

        Args:
            planet_id: Planet to unlock; must come from the catalog.
            bus: Bus used to emit `planet_unlocked` on the first grant only.

        Returns:
            True if the planet was newly unlocked, False if it already was.
        """
        if planet_id in self.unlocked_planets:
            return False
        self.unlocked_planets.add(planet_id)
        bus.emit("planet_unlocked", planet_id=planet_id, reputation=self.reputation)
        return True


# ---------------------------------------------------------------------------------
# Patience (single clock, single authority — CONTRACT §3)
# ---------------------------------------------------------------------------------


def tick_patience(state: GameState, dt: float, *, multiplier: float = 1.0) -> bool:
    """Drain `patience_remaining` by `dt * multiplier` and detect the expiry crossing.

    Pure with respect to everything except `state.patience_remaining`; emits nothing.
    Views clamp `dt` to `config.DT_CLAMP` before calling (CODE_STANDARDS §4).

    Args:
        state: Live game state.
        dt: Elapsed seconds since the previous tick.
        multiplier: Customer patience multiplier (CONTRACT §5.3). `1.0` is neutral.

    Returns:
        True only on the frame where patience crosses to exactly 0.0.
    """
    if state.patience_max <= 0.0:
        return False
    if dt <= 0.0:
        return False

    factor = multiplier
    if factor < 0.0:
        _LOGGER.warning("tick_patience: negative multiplier %r; using 0.0", factor)
        factor = 0.0

    previous = state.patience_remaining
    updated = previous - dt * factor
    if updated > state.patience_max:
        _LOGGER.warning(
            "tick_patience: patience_remaining %r above patience_max %r; clamping",
            updated,
            state.patience_max,
        )
        updated = state.patience_max
    if updated < 0.0:
        updated = 0.0

    state.patience_remaining = updated
    return previous > 0.0 and updated == 0.0


def patience_mood(state: GameState) -> str:
    """Return the customer mood band for the current patience (CONTRACT §0).

    Bands are percentages of `patience_max`: calm 100–61, waiting 60–31, impatient
    30–1, left 0. `"left"` is returned only at exactly zero patience (or before a
    round exists), because expiry is the sole loss condition.

    Args:
        state: Live game state.

    Returns:
        One of `"calm"`, `"waiting"`, `"impatient"`, `"left"`.
    """
    if state.patience_max <= 0.0 or state.patience_remaining <= 0.0:
        return "left"

    percent = 100.0 * state.patience_remaining / state.patience_max
    if percent >= config.MOOD_CALM_MIN:
        return "calm"
    if percent >= config.MOOD_WAITING_MIN:
        return "waiting"
    return "impatient"


class PatienceService:
    """The only patience clock in the game (CONTRACT §3).

    Every gameplay view calls `update` as the second statement of `on_update`; no
    view owns a countdown. The service emits `patience_low` once per round on first
    entering the impatient band and `patience_expired` once per round at the 0.0
    crossing; both are re-armed only by `reset()`.

    Attributes:
        scene: Label included in the `patience_expired` payload. The service cannot
            know which view is active, so each gameplay view assigns its own name in
            `on_show_view` (e.g. `ctx.patience.scene = "cooking"`). Defaults to
            `"unknown"`.
    """

    def __init__(self, bus: EventBus, state: GameState, catalog: Catalog) -> None:
        """Bind the service to the bus, the state it drains and the multiplier source.

        Args:
            bus: Bus used for `patience_low` / `patience_expired`, and the source of
                the `order_displayed` / `order_accepted` lifecycle signals used by the
                RULINGS-001 R2 grace window.
            state: Live game state; the only object this service mutates.
            catalog: Catalog supplying the customer patience multiplier.
        """
        self._bus = bus
        self._state = state
        self._catalog = catalog
        self.scene: str = "unknown"
        self._low_armed = True
        self._expired_armed = True
        self._accepted = False
        self._since_displayed = 0.0

        bus.on("order_displayed", self._on_order_displayed)
        bus.on("order_accepted", self._on_order_accepted)

    # -- lifecycle signals (RULINGS-001 R2) ---------------------------------------

    def _on_order_displayed(self, recipe_id: str, planet_id: str) -> None:
        """Restart the pre-accept grace countdown when the ticket is shown."""
        del recipe_id, planet_id
        self._since_displayed = 0.0

    def _on_order_accepted(self, recipe_id: str, patience_max: float) -> None:
        """Release the pre-accept pin as soon as the player accepts the order."""
        del recipe_id, patience_max
        self._accepted = True

    # -- public API ---------------------------------------------------------------

    def update(self, dt: float, *, active: bool = True, grace: bool = False) -> bool:
        """Advance the clock by `dt` seconds.

        `grace=True` implements RULINGS-001 R2: the value is pinned at `patience_max`
        while the order has not been accepted, and the first `config.order_grace()`
        seconds after `order_displayed` are free, so an order that is never accepted
        still expires.

        Args:
            dt: Elapsed seconds since the previous tick (views clamp to `DT_CLAMP`).
            active: False freezes the clock and suppresses all events (pause,
                transitions, the post-serve result beat).
            grace: True only pre-accept, as passed by OrderView.

        Returns:
            True only on the frame where the round expires.
        """
        if not active or dt <= 0.0:
            return False

        state = self._state
        if state.recipe_id is None or state.customer_id is None or state.patience_max <= 0.0:
            return False
        if not self._expired_armed:
            return False

        # A penalty that lands exactly on 0.0 is not a crossing for `tick_patience`
        # (it only reports previous > 0.0 -> 0.0), so expiry is reported here once.
        if state.patience_remaining <= 0.0:
            self._expired_armed = False
            self._bus.emit(
                "patience_expired",
                customer_id=state.customer_id,
                scene=self.scene,
            )
            return True

        if grace and not self._accepted:
            self._since_displayed += dt
            if self._since_displayed < config.order_grace():
                self._check_low()
                return False

        expired = tick_patience(state, dt, multiplier=self._multiplier())
        if expired:
            self._expired_armed = False
            self._bus.emit(
                "patience_expired",
                customer_id=state.customer_id,
                scene=self.scene,
            )
            return True

        self._check_low()
        return False

    def penalize(self, seconds: float) -> float:
        """Apply a one-off penalty (e.g. wrong station). Never below 0. Returns the new value.

        Does NOT emit; the normal update()/expiry path handles reaching zero.

        Args:
            seconds: Seconds to subtract. Non-finite or negative values are ignored so a
                bad caller can never rewind or corrupt the clock.

        Returns:
            The resulting `patience_remaining`, clamped to `0.0..patience_max`.
        """
        state = self._state
        if not isinstance(seconds, (int, float)) or isinstance(seconds, bool):
            _LOGGER.warning(
                "PatienceService.penalize: ignoring non-numeric penalty %r; patience stays at %r",
                seconds,
                state.patience_remaining,
            )
            return state.patience_remaining
        if not math.isfinite(seconds) or seconds < 0.0:
            _LOGGER.warning(
                "PatienceService.penalize: ignoring invalid penalty %r; patience stays at %r",
                seconds,
                state.patience_remaining,
            )
            return state.patience_remaining

        updated = state.patience_remaining - float(seconds)
        if state.patience_max > 0.0:
            updated = min(updated, state.patience_max)
        updated = max(updated, 0.0)
        state.patience_remaining = updated
        return updated

    def reset(self) -> None:
        """Re-arm `patience_low` / `patience_expired` and the R2 grace window.

        Called once per round, right after `GameState.new_order` at the start of a new
        order. Patience itself is never touched here (`new_order` performs the refill).
        """
        self._low_armed = True
        self._expired_armed = True
        self._accepted = False
        self._since_displayed = 0.0

    # -- internals ----------------------------------------------------------------

    def _multiplier(self) -> float:
        """Return the active customer's patience multiplier (1.0 if unresolvable)."""
        customer_id = self._state.customer_id
        if customer_id is None:
            return 1.0
        try:
            return self._catalog.multiplier_for(customer_id)
        except KeyError:
            _LOGGER.warning(
                "PatienceService: unknown customer %r; using multiplier 1.0", customer_id
            )
            return 1.0

    def _check_low(self) -> None:
        """Emit `patience_low` the first time the round enters the impatient band."""
        if not self._low_armed:
            return
        mood = patience_mood(self._state)
        if mood != "impatient":
            return
        self._low_armed = False
        self._bus.emit(
            "patience_low",
            patience_remaining=self._state.patience_remaining,
            mood=mood,
        )


def _clamp_unit(value: float, label: str) -> float:
    """Clamp a 0.0..1.0 quality/accuracy value, logging when a caller broke it."""
    if value < 0.0 or value > 1.0:
        _LOGGER.warning("%s %r outside 0..1; clamping", label, value)
        return min(1.0, max(0.0, value))
    return value
