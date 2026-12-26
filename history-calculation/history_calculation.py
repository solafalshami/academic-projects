"""Week 12 – History Calculation, complete Arcade 3.3.3 lab.

Includes both exercises from the worksheet:
  (a) show seconds since the last collision;
  (b) lose after three collisions.

Controls: WASD/arrow keys to move, R to restart, ESC to quit.
"""

from __future__ import annotations

import math
import random
from pathlib import Path

import arcade


SCREEN_WIDTH = 800
SCREEN_HEIGHT = 600
SCREEN_TITLE = "Week 12 - History Calculation"

PLAYER_RADIUS = 20
PLAYER_SPEED = 260.0  # pixels per second
ENEMY_SPEED = 120.0
ENEMY_ACCELERATION = 320.0
NEW_BALL_INTERVAL = 3.0  # seconds
GROW_AFTER = 10.0       # seconds since last collision
WIN_AFTER = 15.0        # seconds since last collision
MAX_COLLISIONS = 3      # Exercise (b): 3 hits = Game Over
INVULNERABILITY = 0.85 # seconds of blinking after a hit
ASSET_DIR = Path(__file__).resolve().parent / "assets"

BACKGROUND = (17, 24, 44)
TEXT = (240, 246, 255)
ACCENT = (107, 225, 225)


class mainWindows(arcade.Window):
    """Window containing player, enemy balls, and movement-history logic."""

    def __init__(self):
        super().__init__(SCREEN_WIDTH, SCREEN_HEIGHT, SCREEN_TITLE)
        arcade.set_background_color(BACKGROUND)
        self.loadAssets()
        self.reset_game()

    def loadAssets(self):
        """Load included optional assets; game still works if files are missing."""
        self.characterTexture = None
        self.bgMusic = None
        self.collisionSound = None
        self.musicPlayer = None

        try:
            self.characterTexture = arcade.load_texture(ASSET_DIR / "character.png")
        except (OSError, FileNotFoundError, RuntimeError, ValueError):
            pass  # Fallback: draw a colored player circle.

        try:
            self.bgMusic = arcade.load_sound(ASSET_DIR / "background_music.wav")
            self.musicPlayer = arcade.play_sound(self.bgMusic, volume=0.16, loop=True)
        except Exception:
            pass  # Missing/unsupported audio must not stop the game.

        try:
            self.collisionSound = arcade.load_sound(ASSET_DIR / "collision.wav")
        except Exception:
            pass

    def reset_game(self):
        """Reset every gameplay variable for a fresh attempt."""
        self.playerX = SCREEN_WIDTH / 2
        self.playerY = 100.0
        self.velocityX = 0.0
        self.velocityY = 0.0
        self.acceleration = 2   # retained from the worksheet for reference
        self.heldKeys: set[int] = set()

        # The initial 1 counts prevent dividing by zero during prediction.
        self.movementCounts = {"left": 1, "right": 1, "up": 1, "down": 1}
        self.blinkDuration = INVULNERABILITY
        self.blinkCounter = 0.0
        self.isBlinking = False

        self.enemyList = [self.EnemyBall()]
        self.enemySpeed = ENEMY_SPEED
        self.timeSinceLastCollision = 0.0
        self.timeSinceLastBallAdd = 0.0
        self.collisions = 0
        self.shattered = False
        self.fragments: list[dict] = []
        self.showVictory = False
        self.gameOver = False
        self.state = "playing"
        self.victoryDelay = 0.0

    def EnemyBall(self):
        """Spawn an enemy from a random corner, initially facing the player."""
        corners = [
            (50, 50),
            (SCREEN_WIDTH - 50, 50),
            (50, SCREEN_HEIGHT - 50),
            (SCREEN_WIDTH - 50, SCREEN_HEIGHT - 50),
        ]
        sx, sy = random.choice(corners)
        dx = self.playerX - sx
        dy = self.playerY - sy
        dist = max(1.0, math.hypot(dx, dy))
        return {
            "pos": [float(sx), float(sy)],
            "vx": (dx / dist) * ENEMY_SPEED,
            "vy": (dy / dist) * ENEMY_SPEED,
            "radius": 10.0,
            "color": (
                random.randint(90, 255),
                random.randint(90, 255),
                random.randint(90, 255),
            ),
        }

    def predict_player_position(self):
        """Predict bias in movement from historical direction key presses."""
        totalMoves = sum(self.movementCounts.values())
        moveProb = {k: v / totalMoves for k, v in self.movementCounts.items()}
        predictedX = 80 * (moveProb["right"] - moveProb["left"])
        # Arcade Y increases upward, so UP - DOWN is the correct sign.
        predictedY = 80 * (moveProb["up"] - moveProb["down"])
        return [self.playerX + predictedX, self.playerY + predictedY]

    def _update_player(self, dt):
        left = arcade.key.LEFT in self.heldKeys or arcade.key.A in self.heldKeys
        right = arcade.key.RIGHT in self.heldKeys or arcade.key.D in self.heldKeys
        up = arcade.key.UP in self.heldKeys or arcade.key.W in self.heldKeys
        down = arcade.key.DOWN in self.heldKeys or arcade.key.S in self.heldKeys
        x_dir = int(right) - int(left)
        y_dir = int(up) - int(down)
        length = math.hypot(x_dir, y_dir)
        if length:
            x_dir /= length
            y_dir /= length
        self.velocityX = x_dir * PLAYER_SPEED
        self.velocityY = y_dir * PLAYER_SPEED
        self.playerX = max(50, min(SCREEN_WIDTH - 50, self.playerX + self.velocityX * dt))
        self.playerY = max(50, min(SCREEN_HEIGHT - 50, self.playerY + self.velocityY * dt))

    def _collision(self):
        """Register exactly one hit; reset enemies and collision timer."""
        self.collisions += 1
        self.timeSinceLastCollision = 0.0
        self.timeSinceLastBallAdd = 0.0
        self.isBlinking = True
        self.blinkCounter = self.blinkDuration
        self.enemyList = [self.EnemyBall()]
        self.fragments.clear()

        if self.collisionSound:
            try:
                arcade.play_sound(self.collisionSound, volume=0.55)
            except Exception:
                pass

        # EXERCISE (b): Lose after three total collisions.
        if self.collisions >= MAX_COLLISIONS:
            self.gameOver = True
            self.state = "lost"

    def _win(self):
        """Player survives 15 seconds without another collision."""
        self.state = "won"
        self.showVictory = True
        self.shattered = True
        for enemy in self.enemyList:
            for k in range(10):
                angle = math.radians(k * 36)
                self.fragments.append({
                    "x": enemy["pos"][0],
                    "y": enemy["pos"][1],
                    "vx": math.cos(angle) * 120,
                    "vy": math.sin(angle) * 120,
                    "radius": 5,
                    "color": enemy["color"],
                })

    def on_update(self, delta_time):
        dt = min(max(float(delta_time), 0.0), 0.1)

        if self.state == "won":
            self.victoryDelay += dt
            for frag in self.fragments:
                frag["x"] += frag["vx"] * dt
                frag["y"] += frag["vy"] * dt
            return
        if self.state == "lost":
            return

        self.timeSinceLastCollision += dt
        self.timeSinceLastBallAdd += dt
        self.blinkCounter = max(0.0, self.blinkCounter - dt)
        self.isBlinking = self.blinkCounter > 0
        self._update_player(dt)

        # Win check before adding further enemies.
        if self.timeSinceLastCollision >= WIN_AFTER:
            self._win()
            return

        if self.timeSinceLastCollision > GROW_AFTER:
            for enemy in self.enemyList:
                enemy["radius"] = min(enemy["radius"] + 12 * dt, 20)

        if self.timeSinceLastBallAdd >= NEW_BALL_INTERVAL:
            self.enemyList.append(self.EnemyBall())
            self.timeSinceLastBallAdd -= NEW_BALL_INTERVAL

        predictedPos = self.predict_player_position()
        for i, enemy in enumerate(self.enemyList):
            # Repel close enemies from one another.
            for j, other in enumerate(self.enemyList):
                if i == j:
                    continue
                dx = enemy["pos"][0] - other["pos"][0]
                dy = enemy["pos"][1] - other["pos"][1]
                separation = math.hypot(dx, dy)
                required = enemy["radius"] + other["radius"]
                if 0 < separation < required:
                    push = min(30 * dt, required - separation)
                    enemy["pos"][0] += (dx / separation) * push
                    enemy["pos"][1] += (dy / separation) * push

            chaseX = predictedPos[0] - enemy["pos"][0]
            chaseY = predictedPos[1] - enemy["pos"][1]
            distance = max(1, math.hypot(chaseX, chaseY))
            enemy["vx"] += (chaseX / distance) * ENEMY_ACCELERATION * dt
            enemy["vy"] += (chaseY / distance) * ENEMY_ACCELERATION * dt
            speed = math.hypot(enemy["vx"], enemy["vy"])
            if speed > self.enemySpeed:
                enemy["vx"] *= self.enemySpeed / speed
                enemy["vy"] *= self.enemySpeed / speed
            enemy["pos"][0] += enemy["vx"] * dt
            enemy["pos"][1] += enemy["vy"] * dt

            # Bounce against all four window edges.
            radius = enemy["radius"]
            if enemy["pos"][0] <= radius:
                enemy["pos"][0] = radius
                enemy["vx"] = abs(enemy["vx"])
            elif enemy["pos"][0] >= SCREEN_WIDTH - radius:
                enemy["pos"][0] = SCREEN_WIDTH - radius
                enemy["vx"] = -abs(enemy["vx"])
            if enemy["pos"][1] <= radius:
                enemy["pos"][1] = radius
                enemy["vy"] = abs(enemy["vy"])
            elif enemy["pos"][1] >= SCREEN_HEIGHT - radius:
                enemy["pos"][1] = SCREEN_HEIGHT - radius
                enemy["vy"] = -abs(enemy["vy"])

            # No repeated damage while the player is blinking.
            distToPlayer = math.hypot(
                self.playerX - enemy["pos"][0], self.playerY - enemy["pos"][1]
            )
            if not self.isBlinking and distToPlayer < PLAYER_RADIUS + radius:
                self._collision()
                break

    def on_draw(self):
        self.clear()

        # Play area decorations.
        arcade.draw_rect_outline(
            arcade.XYWH(SCREEN_WIDTH / 2, SCREEN_HEIGHT / 2, 780, 580),
            (50, 71, 100), border_width=2,
        )

        shouldDrawPlayer = (not self.isBlinking) or int(self.blinkCounter * 12) % 2 == 0
        if shouldDrawPlayer:
            if self.characterTexture is not None:
                arcade.draw_texture_rect(
                    self.characterTexture, arcade.XYWH(self.playerX, self.playerY, 48, 48)
                )
            else:
                arcade.draw_circle_filled(self.playerX, self.playerY, PLAYER_RADIUS, ACCENT)
                arcade.draw_circle_filled(self.playerX - 6, self.playerY + 4, 3, BACKGROUND)
                arcade.draw_circle_filled(self.playerX + 6, self.playerY + 4, 3, BACKGROUND)

        if not self.shattered:
            for enemy in self.enemyList:
                arcade.draw_circle_filled(
                    enemy["pos"][0], enemy["pos"][1], enemy["radius"], enemy["color"]
                )
        else:
            for frag in self.fragments:
                arcade.draw_circle_filled(frag["x"], frag["y"], frag["radius"], frag["color"])

        # EXERCISE (a): Show time elapsed since the last collision.
        arcade.draw_text(
            f"Time since last collision: {self.timeSinceLastCollision:05.1f}s",
            26, 557, TEXT, 18,
        )
        arcade.draw_text(f"Collisions: {self.collisions}/{MAX_COLLISIONS}", 26, 526, TEXT, 17)
        arcade.draw_text(
            "Move: WASD / Arrow Keys     |     Restart: R     |     Quit: ESC",
            26, 26, (178, 193, 213), 13,
        )

        total = sum(self.movementCounts.values()) - 4
        most = max(self.movementCounts, key=self.movementCounts.get).upper()
        arcade.draw_text(f"Movement history: {total} presses  |  Most used: {most}",
                         26, 499, (181, 219, 227), 12)

        if self.state == "won":
            arcade.draw_text("VICTORY!", SCREEN_WIDTH / 2, SCREEN_HEIGHT / 2 + 15,
                             (255, 215, 93), 64, anchor_x="center", anchor_y="center")
            arcade.draw_text("You survived 15 seconds without a collision!",
                             SCREEN_WIDTH / 2, SCREEN_HEIGHT / 2 - 36,
                             TEXT, 16, anchor_x="center")
            arcade.draw_text("Press R to play again", SCREEN_WIDTH / 2,
                             SCREEN_HEIGHT / 2 - 70, TEXT, 15, anchor_x="center")
        elif self.state == "lost":
            arcade.draw_text("GAME OVER", SCREEN_WIDTH / 2, SCREEN_HEIGHT / 2 + 15,
                             (255, 111, 120), 64, anchor_x="center", anchor_y="center")
            arcade.draw_text("3 collisions! Press R to try again.",
                             SCREEN_WIDTH / 2, SCREEN_HEIGHT / 2 - 45,
                             TEXT, 18, anchor_x="center")

    def on_key_press(self, key, modifiers):
        if key == arcade.key.ESCAPE:
            self.close()
            return
        if key == arcade.key.R and self.state != "playing":
            self.reset_game()
            return
        if self.state != "playing" or key in self.heldKeys:
            return

        directions = {
            arcade.key.LEFT: "left", arcade.key.A: "left",
            arcade.key.RIGHT: "right", arcade.key.D: "right",
            arcade.key.UP: "up", arcade.key.W: "up",
            arcade.key.DOWN: "down", arcade.key.S: "down",
        }
        if key in directions:
            self.heldKeys.add(key)
            self.movementCounts[directions[key]] += 1

    def on_key_release(self, key, modifiers):
        self.heldKeys.discard(key)

    def on_close(self):
        if self.musicPlayer is not None:
            try:
                arcade.stop_sound(self.musicPlayer)
            except Exception:
                pass
        super().on_close()


def main():
    mainWindows()
    arcade.run()


if __name__ == "__main__":
    main()
