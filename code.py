import asyncio
import board
import displayio
import gc
import terminalio
import time
import usb_hid

from adafruit_display_text import label
from adafruit_hid.keyboard import Keyboard
from adafruit_hid.keyboard_layout_us import KeyboardLayoutUS
from adafruit_hid.keycode import Keycode
# from adafruit_hid.mouse import Mouse

from adafruit_ble import BLERadio
from adafruit_ble.advertising.standard import ProvideServicesAdvertisement
from adafruit_ble.services.nordic import UARTService

kbd = Keyboard(usb_hid.devices)
layout = KeyboardLayoutUS(kbd)
# mouse = Mouse(usb_hid.devices)
# usb_hid.devices keeps boot.py's enable() order: absolute mouse (report ID 2), then relative (ID 3).
mouse_devices = [d for d in usb_hid.devices if d.usage_page == 1 and d.usage == 2]
mouse_device = mouse_devices[0]
# None when boot.py was skipped (e.g. safe mode) and only the default mouse exists.
rel_mouse_device = mouse_devices[1] if len(mouse_devices) > 1 else None

display = board.DISPLAY
splash = displayio.Group()
display.root_group = splash

title_lbl = label.Label(terminalio.FONT, text="V-BRIDGE // S3", color=0x00FFCC, x=4, y=10)
ble_lbl = label.Label(terminalio.FONT, text="BLE: Advertising", color=0xFFA500, x=4, y=30)
usb_lbl = label.Label(terminalio.FONT, text="USB: HID Active", color=0x00FF00, x=4, y=50)
stat_lbl = label.Label(terminalio.FONT, text="RX: 0 cmds", color=0xAAAAAA, x=4, y=70)
PLUS_IDLE_COLOR = 0x333333
PLUS_ACTIVE_COLOR = 0xFFFF00
plus_lbl = label.Label(terminalio.FONT, text="+", color=PLUS_IDLE_COLOR, x=display.width - 8, y=10)

splash.append(title_lbl)
splash.append(ble_lbl)
splash.append(usb_lbl)
splash.append(stat_lbl)
splash.append(plus_lbl)

ble = BLERadio()
uart = UARTService()
advertisement = ProvideServicesAdvertisement(uart)

report = bytearray(6)

screen_width=1920
screen_height=1200
screen_x_offset=0
screen_y_offset=0

def move_abs(pixel_x, pixel_y, screen_width, screen_height, buttons=0, wheel=0):
    # Offsets are raw HID units added after scaling; clamp to the valid 0-32767 range.
    norm_x = max(0, min(32767, int(((pixel_x / (screen_width - 1)) * 32767) + screen_x_offset)))
    norm_y = max(0, min(32767, int(((pixel_y / (screen_height - 1)) * 32767) + screen_y_offset)))

    report[0] = buttons           # 1=Left, 2=Right, 4=Middle
    report[1] = norm_x & 0xFF
    report[2] = (norm_x >> 8) & 0xFF
    report[3] = norm_y & 0xFF
    report[4] = (norm_y >> 8) & 0xFF
    report[5] = wheel & 0xFF
    mouse_device.send_report(report)

cmd_queue = []
cmd_count = 0
KEY_PRESS_SECONDS = 0.008
KEY_RELEASE_SECONDS = 0.008
BRIDGE_CAPABILITIES = "PACED,KEEPALIVE"


async def type_text(text):
    """Type TEXT with an explicit key-down and key-up dwell for every character."""
    for char in text:
        codes = layout.keycodes(char)
        kbd.press(*codes)
        await asyncio.sleep(KEY_PRESS_SECONDS)
        kbd.release_all()
        await asyncio.sleep(KEY_RELEASE_SECONDS)


async def execute_command(cmd):
    global stat_lbl
    global screen_height
    global screen_width
    global screen_x_offset
    global screen_y_offset

    if cmd.startswith("A:"):
        parts = [int(p) for p in cmd[2:].split(",") if p.strip()]
        absx = parts[0] if len(parts) > 0 else 0
        absy = parts[1] if len(parts) > 1 else 0
        buttons = parts[2] if len(parts) > 2 else 0
        wheel = parts[3] if len(parts) > 3 else 0
        move_abs(absx, absy, screen_width, screen_height, buttons, wheel)
    elif cmd.startswith("C:"):
        names = [s.strip().upper() for s in cmd[2:].split("+") if s.strip()]
        codes = [getattr(Keycode, n) for n in names if hasattr(Keycode, n)]
        if codes:
            kbd.send(*codes)
    elif cmd.startswith("K:"):
        await type_text(cmd[2:])
    elif cmd.startswith("P:"):
        kc_name = cmd[2:].upper()
        if hasattr(Keycode, kc_name):
            kbd.press(getattr(Keycode, kc_name))
    elif cmd.startswith("R:"):
        kc_name = cmd[2:].upper()
        if hasattr(Keycode, kc_name):
            kbd.release(getattr(Keycode, kc_name))
    elif cmd.startswith("S:"):
        parts = [int(p) for p in cmd[2:].split(",") if p.strip()]
        # Width/height below 2 would divide by zero in move_abs.
        if len(parts) > 0 and parts[0] >= 2:
            screen_width = parts[0]
        if len(parts) > 1 and parts[1] >= 2:
            screen_height = parts[1]
        if len(parts) > 2:
            screen_x_offset = parts[2]
        if len(parts) > 3:
            screen_y_offset = parts[3]
    elif cmd.startswith("X:"):
        report = bytes.fromhex(cmd[2:])
        if (report):
            kbd._keyboard_device.send_report(report)
    # elif cmd.startswith("M:"):
    #     parts = [int(p) for p in cmd[2:].split(",") if p.strip()]
    #     dx = parts[0] if len(parts) > 0 else 0
    #     dy = parts[1] if len(parts) > 1 else 0
    #     wheel = parts[2] if len(parts) > 2 else 0
    #     mouse.move(x=dx, y=dy, wheel=wheel)
    # elif cmd.startswith("B:"):
    #     btn = int(cmd[2:])
    #     if btn == 1:
    #         mouse.click(Mouse.LEFT_BUTTON)
    #     elif btn == 2:
    #         mouse.click(Mouse.RIGHT_BUTTON)
    #     elif btn == 3:
    #         mouse.click(Mouse.MIDDLE_BUTTON)
    elif cmd == "RELEASE":
        kbd.release_all()


async def execute_queued_command(cmd):
    """Run legacy commands or acknowledge a session-tagged command after execution."""
    if cmd.startswith("H:"):
        uart.write(("READY:" + cmd[2:] + ":" + BRIDGE_CAPABILITIES + "\n").encode("utf-8"))
    elif cmd.startswith("PING:"):
        # Keepalive: lets the host detect a dead link and keeps BLE traffic flowing.
        uart.write(("PONG:" + cmd[5:] + "\n").encode("utf-8"))
    elif cmd.startswith("Q:"):
        _, session, sequence, command = cmd.split(":", 3)
        try:
            await execute_command(command)
        except Exception as error:
            stat_lbl.text = "ERR: " + str(error)[:10]
            stat_lbl.color = 0xFF0000
            message = str(error).replace("\r", " ").replace("\n", " ")
            uart.write(("ERR:{}:{}:{}\n".format(session, sequence, message[:80])).encode("utf-8"))
        else:
            uart.write(("OK:{}:{}\n".format(session, sequence)).encode("utf-8"))
    else:
        await execute_command(cmd)


async def ble_worker():
    global cmd_count
    while True:
        ble_lbl.text = "BLE: Advertising"
        ble_lbl.color = 0xFFA500
        ble.start_advertising(advertisement)
        while not ble.connected:
            await asyncio.sleep(0.1)

        ble.stop_advertising()
        ble_lbl.text = "BLE: Connected"
        ble_lbl.color = 0x00FFFF
        pending = b""

        while ble.connected:
            updated = False
            try:
                available = uart.in_waiting
                raw = uart.read(available) if available else None
            except ConnectionError:
                break
            if raw:
                pending += raw
            while b"\n" in pending:
                raw_line, pending = pending.split(b"\n", 1)
                if raw_line.endswith(b"\r"):
                    raw_line = raw_line[:-1]
                try:
                    line = raw_line.decode("utf-8")
                    if line:
                        cmd_queue.append(line)
                        cmd_count += 1
                        updated = True
                except UnicodeError:
                    stat_lbl.text = "ERR: invalid UTF-8"
                    stat_lbl.color = 0xFF0000
            if updated:
                stat_lbl.text = "RX: " + str(cmd_count) + " cmds"
            elif not pending:
                gc.collect()
            await asyncio.sleep(0.01)

        uart.reset_input_buffer()
        cmd_queue.clear()
        # A dropped host must not leave keys held down.
        kbd.release_all()
        ble_lbl.text = "BLE: Disconnected"
        ble_lbl.color = 0xFF0000
        await asyncio.sleep(0.5)

async def usb_worker():
    while True:
        while cmd_queue:
            cmd = cmd_queue.pop(0)
            try:
                await execute_queued_command(cmd)
            except Exception as e:
                stat_lbl.text = "ERR: " + str(e)[:10]
                stat_lbl.color = 0xFF0000
            await asyncio.sleep(0.002)
        await asyncio.sleep(0.005)

PLUS_PERIOD_SECONDS = 15.0
PLUS_ARM_SECONDS = 0.5
# Each arm: one count out, then one count back (right, left, up, down).
PLUS_ARMS = ((1, 0), (-1, 0), (0, -1), (0, 1))
rel_report = bytearray(4)


def move_rel(dx, dy):
    """Send one relative mouse report moving the pointer by DX, DY counts."""
    rel_report[0] = 0
    rel_report[1] = dx & 0xFF
    rel_report[2] = dy & 0xFF
    rel_report[3] = 0
    rel_mouse_device.send_report(rel_report)


async def trace_plus():
    """Trace a one-pixel-per-arm + around the current pointer position."""
    plus_lbl.color = PLUS_ACTIVE_COLOR
    try:
        for dx, dy in PLUS_ARMS:
            move_rel(dx, dy)
            await asyncio.sleep(PLUS_ARM_SECONDS / 2)
            move_rel(-dx, -dy)
            await asyncio.sleep(PLUS_ARM_SECONDS / 2)
    finally:
        plus_lbl.color = PLUS_IDLE_COLOR


async def plus_worker():
    """Trace the + every PLUS_PERIOD_SECONDS while the relative mouse is available."""
    if rel_mouse_device is None:
        plus_lbl.text = ""
        return
    while True:
        started = time.monotonic()
        try:
            await trace_plus()
        except Exception as e:
            stat_lbl.text = "ERR: " + str(e)[:10]
            stat_lbl.color = 0xFF0000
        await asyncio.sleep(max(0, PLUS_PERIOD_SECONDS - (time.monotonic() - started)))

async def main():
    t1 = asyncio.create_task(ble_worker())
    t2 = asyncio.create_task(usb_worker())
    t3 = asyncio.create_task(plus_worker())
    await asyncio.gather(t1, t2, t3)

if __name__ == "__main__":
    asyncio.run(main())
