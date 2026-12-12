"""Hardware-free tests for the V-Bridge firmware and BLE sender."""

import asyncio
import contextlib
import importlib.util
import io
from pathlib import Path
import sys
import types
import unittest
from unittest import mock


ROOT = Path(__file__).resolve().parents[2]


def module(name, **attributes):
    result = types.ModuleType(name)
    result.__dict__.update(attributes)
    return result


class FakeLabel:
    def __init__(self, font, **attributes):
        self.__dict__.update(attributes)


class FakeKeyboard:
    def __init__(self, devices):
        self.sent = []
        self.raw_reports = []
        self.key_events = []
        self._keyboard_device = types.SimpleNamespace(
            send_report=lambda report: self.raw_reports.append(bytes(report)))

    def send(self, *codes):
        self.sent.append(codes)

    def press(self, *codes):
        self.key_events.append(("press", codes))

    def release_all(self):
        self.key_events.append(("release",))


class FakeLayout:
    def __init__(self, keyboard):
        self.typed = []
        self.fail_on = None

    def keycodes(self, char):
        if char == self.fail_on:
            raise ValueError("unavailable key")
        self.typed.append(char)
        return (char,)


class FakeRadio:
    def __init__(self):
        self.connected = False

    def start_advertising(self, advertisement):
        pass

    def stop_advertising(self):
        pass


class FakeUART:
    def __init__(self):
        self.buffer = bytearray()
        self.dropped = 0
        self.callback = None
        self.events = []
        self.drop_ok = False

    @property
    def in_waiting(self):
        return len(self.buffer)

    def read(self, size):
        data = bytes(self.buffer[:size])
        del self.buffer[:size]
        return data

    def reset_input_buffer(self):
        self.buffer.clear()

    def write(self, data):
        self.events.append(("reply", bytes(data).decode("utf-8").rstrip("\n")))
        if self.callback and not (self.drop_ok and data.startswith(b"OK:")):
            for start in range(0, len(data), 3):
                self.callback(None, data[start:start + 3])


class FakeMouse:
    usage_page = 1
    usage = 2

    def __init__(self):
        self.reports = []

    def send_report(self, report):
        self.reports.append(bytes(report))


def load_bridge():
    mouse = FakeMouse()
    label = module("adafruit_display_text.label", Label=FakeLabel)
    modules = {
        "board": module("board", DISPLAY=types.SimpleNamespace(root_group=None, width=160)),
        "displayio": module("displayio", Group=list),
        "terminalio": module("terminalio", FONT=object()),
        "usb_hid": module("usb_hid", devices=[mouse, FakeMouse()]),
        "adafruit_display_text": module("adafruit_display_text", label=label),
        "adafruit_hid": module("adafruit_hid", __path__=[]),
        "adafruit_hid.keyboard": module("adafruit_hid.keyboard", Keyboard=FakeKeyboard),
        "adafruit_hid.keyboard_layout_us": module(
            "adafruit_hid.keyboard_layout_us", KeyboardLayoutUS=FakeLayout),
        "adafruit_hid.keycode": module(
            "adafruit_hid.keycode", Keycode=type("Keycode", (), {"ENTER": 40})),
        "adafruit_ble": module("adafruit_ble", __path__=[], BLERadio=FakeRadio),
        "adafruit_ble.advertising": module("adafruit_ble.advertising", __path__=[]),
        "adafruit_ble.advertising.standard": module(
            "adafruit_ble.advertising.standard", ProvideServicesAdvertisement=lambda uart: object()),
        "adafruit_ble.services": module("adafruit_ble.services", __path__=[]),
        "adafruit_ble.services.nordic": module(
            "adafruit_ble.services.nordic", UARTService=FakeUART),
    }
    spec = importlib.util.spec_from_file_location("narc_bridge_test", ROOT / "code.py")
    bridge = importlib.util.module_from_spec(spec)
    with mock.patch.dict(sys.modules, modules):
        spec.loader.exec_module(bridge)
    bridge.KEY_PRESS_SECONDS = 0
    bridge.KEY_RELEASE_SECONDS = 0
    bridge.PLUS_ARM_SECONDS = 0
    return bridge


def load_sender():
    fake_bleak = module("bleak", BleakClient=object, BleakScanner=object)
    spec = importlib.util.spec_from_file_location(
        "narc_sender_test", ROOT / "src" / "tools" / "narc_ble_send.py")
    sender = importlib.util.module_from_spec(spec)
    with mock.patch.dict(sys.modules, {"bleak": fake_bleak}):
        spec.loader.exec_module(sender)
    return sender


class FakeClient:
    def __init__(self, bridge, *, legacy=False):
        self.bridge = bridge
        self.legacy = legacy
        self.tasks = []
        self.wire = bytearray()

    async def __aenter__(self):
        self.bridge.ble.connected = True
        if not self.legacy:
            self.tasks = [asyncio.create_task(self.bridge.ble_worker()),
                          asyncio.create_task(self.bridge.usb_worker())]
        return self

    async def __aexit__(self, *exc):
        self.bridge.ble.connected = False
        for task in self.tasks:
            task.cancel()
        await asyncio.gather(*self.tasks, return_exceptions=True)

    async def start_notify(self, characteristic, callback):
        self.bridge.uart.callback = callback

    async def write_gatt_char(self, characteristic, data, *, response):
        if not response or len(data) > 20:
            raise AssertionError("Expected acknowledged BLE writes of at most 20 bytes")
        self.wire.extend(data)
        while b"\n" in self.wire:
            end = self.wire.index(b"\n")
            line = bytes(self.wire[:end]).decode("utf-8")
            del self.wire[:end + 1]
            self.bridge.uart.events.append(("send", line))
        remaining = max(0, 64 - len(self.bridge.uart.buffer))
        self.bridge.uart.buffer.extend(data[:remaining])
        self.bridge.uart.dropped += max(0, len(data) - remaining)
        await asyncio.sleep(0)


class NarcBridgeTests(unittest.IsolatedAsyncioTestCase):
    def setUp(self):
        self.bridge = load_bridge()
        self.sender = load_sender()
        self.sender.find_device = mock.AsyncMock(return_value=object())

    async def run_sender(self, commands, *, legacy=False):
        client = FakeClient(self.bridge, legacy=legacy)
        self.sender.BleakClient = lambda device, timeout: client
        with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()) as errors:
            result = await self.sender.main(commands, 0)
        return result, errors.getvalue()

    async def test_preserves_whitespace_and_waits_for_each_command(self):
        commands = ["K:123456789012345 ", "K: A  ", "K:\t", "C:ENTER", "K:XYZ "]
        result, errors = await self.run_sender(commands)
        self.assertEqual((0, ""), (result, errors))
        self.assertEqual("123456789012345  A  \tXYZ ", "".join(self.bridge.layout.typed))
        self.assertEqual([(40,)], self.bridge.kbd.sent)
        sent = self.sender.coalesce_typing(commands, self.sender.TYPING_BATCH_SIZE)
        self.assertEqual(["K:123456789012345  A  \t", "C:ENTER", "K:XYZ "], sent)
        events = self.bridge.uart.events
        self.assertEqual(["send", "reply"] * (len(sent) + 1),
                         [kind for kind, _ in events])
        self.assertTrue(events[0][1].startswith("H:"))
        for index, command in enumerate(sent, 1):
            self.assertTrue(events[index * 2][1].endswith(":" + command))
            self.assertTrue(events[index * 2 + 1][1].endswith(":" + str(index)))

    async def test_trace_plus_moves_one_count_per_arm_and_returns(self):
        await self.bridge.trace_plus()
        self.assertEqual([], self.bridge.mouse_device.reports)
        moves = [(r[1] - 256 if r[1] > 127 else r[1], r[2] - 256 if r[2] > 127 else r[2])
                 for r in self.bridge.rel_mouse_device.reports]
        self.assertEqual([(1, 0), (-1, 0), (-1, 0), (1, 0), (0, -1), (0, 1), (0, 1), (0, -1)], moves)
        self.assertEqual(self.bridge.PLUS_IDLE_COLOR, self.bridge.plus_lbl.color)

    async def test_each_typed_key_is_pressed_then_released(self):
        result, errors = await self.run_sender(["K:a", "K:B"])
        self.assertEqual((0, ""), (result, errors))
        self.assertEqual([("press", ("a",)), ("release",), ("press", ("B",)), ("release",)],
                         self.bridge.kbd.key_events)

    async def test_firmware_without_paced_capability_keeps_commands_separate(self):
        self.bridge.BRIDGE_CAPABILITIES = ""
        result, errors = await self.run_sender(["K:a", "K:b"])
        self.assertEqual((0, ""), (result, errors))
        self.assertEqual(3, sum(kind == "send" for kind, _ in self.bridge.uart.events))
        self.assertEqual("ab", "".join(self.bridge.layout.typed))

    def test_coalescing_respects_limit_and_non_typing_commands(self):
        self.assertEqual(["K:abc", "K:d", "C:ENTER", "K:ef"],
                         self.sender.coalesce_typing(
                             ["K:a", "K:b", "K:c", "K:d", "C:ENTER", "K:e", "K:f"], 3))

    async def test_fragmented_legacy_commands_wait_for_newline(self):
        async with FakeClient(self.bridge) as client:
            await client.write_gatt_char("", b"K:before ", response=True)
            await asyncio.sleep(0.03)
            self.assertEqual([], self.bridge.layout.typed)
            await client.write_gatt_char("", b"after  \t\r\nK:end \n", response=True)
            await asyncio.sleep(0.1)
            self.assertEqual("before after  \tend ", "".join(self.bridge.layout.typed))

    async def test_long_burst_does_not_overrun_uart(self):
        commands = ["K:{:03d} payload ".format(index) for index in range(80)]
        result, errors = await self.run_sender(commands)
        self.assertEqual((0, ""), (result, errors))
        self.assertEqual("".join(command[2:] for command in commands),
                         "".join(self.bridge.layout.typed))
        self.assertEqual(0, self.bridge.uart.dropped)

    async def test_mouse_and_raw_hid_commands_still_execute(self):
        self.bridge.screen_height = 1080
        commands = ["A:1919,1079,0", "A:1919,1079,1", "A:1919,1079,0",
                    "X:0000040000000000"]
        result, errors = await self.run_sender(commands)
        self.assertEqual((0, ""), (result, errors))
        self.assertEqual([b"\x00\xff\x7f\xff\x7f\x00",
                          b"\x01\xff\x7f\xff\x7f\x00",
                          b"\x00\xff\x7f\xff\x7f\x00"],
                         self.bridge.mouse_device.reports)
        self.assertEqual([b"\x00\x00\x04\x00\x00\x00\x00\x00"],
                         self.bridge.kbd.raw_reports)

    async def test_failed_command_is_reported_without_sending_the_next(self):
        self.bridge.layout.fail_on = "!"
        result, errors = await self.run_sender(["K:A!B", "K:second"])
        self.assertEqual(1, result)
        self.assertIn("failed and may have partially run: unavailable key", errors)
        self.assertEqual("A", "".join(self.bridge.layout.typed))
        self.assertEqual(2, sum(kind == "send" for kind, _ in self.bridge.uart.events))

    async def test_missing_ack_does_not_retry_a_possibly_executed_command(self):
        self.bridge.uart.drop_ok = True
        self.sender.COMMAND_TIMEOUT = 0.05
        result, errors = await self.run_sender(["K:A", "C:ENTER"])
        self.assertEqual(1, result)
        self.assertIn("may have already run", errors)
        self.assertEqual("A", "".join(self.bridge.layout.typed))
        self.assertEqual(2, sum(kind == "send" for kind, _ in self.bridge.uart.events))

    async def test_keepalive_ping_is_answered_and_connection_is_reused(self):
        client = FakeClient(self.bridge)
        opened = []
        self.sender.BleakClient = lambda device, timeout: opened.append(1) or client
        daemon = self.sender.Daemon()
        daemon.touch()
        first = await daemon.handle_request({"commands": ["K:a"], "delay_ms": 0})
        self.assertTrue(await daemon.keepalive_once())
        second = await daemon.handle_request({"commands": ["K:b"], "delay_ms": 0})
        self.assertEqual((True, True, 1), (first["ok"], second["ok"], len(opened)))
        self.assertEqual("ab", "".join(self.bridge.layout.typed))
        self.assertIn("KEEPALIVE", daemon.link.capabilities)
        self.assertTrue(any(kind == "reply" and text.startswith("PONG:")
                            for kind, text in self.bridge.uart.events))
        await daemon.drop_link()

    async def test_daemon_reconnects_after_the_link_drops(self):
        opened = []

        def make_client(device, timeout):
            opened.append(1)
            return FakeClient(self.bridge)

        self.sender.BleakClient = make_client
        daemon = self.sender.Daemon()
        daemon.touch()
        await daemon.handle_request({"commands": ["K:a"], "delay_ms": 0})
        daemon.link.client.is_connected = False
        self.assertTrue(await daemon.keepalive_once())
        self.assertEqual(2, len(opened))
        response = await daemon.handle_request({"commands": ["K:b"], "delay_ms": 0})
        self.assertTrue(response["ok"])
        self.assertEqual("ab", "".join(self.bridge.layout.typed))
        await daemon.drop_link()

    async def test_failed_ping_drops_the_link(self):
        self.sender.BleakClient = lambda device, timeout: FakeClient(self.bridge)
        self.sender.PING_TIMEOUT = 0.05
        daemon = self.sender.Daemon()
        daemon.touch()
        await daemon.handle_request({"commands": ["K:a"], "delay_ms": 0})
        self.bridge.execute_queued_command = mock.AsyncMock()
        self.assertFalse(await daemon.keepalive_once())
        self.assertIsNone(daemon.link)

    async def test_old_firmware_is_rejected_before_sending_input(self):
        self.sender.HANDSHAKE_TIMEOUT = 0.05
        result, errors = await self.run_sender(["K:do not type"], legacy=True)
        self.assertEqual(1, result)
        self.assertIn("update its code.py", errors)
        self.assertEqual([], self.bridge.layout.typed)
        self.assertEqual(1, len(self.bridge.uart.events))
        self.assertTrue(self.bridge.uart.events[0][1].startswith("H:"))


if __name__ == "__main__":
    unittest.main()
