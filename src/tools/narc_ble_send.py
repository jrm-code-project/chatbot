"""Sends newline-separated V-Bridge commands (read from stdin) over BLE.

Each stdin line is sent to the V-Bridge ESP32 and acknowledged after execution.
Requires the `bleak` package and the corresponding V-Bridge code.py.

By default the script is a thin client for a background session daemon
(`--daemon`) that owns one long-lived BLE connection, answers the firmware's
PING/PONG keepalive, reconnects automatically after a drop and exits after
IDLE_EXIT_SECONDS without requests.  Reusing the connection avoids a scan,
connect and handshake for every call.  `--one-shot` (or a daemon that cannot
be started) falls back to connecting just for this invocation.
"""
import argparse
import asyncio
import json
import secrets
import subprocess
import sys

from bleak import BleakClient, BleakScanner

NUS_RX = "6e400002-b5a3-f393-e0a9-e50e24dcca9e"
NUS_TX = "6e400003-b5a3-f393-e0a9-e50e24dcca9e"
TARGET_NAME = "V-Bridge"
TARGET_ADDR = "44:1B:F6:ED:7D:0A"
WRITE_SIZE = 20
TYPING_BATCH_SIZE = 24
HANDSHAKE_TIMEOUT = 5.0
COMMAND_TIMEOUT = 10.0
PING_TIMEOUT = 3.0
KEEPALIVE_SECONDS = 5.0
RECONNECT_BACKOFF_SECONDS = 5.0
IDLE_EXIT_SECONDS = 1800.0
DAEMON_HOST = "127.0.0.1"
DAEMON_PORT = 47653
DAEMON_START_TIMEOUT = 20.0
DAEMON_REQUEST_TIMEOUT = 300.0


def coalesce_typing(commands, limit):
    """Merge adjacent K: commands into commands of at most LIMIT characters."""
    result = []
    for command in commands:
        if (command.startswith("K:") and result and result[-1].startswith("K:")
                and len(result[-1]) + len(command) - 4 <= limit):
            result[-1] += command[2:]
        else:
            result.append(command)
    return result


async def find_device():
    device = await BleakScanner.find_device_by_address(TARGET_ADDR, timeout=8.0)
    if device is None:
        device = await BleakScanner.find_device_by_name(TARGET_NAME, timeout=8.0)
    return device


async def write_line(client, line):
    """Split a UART line into writes that fit the default BLE MTU."""
    data = (line + "\n").encode("utf-8")
    for offset in range(0, len(data), WRITE_SIZE):
        await client.write_gatt_char(NUS_RX, data[offset:offset + WRITE_SIZE], response=True)


async def wait_for_reply(replies, expected, error_prefix, timeout):
    """Ignore unrelated replies while applying a single overall timeout."""
    deadline = asyncio.get_running_loop().time() + timeout
    while True:
        remaining = deadline - asyncio.get_running_loop().time()
        if remaining <= 0:
            raise asyncio.TimeoutError
        reply = await asyncio.wait_for(replies.get(), remaining)
        if reply == expected or (error_prefix and reply.startswith(error_prefix)):
            return reply


class BridgeLink:
    """One BLE connection to the bridge: handshake, acknowledged commands and keepalive."""

    def __init__(self, device):
        self.device = device
        self.client = None
        self.replies = asyncio.Queue()
        self.pending = bytearray()
        self.session = None
        self.capabilities = []
        self.sequence = 0
        self.ping_count = 0

    def receive_reply(self, _sender, data):
        self.pending.extend(data)
        while b"\n" in self.pending:
            end = self.pending.index(b"\n")
            line = bytes(self.pending[:end]).decode("utf-8", errors="replace").rstrip("\r")
            del self.pending[:end + 1]
            self.replies.put_nowait(line)

    @property
    def connected(self):
        return self.client is not None and bool(getattr(self.client, "is_connected", True))

    async def open(self):
        self.client = BleakClient(self.device, timeout=10.0)
        await self.client.__aenter__()
        try:
            await self.client.start_notify(NUS_TX, self.receive_reply)
            self.session = secrets.token_hex(4)
            await write_line(self.client, "H:" + self.session)
            try:
                ready = await wait_for_reply(self.replies, "READY:" + self.session,
                                             "READY:" + self.session + ":", HANDSHAKE_TIMEOUT)
            except asyncio.TimeoutError:
                raise RuntimeError("The bridge did not acknowledge the handshake; update its code.py.")
            self.capabilities = ready.split(":")[2].split(",") if ready.count(":") >= 2 else []
        except BaseException:
            await self.close()
            raise

    async def close(self):
        client, self.client = self.client, None
        if client is not None:
            try:
                await client.__aexit__(None, None, None)
            except Exception:
                pass

    async def ping(self):
        """Raises when the bridge does not answer a PING (dead link)."""
        if "KEEPALIVE" not in self.capabilities:
            return
        self.ping_count += 1
        token = "{}.{}".format(self.session, self.ping_count)
        await write_line(self.client, "PING:" + token)
        await wait_for_reply(self.replies, "PONG:" + token, None, PING_TIMEOUT)

    async def send(self, commands, delay_ms):
        """Runs COMMANDS one at a time, waiting for each acknowledgement."""
        if "PACED" in self.capabilities:
            commands = coalesce_typing(commands, TYPING_BATCH_SIZE)
        for command in commands:
            self.sequence += 1
            sequence = self.sequence
            prefix = "{}:{}".format(self.session, sequence)
            try:
                await write_line(self.client, "Q:{}:{}".format(prefix, command))
                reply = await wait_for_reply(self.replies, "OK:" + prefix, "ERR:" + prefix + ":",
                                             COMMAND_TIMEOUT)
            except asyncio.TimeoutError:
                raise RuntimeError(
                    "Command {} was not acknowledged and may have already run.".format(sequence))
            except Exception as error:
                raise RuntimeError(
                    "Command {} may have partially run: {}".format(sequence, error)) from error
            if reply.startswith("ERR:"):
                raise RuntimeError(
                    "Command {} failed and may have partially run: {}".format(
                        sequence, reply.split(":", 3)[-1]))
            await asyncio.sleep(delay_ms / 1000.0)


async def main(commands, delay_ms):
    """Connects just for this call, sends COMMANDS and disconnects."""
    device = await find_device()
    if device is None:
        print("Could not find the V-Bridge device.", file=sys.stderr)
        return 1

    link = BridgeLink(device)
    try:
        await link.open()
        try:
            await link.send(commands, delay_ms)
        finally:
            await link.close()
    except Exception as error:
        print("V-Bridge send failed: {}".format(error), file=sys.stderr)
        return 1

    print(f"Sent {len(commands)} commands.")
    return 0


class Daemon:
    """Keeps one BridgeLink alive and serves command batches from local clients."""

    def __init__(self):
        self.link = None
        self.lock = asyncio.Lock()
        self.last_activity = 0.0
        self.stop = asyncio.Event()

    def touch(self):
        self.last_activity = asyncio.get_running_loop().time()

    async def ensure_link(self):
        """Caller must hold the lock."""
        if self.link is not None and self.link.connected:
            return
        await self.drop_link()
        device = await find_device()
        if device is None:
            raise RuntimeError("Could not find the V-Bridge device.")
        link = BridgeLink(device)
        await link.open()
        self.link = link

    async def drop_link(self):
        link, self.link = self.link, None
        if link is not None:
            await link.close()

    async def handle_request(self, request):
        commands = request.get("commands", [])
        delay_ms = max(0, int(request.get("delay_ms", 50)))
        async with self.lock:
            self.touch()
            try:
                await self.ensure_link()
                await self.link.send(commands, delay_ms)
            except Exception as error:
                await self.drop_link()
                return {"ok": False, "message": "V-Bridge send failed: {}".format(error)}
            finally:
                self.touch()
        return {"ok": True, "message": "Sent {} commands.".format(len(commands))}

    async def handle_client(self, reader, writer):
        try:
            line = await reader.readline()
            request = json.loads(line.decode("utf-8"))
            if request.get("op") == "stop":
                response = {"ok": True, "message": "stopping"}
                self.stop.set()
            else:
                response = await self.handle_request(request)
        except Exception as error:
            response = {"ok": False, "message": "daemon error: {}".format(error)}
        writer.write((json.dumps(response) + "\n").encode("utf-8"))
        await writer.drain()
        writer.close()

    async def keepalive_once(self):
        """Pings a live link, or re-establishes a dropped one."""
        async with self.lock:
            try:
                if self.link is not None and self.link.connected:
                    await self.link.ping()
                else:
                    await self.ensure_link()
            except Exception:
                await self.drop_link()
                return False
        return True

    async def keepalive(self):
        """Keeps the link up while idle, until IDLE_EXIT_SECONDS without requests."""
        loop = asyncio.get_running_loop()
        while not self.stop.is_set():
            try:
                await asyncio.wait_for(self.stop.wait(), KEEPALIVE_SECONDS)
            except asyncio.TimeoutError:
                pass
            if self.stop.is_set():
                break
            if loop.time() - self.last_activity > IDLE_EXIT_SECONDS:
                self.stop.set()
                break
            if not self.lock.locked() and not await self.keepalive_once():
                await asyncio.sleep(RECONNECT_BACKOFF_SECONDS)

    async def run(self):
        self.touch()
        server = await asyncio.start_server(self.handle_client, DAEMON_HOST, DAEMON_PORT)
        keepalive = asyncio.create_task(self.keepalive())
        await self.stop.wait()
        server.close()
        keepalive.cancel()
        async with self.lock:
            await self.drop_link()


async def request_daemon(request):
    """Returns the daemon's response dict; raises OSError when no daemon is listening."""
    reader, writer = await asyncio.open_connection(DAEMON_HOST, DAEMON_PORT)
    try:
        writer.write((json.dumps(request) + "\n").encode("utf-8"))
        await writer.drain()
        line = await asyncio.wait_for(reader.readline(), DAEMON_REQUEST_TIMEOUT)
        if not line:
            raise OSError("daemon closed the connection")
        return json.loads(line.decode("utf-8"))
    finally:
        writer.close()


def spawn_daemon():
    flags = 0
    if sys.platform == "win32":
        flags = subprocess.DETACHED_PROCESS | subprocess.CREATE_NEW_PROCESS_GROUP
    subprocess.Popen([sys.executable, __file__, "--daemon"], stdin=subprocess.DEVNULL,
                     stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                     creationflags=flags, close_fds=True)


async def main_via_daemon(commands, delay_ms):
    """Sends through the session daemon, starting it if needed.  Returns None when unavailable."""
    request = {"commands": commands, "delay_ms": delay_ms}
    started = False
    deadline = asyncio.get_running_loop().time() + DAEMON_START_TIMEOUT
    while True:
        try:
            response = await request_daemon(request)
            break
        except OSError:
            if asyncio.get_running_loop().time() > deadline:
                return None
            if not started:
                spawn_daemon()
                started = True
            await asyncio.sleep(0.3)
    if response["ok"]:
        print(response["message"])
        return 0
    print(response["message"], file=sys.stderr)
    return 1


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--delay-ms", type=int, default=50)
    parser.add_argument("--daemon", action="store_true",
                        help="run the long-lived connection daemon")
    parser.add_argument("--stop-daemon", action="store_true", help="ask a running daemon to exit")
    parser.add_argument("--one-shot", action="store_true",
                        help="connect only for this call instead of using the daemon")
    args = parser.parse_args()
    if args.daemon:
        asyncio.run(Daemon().run())
        sys.exit(0)
    if args.stop_daemon:
        try:
            asyncio.run(request_daemon({"op": "stop"}))
        except OSError:
            pass
        sys.exit(0)
    lines = [line.rstrip("\r\n") for line in sys.stdin.read().split("\n")]
    stdin_commands = [line for line in lines if line]
    delay = max(0, args.delay_ms)
    result = None
    if not args.one_shot:
        result = asyncio.run(main_via_daemon(stdin_commands, delay))
    if result is None:
        result = asyncio.run(main(stdin_commands, delay))
    sys.exit(result)
