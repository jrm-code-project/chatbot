"""Sends newline-separated V-Bridge commands (read from stdin) over BLE.

Each stdin line is sent to the V-Bridge ESP32 and acknowledged after execution.
Requires the `bleak` package and the corresponding V-Bridge code.py.
"""
import argparse
import asyncio
import secrets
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


async def main(commands, delay_ms):
    device = await find_device()
    if device is None:
        print("Could not find the V-Bridge device.", file=sys.stderr)
        return 1

    replies = asyncio.Queue()
    pending = bytearray()

    def receive_reply(_sender, data):
        pending.extend(data)
        while b"\n" in pending:
            end = pending.index(b"\n")
            line = bytes(pending[:end]).decode("utf-8", errors="replace").rstrip("\r")
            del pending[:end + 1]
            replies.put_nowait(line)

    try:
        async with BleakClient(device, timeout=10.0) as client:
            await client.start_notify(NUS_TX, receive_reply)
            session = secrets.token_hex(4)
            await write_line(client, "H:" + session)
            try:
                ready = await wait_for_reply(replies, "READY:" + session,
                                             "READY:" + session + ":", HANDSHAKE_TIMEOUT)
            except asyncio.TimeoutError:
                raise RuntimeError("The bridge did not acknowledge the handshake; update its code.py.")
            capabilities = ready.split(":")[2:]
            if "PACED" in capabilities:
                commands = coalesce_typing(commands, TYPING_BATCH_SIZE)

            for sequence, command in enumerate(commands, 1):
                prefix = "{}:{}".format(session, sequence)
                try:
                    await write_line(client, "Q:{}:{}".format(prefix, command))
                    reply = await wait_for_reply(replies, "OK:" + prefix, "ERR:" + prefix + ":",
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
    except Exception as error:
        print("V-Bridge send failed: {}".format(error), file=sys.stderr)
        return 1

    print(f"Sent {len(commands)} commands.")
    return 0


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--delay-ms", type=int, default=50)
    args = parser.parse_args()
    lines = [line.rstrip("\r\n") for line in sys.stdin.read().split("\n")]
    sys.exit(asyncio.run(main([line for line in lines if line], max(0, args.delay_ms))))
