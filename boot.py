import board
import digitalio
import storage
import supervisor
import usb_cdc
import usb_hid

supervisor.set_usb_identification(
    manufacturer="Ergonomic",
    product="USB Keyboard"
)

# It just looks like a keyboard and mouse, not a drive.
storage.disable_usb_drive()
usb_cdc.disable()

# --------------------------------------------------------------------------
# Absolute Mouse / Tablet HID Descriptor
# Generic Desktop (0x01) -> Mouse (0x02) with Absolute X & Y (0 to 32767)
# 6-byte Input Report:
#   Byte 0: Button mask (Bit 0: Left, 1: Right, 2: Middle, 3: Back, 4: Forward)
#   Byte 1: X LSB
#   Byte 2: X MSB (0 - 32767)
#   Byte 3: Y LSB
#   Byte 4: Y MSB (0 - 32767)
#   Byte 5: Wheel (signed int8, -127 to +127)
# --------------------------------------------------------------------------
ABSOLUTE_MOUSE_REPORT_DESCRIPTOR = bytes((
    0x05, 0x01,        # USAGE_PAGE (Generic Desktop)
    0x09, 0x02,        # USAGE (Mouse)
    0xA1, 0x01,        # COLLECTION (Application)
    0x09, 0x01,        #   USAGE (Pointer)
    0xA1, 0x00,        #   COLLECTION (Physical)
    0x85, 0x02,        #     REPORT_ID (2)
    # Buttons (5 buttons + 3 bits padding = 1 byte)
    0x05, 0x09,        #     USAGE_PAGE (Button)
    0x19, 0x01,        #     USAGE_MINIMUM (Button 1)
    0x29, 0x05,        #     USAGE_MAXIMUM (Button 5)
    0x15, 0x00,        #     LOGICAL_MINIMUM (0)
    0x25, 0x01,        #     LOGICAL_MAXIMUM (1)
    0x95, 0x05,        #     REPORT_COUNT (5)
    0x75, 0x01,        #     REPORT_SIZE (1)
    0x81, 0x02,        #     INPUT (Data,Var,Abs)
    0x95, 0x01,        #     REPORT_COUNT (1)
    0x75, 0x03,        #     REPORT_SIZE (3)
    0x81, 0x03,        #     INPUT (Cnst,Var,Abs)
    # X and Y absolute coordinates (2 bytes each = 4 bytes)
    0x05, 0x01,        #     USAGE_PAGE (Generic Desktop)
    0x09, 0x30,        #     USAGE (X)
    0x09, 0x31,        #     USAGE (Y)
    0x15, 0x00,        #     LOGICAL_MINIMUM (0)
    0x26, 0xFF, 0x7F,  #     LOGICAL_MAXIMUM (32767)
    0x75, 0x10,        #     REPORT_SIZE (16)
    0x95, 0x02,        #     REPORT_COUNT (2)
    0x81, 0x02,        #     INPUT (Data,Var,Abs)
    # Scroll wheel (1 byte signed)
    0x09, 0x38,        #     USAGE (Wheel)
    0x15, 0x81,        #     LOGICAL_MINIMUM (-127)
    0x25, 0x7F,        #     LOGICAL_MAXIMUM (127)
    0x75, 0x08,        #     REPORT_SIZE (8)
    0x95, 0x01,        #     REPORT_COUNT (1)
    0x81, 0x06,        #     INPUT (Data,Var,Rel)
    0xC0,              #   END_COLLECTION
    0xC0               # END_COLLECTION
))

abs_mouse_device = usb_hid.Device(
    report_descriptor=ABSOLUTE_MOUSE_REPORT_DESCRIPTOR,
    usage_page=0x01,
    usage=0x02,
    report_ids=(0x02,),
    in_report_lengths=(6,),
    out_report_lengths=(0,),
)

# --------------------------------------------------------------------------
# Relative Mouse HID Descriptor (report ID 3; ID 2 is taken by the absolute mouse)
# 4-byte Input Report, the layout adafruit_hid.mouse.Mouse sends:
#   Byte 0: Button mask (Bit 0: Left, 1: Right, 2: Middle, 3: Back, 4: Forward)
#   Byte 1: X delta (signed int8, -127 to +127)
#   Byte 2: Y delta (signed int8, -127 to +127)
#   Byte 3: Wheel (signed int8, -127 to +127)
# --------------------------------------------------------------------------
RELATIVE_MOUSE_REPORT_DESCRIPTOR = bytes((
    0x05, 0x01,        # USAGE_PAGE (Generic Desktop)
    0x09, 0x02,        # USAGE (Mouse)
    0xA1, 0x01,        # COLLECTION (Application)
    0x09, 0x01,        #   USAGE (Pointer)
    0xA1, 0x00,        #   COLLECTION (Physical)
    0x85, 0x03,        #     REPORT_ID (3)
    # Buttons (5 buttons + 3 bits padding = 1 byte)
    0x05, 0x09,        #     USAGE_PAGE (Button)
    0x19, 0x01,        #     USAGE_MINIMUM (Button 1)
    0x29, 0x05,        #     USAGE_MAXIMUM (Button 5)
    0x15, 0x00,        #     LOGICAL_MINIMUM (0)
    0x25, 0x01,        #     LOGICAL_MAXIMUM (1)
    0x95, 0x05,        #     REPORT_COUNT (5)
    0x75, 0x01,        #     REPORT_SIZE (1)
    0x81, 0x02,        #     INPUT (Data,Var,Abs)
    0x95, 0x01,        #     REPORT_COUNT (1)
    0x75, 0x03,        #     REPORT_SIZE (3)
    0x81, 0x03,        #     INPUT (Cnst,Var,Abs)
    # X, Y and wheel relative deltas (1 signed byte each = 3 bytes)
    0x05, 0x01,        #     USAGE_PAGE (Generic Desktop)
    0x09, 0x30,        #     USAGE (X)
    0x09, 0x31,        #     USAGE (Y)
    0x09, 0x38,        #     USAGE (Wheel)
    0x15, 0x81,        #     LOGICAL_MINIMUM (-127)
    0x25, 0x7F,        #     LOGICAL_MAXIMUM (127)
    0x75, 0x08,        #     REPORT_SIZE (8)
    0x95, 0x03,        #     REPORT_COUNT (3)
    0x81, 0x06,        #     INPUT (Data,Var,Rel)
    0xC0,              #   END_COLLECTION
    0xC0               # END_COLLECTION
))

rel_mouse_device = usb_hid.Device(
    report_descriptor=RELATIVE_MOUSE_REPORT_DESCRIPTOR,
    usage_page=0x01,
    usage=0x02,
    report_ids=(0x03,),
    in_report_lengths=(4,),
    out_report_lengths=(0,),
)

# boot_device=0 prevents TinyUSB from forcing standard 3-byte boot mouse drops
usb_hid.enable((usb_hid.Device.KEYBOARD, abs_mouse_device, rel_mouse_device), boot_device=0)
