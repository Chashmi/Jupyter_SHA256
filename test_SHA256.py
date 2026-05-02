import unittest
import hashlib
from SHA256 import (
    binary_conversion,
    add_one_bit,
    pad_to_448,
    add_length_encoding,
    split_into_blocks,
    rightrotate,
    create_message_schedule,
    compress,
    sha256,
    H_INITIAL,
    K
)


class TestBinaryConversion(unittest.TestCase):
    """Tests for the binary_conversion function."""

    def test_hello_world(self):
        """Test binary conversion of 'hello world'."""
        message = "hello world"
        result = binary_conversion(message)
        expected = [format(ord(char), '08b') for char in message]
        self.assertEqual(result, expected)

    def test_empty_string(self):
        """Test binary conversion of empty string."""
        result = binary_conversion("")
        self.assertEqual(result, [])

    def test_single_character(self):
        """Test binary conversion of single character."""
        result = binary_conversion("a")
        self.assertEqual(result, ["01100001"])

    def test_special_characters(self):
        """Test binary conversion with special characters."""
        result = binary_conversion("!@#")
        expected = [format(ord(char), '08b') for char in "!@#"]
        self.assertEqual(result, expected)


class TestAddOneBit(unittest.TestCase):
    """Tests for the add_one_bit function."""

    def test_add_one_bit_basic(self):
        """Test adding one bit to a binary string."""
        result = add_one_bit("1010")
        self.assertEqual(result, "10101")

    def test_add_one_bit_empty(self):
        """Test adding one bit to empty string."""
        result = add_one_bit("")
        self.assertEqual(result, "1")

    def test_add_one_bit_zeros(self):
        """Test adding one bit to zeros."""
        result = add_one_bit("0000")
        self.assertEqual(result, "00001")


class TestPadTo448(unittest.TestCase):
    """Tests for the pad_to_448 function."""

    def test_pad_to_448_hello_world(self):
        """Test padding for 'hello world' (88 bits + 1 = 89, needs 359 zeros)."""
        binary_str = ''.join(binary_conversion("hello world"))
        binary_str_with_one = add_one_bit(binary_str)
        result = pad_to_448(binary_str_with_one)
        self.assertEqual(len(result), 448)
        self.assertTrue(result.startswith(binary_str_with_one))
        self.assertTrue(all(c == '0' for c in result[len(binary_str_with_one):]))

    def test_pad_to_448_length(self):
        """Test that padded result is always 448 bits."""
        test_strings = ["a", "ab", "abc", "test"]
        for msg in test_strings:
            binary_str = ''.join(binary_conversion(msg))
            binary_str_with_one = add_one_bit(binary_str)
            result = pad_to_448(binary_str_with_one)
            self.assertEqual(len(result), 448)


class TestAddLengthEncoding(unittest.TestCase):
    """Tests for the add_length_encoding function."""

    def test_add_length_encoding_88_bits(self):
        """Test adding 64-bit length encoding for 88 bits."""
        padded = '0' * 448
        result = add_length_encoding(padded, 88)
        self.assertEqual(len(result), 512)
        # Last 64 bits should be binary representation of 88
        length_bits = result[-64:]
        self.assertEqual(length_bits, format(88, '064b'))

    def test_add_length_encoding_increases_length(self):
        """Test that function adds exactly 64 bits."""
        padded = '1' * 448
        result = add_length_encoding(padded, 100)
        self.assertEqual(len(result), 512)


class TestSplitIntoBlocks(unittest.TestCase):
    """Tests for the split_into_blocks function."""

    def test_split_512_bits(self):
        """Test splitting 512 bits into 32-bit blocks."""
        binary_str = '1' * 512
        result = split_into_blocks(binary_str)
        self.assertEqual(len(result), 16)
        self.assertEqual(len(result[0]), 32)

    def test_split_different_block_size(self):
        """Test splitting with different block size."""
        binary_str = '1' * 64
        result = split_into_blocks(binary_str, block_size=8)
        self.assertEqual(len(result), 8)
        self.assertEqual(len(result[0]), 8)

    def test_split_non_divisible(self):
        """Test splitting when length is not divisible by block size."""
        binary_str = '1' * 33
        result = split_into_blocks(binary_str, block_size=32)
        self.assertEqual(len(result), 2)
        self.assertEqual(len(result[0]), 32)
        self.assertEqual(len(result[1]), 1)


class TestRightRotate(unittest.TestCase):
    """Tests for the rightrotate function."""

    def test_right_rotate_basic(self):
        """Test basic right rotation."""
        x = 0b10000000000000000000000000000001  # High bit and low bit set
        result = rightrotate(x, 1)
        # Should rotate to: 0b11000000000000000000000000000000
        self.assertEqual(result, 0b11000000000000000000000000000000)

    def test_right_rotate_single_bit(self):
        """Test right rotation moving single high bit to low position."""
        x = 0x80000000  # Only highest bit set
        result = rightrotate(x, 31)
        self.assertEqual(result, 1)

    def test_right_rotate_zero(self):
        """Test right rotation by 0."""
        x = 0x12345678
        result = rightrotate(x, 0)
        self.assertEqual(result, x)

    def test_right_rotate_32(self):
        """Test right rotation by 32 (full circle)."""
        x = 0x12345678
        result = rightrotate(x, 32)
        self.assertEqual(result, x)

    def test_right_rotate_known_value(self):
        """Test right rotation with known value."""
        x = 0xFFFFFFFF
        result = rightrotate(x, 15)
        self.assertEqual(result, 0xFFFFFFFF)


class TestCreateMessageSchedule(unittest.TestCase):
    """Tests for the create_message_schedule function."""

    def test_message_schedule_length(self):
        """Test that message schedule has 64 words."""
        blocks = ['0' * 32] * 16
        result = create_message_schedule(blocks)
        self.assertEqual(len(result), 64)

    def test_message_schedule_first_16(self):
        """Test that first 16 words match input blocks."""
        blocks = [format(i, '032b') for i in range(16)]
        result = create_message_schedule(blocks)
        for i in range(16):
            self.assertEqual(result[i], i)

    def test_message_schedule_expansion(self):
        """Test message schedule expansion algorithm."""
        # Use actual blocks from "hello world"
        message = "hello world"
        binary_value = binary_conversion(message)
        binary_str = ''.join(binary_value)
        binary_str_with_one = add_one_bit(binary_str)
        padded_binary_str = pad_to_448(binary_str_with_one)
        final_binary_str = add_length_encoding(padded_binary_str, len(message) * 8)
        blocks = split_into_blocks(final_binary_str)
        
        result = create_message_schedule(blocks)
        self.assertEqual(len(result), 64)
        # All values should be 32-bit integers
        for word in result:
            self.assertLessEqual(word, 0xFFFFFFFF)


class TestCompress(unittest.TestCase):
    """Tests for the compress function."""

    def test_compress_output_length(self):
        """Test that compress returns 8 hash values."""
        H = H_INITIAL.copy()
        W = [0] * 64
        result = compress(H, W)
        self.assertEqual(len(result), 8)

    def test_compress_changes_hash(self):
        """Test that compression changes the hash values."""
        H = H_INITIAL.copy()
        W = list(range(64))  # Non-zero message schedule
        result = compress(H, W)
        # Hash values should be different after compression
        self.assertNotEqual(result, H_INITIAL)


class TestSHA256(unittest.TestCase):
    """Tests for the main sha256 function."""

    def test_sha256_hello_world(self):
        """Test SHA-256 hash of 'hello world'."""
        message = "hello world"
        result = sha256(message)
        expected = hashlib.sha256(message.encode()).hexdigest()
        self.assertEqual(result, expected)

    def test_sha256_empty_string(self):
        """Test SHA-256 hash of empty string."""
        message = ""
        result = sha256(message)
        expected = hashlib.sha256(message.encode()).hexdigest()
        self.assertEqual(result, expected)

    def test_sha256_single_character(self):
        """Test SHA-256 hash of single character."""
        message = "a"
        result = sha256(message)
        expected = hashlib.sha256(message.encode()).hexdigest()
        self.assertEqual(result, expected)

    def test_sha256_multiple_characters(self):
        """Test SHA-256 hash of various strings."""
        test_cases = ["abc", "The quick brown fox jumps over the lazy dog", 
                      "1234567890", "SHA-256 test"]
        for message in test_cases:
            with self.subTest(message=message):
                result = sha256(message)
                expected = hashlib.sha256(message.encode()).hexdigest()
                self.assertEqual(result, expected)

    def test_sha256_hash_length(self):
        """Test that SHA-256 hash is always 64 hex characters (256 bits)."""
        test_messages = ["", "a", "hello world", "longer message for testing"]
        for message in test_messages:
            result = sha256(message)
            self.assertEqual(len(result), 64)

    def test_sha256_deterministic(self):
        """Test that SHA-256 produces same hash for same input."""
        message = "test message"
        hash1 = sha256(message)
        hash2 = sha256(message)
        self.assertEqual(hash1, hash2)

    def test_sha256_different_inputs(self):
        """Test that different inputs produce different hashes."""
        hash1 = sha256("message1")
        hash2 = sha256("message2")
        self.assertNotEqual(hash1, hash2)


class TestConstants(unittest.TestCase):
    """Tests for SHA-256 constants."""

    def test_h_initial_length(self):
        """Test that initial hash values have 8 elements."""
        self.assertEqual(len(H_INITIAL), 8)

    def test_k_length(self):
        """Test that K constants have 64 elements."""
        self.assertEqual(len(K), 64)

    def test_h_initial_values(self):
        """Test initial hash values are correct."""
        expected = [
            0x6a09e667,
            0xbb67ae85,
            0x3c6ef372,
            0xa54ff53a,
            0x510e527f,
            0x9b05688c,
            0x1f83d9ab,
            0x5be0cd19
        ]
        self.assertEqual(H_INITIAL, expected)


if __name__ == '__main__':
    unittest.main()
