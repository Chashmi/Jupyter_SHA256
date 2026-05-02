import struct
import math


def binary_conversion(message):
    """Convert message to binary representation."""
    return [format(ord(char), '08b') for char in message]


def add_one_bit(binary_str):
    """Append a single '1' bit to the binary string."""
    return binary_str + '1'


def pad_to_448(binary_str_with_one):
    """Pad the binary string with zeros until it reaches 448 bits."""
    target_length = 448
    current_length = len(binary_str_with_one)
    zeros_to_add = target_length - current_length
    return binary_str_with_one + ('0' * zeros_to_add)


def add_length_encoding(padded_binary_str, original_length_bits):
    """Append the 64-bit encoding of the original message length."""
    original_length_bin = format(original_length_bits, '064b')
    return padded_binary_str + original_length_bin


def split_into_blocks(final_binary_str, block_size=32):
    """Split the binary string into blocks of specified size."""
    return [final_binary_str[i:i+block_size] for i in range(0, len(final_binary_str), block_size)]


def rightrotate(x, n):
    """Right rotate a 32-bit integer by n bits."""
    return ((x >> n) | (x << (32 - n))) & 0xFFFFFFFF


def create_message_schedule(blocks):
    """Create the 64-word message schedule from 16 32-bit blocks."""
    W = [int(b, 2) for b in blocks]
    
    for i in range(16, 64):
        s0 = (rightrotate(W[i-15], 7)) ^ (rightrotate(W[i-15], 18)) ^ (W[i-15] >> 3)
        s1 = (rightrotate(W[i-2], 17)) ^ (rightrotate(W[i-2], 19)) ^ (W[i-2] >> 10)
        new_word = (W[i-16] + s0 + W[i-7] + s1) & 0xFFFFFFFF
        W.append(new_word)
    
    return W


# SHA-256 initial hash values
H_INITIAL = [
    0x6a09e667,
    0xbb67ae85,
    0x3c6ef372,
    0xa54ff53a,
    0x510e527f,
    0x9b05688c,
    0x1f83d9ab,
    0x5be0cd19
]

# SHA-256 constants (K values)
K = [
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b,
    0x59f111f1, 0x923f82a4, 0xab1c5ed5, 0xd807aa98, 0x12835b01,
    0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7,
    0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc,
    0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152,
    0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147,
    0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc,
    0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819,
    0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116, 0x1e376c08,
    0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f,
    0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208,
    0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
]


def compress(H, W):
    """Perform SHA-256 compression on hash values using message schedule."""
    a, b, c, d, e, f, g, h = H
    
    for i in range(64):
        S1 = (rightrotate(e, 6)) ^ (rightrotate(e, 11)) ^ (rightrotate(e, 25))
        Ch = (e & f) ^ ((~e) & g)
        T1 = (h + S1 + Ch + K[i] + W[i]) & 0xFFFFFFFF
        S0 = (rightrotate(a, 2)) ^ (rightrotate(a, 13)) ^ (rightrotate(a, 22))
        Maj = (a & b) ^ (a & c) ^ (b & c)
        T2 = (S0 + Maj) & 0xFFFFFFFF

        h = g
        g = f
        f = e
        e = (d + T1) & 0xFFFFFFFF
        d = c
        c = b
        b = a
        a = (T1 + T2) & 0xFFFFFFFF
    
    return [(H[i] + val) & 0xFFFFFFFF for i, val in enumerate([a, b, c, d, e, f, g, h])]


def sha256(message):
    """Compute SHA-256 hash of a message string."""
    # Convert message to binary
    binary_value = binary_conversion(message)
    binary_str = ''.join(binary_value)
    
    # Add one bit
    binary_str_with_one = add_one_bit(binary_str)
    
    # Pad to 448 bits
    padded_binary_str = pad_to_448(binary_str_with_one)
    
    # Add length encoding (original length in bits)
    original_length_bits = len(message) * 8
    final_binary_str = add_length_encoding(padded_binary_str, original_length_bits)
    
    # Split into 32-bit blocks
    blocks = split_into_blocks(final_binary_str)
    
    # Create message schedule
    W = create_message_schedule(blocks)
    
    # Compress
    H = compress(H_INITIAL.copy(), W)
    
    # Generate final hash
    return ''.join(f'{value:08x}' for value in H)


if __name__ == "__main__":
    # Binary Conversion
    message = "hello world"
    binary_value = binary_conversion(message)
    print(binary_value)
    
    # Adding the one bit
    binary_str = ''.join(binary_value)
    binary_str_with_one = add_one_bit(binary_str)
    print(binary_str_with_one)
    
    # Padding to 448 bits
    padded_binary_str = pad_to_448(binary_str_with_one)
    print(padded_binary_str)
    
    # Adding the 64 bit encoding
    original_length = 88
    final_binary_str = add_length_encoding(padded_binary_str, original_length)
    print(final_binary_str)
    
    # Converting the 512 bit into 16 32 bit blocks
    blocks = split_into_blocks(final_binary_str)
    for idx, block in enumerate(blocks):
        print(f'Message {idx:2}: {block}')
    
    # Message Schedule 
    W = create_message_schedule(blocks)
    for idx, word in enumerate(W):
        print(f"W[{idx:2}] = {word:032b}")
    
    # Initialize working variables
    a, b, c, d, e, f, g, h = H_INITIAL
    
    # Verify initialization
    print(f"a: {a:#010x}")
    print(f"b: {b:#010x}")
    print(f"c: {c:#010x}")
    print(f"d: {d:#010x}")
    print(f"e: {e:#010x}")
    print(f"f: {f:#010x}")
    print(f"g: {g:#010x}")
    print(f"h: {h:#010x}")
    
    # Compression loop
    H = compress(H_INITIAL.copy(), W)
    
    # Final SHA-256 hash
    sha256_hash = ''.join(f'{value:08x}' for value in H)
    print(f"SHA-256 hash: {sha256_hash}")
