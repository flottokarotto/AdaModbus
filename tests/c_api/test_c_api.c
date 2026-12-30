/**
 * @file test_c_api.c
 * @brief Comprehensive unit & loopback tests for the AdaModbus C API
 * @license MIT
 */

#ifdef _WIN32
#include <windows.h>
#else
#include <pthread.h>
#endif
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "ada_modbus.h"
#include "ada_modbus_serial.h"
#include "ada_modbus_sunspec.h"

static int g_run = 0;
static int g_passed = 0;
static int g_failed = 0;

static void check(const char* name, int cond) {
    g_run++;
    if (cond) {
        g_passed++;
        printf("  [PASS] %s\n", name);
    } else {
        g_failed++;
        printf("  [FAIL] %s\n", name);
    }
}

/*============================================================================
 * Slave test callbacks
 *============================================================================*/

typedef struct {
    uint8_t  coils[64];
    uint8_t  discrete[64];
    uint16_t holding[64];
    uint16_t input[64];
    uint16_t sunspec[269];
    int      call_count;
    int      return_bad_status;
} slave_ctx_t;

static float abs_f(float x) {
    return x < 0.0f ? -x : x;
}

static void put_sunspec_str(uint16_t* regs, int reg_count, const char* s) {
    size_t len = strlen(s);
    for (int i = 0; i < reg_count; i++) {
        uint8_t hi = ((size_t)(i * 2) < len) ? (uint8_t)s[i * 2] : 0;
        uint8_t lo = ((size_t)(i * 2 + 1) < len) ? (uint8_t)s[i * 2 + 1] : 0;
        regs[i] = (uint16_t)(((uint16_t)hi << 8) | lo);
    }
}

static void init_sunspec_map(uint16_t* s) {
    memset(s, 0, 269 * sizeof(uint16_t));

    /* Base 40000..40001: "SunS" */
    s[0] = 0x5375;
    s[1] = 0x6E53;

    /* Model 1: Common (addr 40002, len 64, data 40004..40067 -> s[4..67]) */
    s[2] = 1;
    s[3] = 64;
    put_sunspec_str(&s[4 + 0], 16, "AdaModbus");
    put_sunspec_str(&s[4 + 16], 16, "TestInv-3P");
    put_sunspec_str(&s[4 + 40], 8, "3.1.0");
    put_sunspec_str(&s[4 + 48], 16, "SN123456");

    /* Model 103: Inverter (addr 40068, len 50, data 40070..40119 -> s[70..119]) */
    s[68] = 103;
    s[69] = 50;
    s[70 + 0] = 150;              /* AC Current = 15.0 A */
    s[70 + 4] = (uint16_t)-1;     /* I_SF */
    s[70 + 8] = 2305;             /* AC Voltage = 230.5 V */
    s[70 + 11] = (uint16_t)-1;    /* V_SF */
    s[70 + 12] = 3450;            /* AC Power = 3450.0 W */
    s[70 + 13] = 0;               /* P_SF */
    s[70 + 14] = 5000;            /* AC Freq = 50.0 Hz */
    s[70 + 15] = (uint16_t)-2;    /* F_SF */
    s[70 + 22] = 0x0001;          /* Energy hi (100000 Wh = 0x000186A0) */
    s[70 + 23] = 0x86A0;          /* Energy lo */
    s[70 + 24] = 0;               /* Energy_SF */
    s[70 + 25] = 100;             /* DC Current = 10.0 A */
    s[70 + 26] = (uint16_t)-1;    /* DCI_SF */
    s[70 + 27] = 3600;            /* DC Voltage = 360.0 V */
    s[70 + 28] = (uint16_t)-1;    /* DCV_SF */
    s[70 + 29] = 3600;            /* DC Power = 3600.0 W */
    s[70 + 30] = 0;               /* DCW_SF */
    s[70 + 31] = 325;             /* Cabinet Temp = 32.5 C */
    s[70 + 35] = (uint16_t)-1;    /* Temp_SF */
    s[70 + 36] = 4;               /* Operating state = RUNNING/MPPT */

    /* Model 203: Meter (addr 40120, len 55, data 40122..40176 -> s[122..176]) */
    s[120] = 203;
    s[121] = 55;
    s[122 + 0] = 120;             /* Total A = 12.0 */
    s[122 + 1] = 40;              /* L1 A = 4.0 */
    s[122 + 2] = 40;              /* L2 A = 4.0 */
    s[122 + 3] = 40;              /* L3 A = 4.0 */
    s[122 + 4] = (uint16_t)-1;    /* A_SF */
    s[122 + 5] = 2300;            /* Total V = 230.0 */
    s[122 + 6] = 2300;            /* L1 V = 230.0 */
    s[122 + 7] = 2300;            /* L2 V = 230.0 */
    s[122 + 8] = 2300;            /* L3 V = 230.0 */
    s[122 + 13] = (uint16_t)-1;   /* V_SF */
    s[122 + 14] = 5000;           /* Hz = 50.0 */
    s[122 + 15] = (uint16_t)-2;   /* Hz_SF */
    s[122 + 16] = (uint16_t)-1500;/* Total W = -1500.0 */
    s[122 + 17] = (uint16_t)-500; /* L1 W = -500.0 */
    s[122 + 18] = (uint16_t)-500; /* L2 W = -500.0 */
    s[122 + 19] = (uint16_t)-500; /* L3 W = -500.0 */
    s[122 + 20] = 0;              /* W_SF */
    s[122 + 21] = 1550;           /* VA = 1550.0 */
    s[122 + 25] = 0;              /* VA_SF */
    s[122 + 26] = 200;            /* VAR = 200.0 */
    s[122 + 30] = 0;              /* VAR_SF */
    s[122 + 31] = 97;             /* PF = 0.97 */
    s[122 + 35] = (uint16_t)-2;   /* PF_SF */
    s[122 + 36] = 0;              /* Export Wh hi */
    s[122 + 37] = 10000;          /* Export Wh lo */
    s[122 + 44] = 0;              /* Import Wh hi */
    s[122 + 45] = 20000;          /* Import Wh lo */
    s[122 + 52] = 0;              /* Wh_SF */

    /* Model 124: Storage (addr 40177, len 24, data 40179..40202 -> s[179..202]) */
    s[177] = 124;
    s[178] = 24;
    s[179 + 0] = 5000;            /* WChaMax = 5000.0 W */
    s[179 + 6] = 850;             /* ChaState = 85.0 % */
    s[179 + 8] = 512;             /* InBatV = 51.2 V */
    s[179 + 9] = 4;               /* ChaSt = 4 */
    s[179 + 16] = 0;              /* WChaMax_SF */
    s[179 + 20] = (uint16_t)-1;   /* ChaState_SF */
    s[179 + 22] = (uint16_t)-1;   /* InBatV_SF */

    /* Model 802: Battery Base (addr 40203, len 62, data 40205..40266 -> s[205..266]) */
    s[203] = 802;
    s[204] = 62;
    s[205 + 1] = 10000;           /* WHRtg = 10000.0 Wh */
    s[205 + 2] = 4000;            /* WChaRteMax = 4000.0 W */
    s[205 + 3] = 4500;            /* WDisChaRteMax = 4500.0 W */
    s[205 + 9] = 725;             /* SoC = 72.5 % */
    s[205 + 11] = 980;            /* SoH = 98.0 % */
    s[205 + 12] = 0;              /* NCyc hi */
    s[205 + 13] = 250;            /* NCyc lo */
    s[205 + 20] = 7;              /* State = Charging (enum pos 6) */
    s[205 + 32] = 520;            /* V = 52.0 V */
    s[205 + 35] = 335;            /* CellVMax = 3.35 V */
    s[205 + 38] = 332;            /* CellVMin = 3.32 V */
    s[205 + 42] = 200;            /* A = 20.0 A */
    s[205 + 45] = 1040;           /* W = 1040.0 W */
    s[205 + 51] = 0;              /* WHRtg_SF */
    s[205 + 52] = 0;              /* WRate_SF */
    s[205 + 54] = (uint16_t)-1;   /* SoC_SF */
    s[205 + 56] = (uint16_t)-1;   /* SoH_SF */
    s[205 + 57] = (uint16_t)-1;   /* V_SF */
    s[205 + 58] = (uint16_t)-2;   /* CellV_SF */
    s[205 + 59] = (uint16_t)-1;   /* A_SF */
    s[205 + 61] = 0;              /* W_SF */

    /* End marker at 40267..40268 */
    s[267] = 0xFFFF;
    s[268] = 0;
}

static modbus_status_t cb_read_coils(void* user_data,
                                     uint16_t start_address,
                                     uint16_t quantity,
                                     uint8_t* values) {
    slave_ctx_t* ctx = (slave_ctx_t*)user_data;
    ctx->call_count++;
    if ((uint32_t)start_address + quantity > 64) {
        return MODBUS_EXCEPTION_ILLEGAL_ADDRESS;
    }
    int bytes = modbus_coil_bytes((int)quantity);
    memset(values, 0, (size_t)bytes);
    for (uint16_t i = 0; i < quantity; i++) {
        modbus_set_coil(values, (int)i, ctx->coils[start_address + i]);
    }
    return MODBUS_SUCCESS;
}

static modbus_status_t cb_read_di(void* user_data,
                                  uint16_t start_address,
                                  uint16_t quantity,
                                  uint8_t* values) {
    slave_ctx_t* ctx = (slave_ctx_t*)user_data;
    ctx->call_count++;
    if ((uint32_t)start_address + quantity > 64) {
        return MODBUS_EXCEPTION_ILLEGAL_ADDRESS;
    }
    int bytes = modbus_coil_bytes((int)quantity);
    memset(values, 0, (size_t)bytes);
    for (uint16_t i = 0; i < quantity; i++) {
        modbus_set_coil(values, (int)i, ctx->discrete[start_address + i]);
    }
    return MODBUS_SUCCESS;
}

static modbus_status_t cb_read_hr(void* user_data,
                                  uint16_t start_address,
                                  uint16_t quantity,
                                  uint16_t* values) {
    slave_ctx_t* ctx = (slave_ctx_t*)user_data;
    ctx->call_count++;
    if (ctx->return_bad_status) {
        /* Non-exception internal status code (e.g. TIMEOUT=1) must map to Exception 04 */
        return MODBUS_TIMEOUT;
    }
    if ((uint32_t)start_address + quantity <= 64) {
        for (uint16_t i = 0; i < quantity; i++) {
            values[i] = ctx->holding[start_address + i];
        }
        return MODBUS_SUCCESS;
    }
    if (start_address >= 40000 &&
        (uint32_t)start_address + quantity <= 40000U + 269U) {
        for (uint16_t i = 0; i < quantity; i++) {
            values[i] = ctx->sunspec[start_address - 40000U + i];
        }
        return MODBUS_SUCCESS;
    }
    return MODBUS_EXCEPTION_ILLEGAL_ADDRESS;
}

static modbus_status_t cb_read_ir(void* user_data,
                                  uint16_t start_address,
                                  uint16_t quantity,
                                  uint16_t* values) {
    slave_ctx_t* ctx = (slave_ctx_t*)user_data;
    ctx->call_count++;
    if ((uint32_t)start_address + quantity > 64) {
        return MODBUS_EXCEPTION_ILLEGAL_ADDRESS;
    }
    for (uint16_t i = 0; i < quantity; i++) {
        values[i] = ctx->input[start_address + i];
    }
    return MODBUS_SUCCESS;
}

static modbus_status_t cb_write_sc(void* user_data,
                                   uint16_t address,
                                   int value) {
    slave_ctx_t* ctx = (slave_ctx_t*)user_data;
    ctx->call_count++;
    if (address >= 64) {
        return MODBUS_EXCEPTION_ILLEGAL_ADDRESS;
    }
    ctx->coils[address] = value ? 1 : 0;
    return MODBUS_SUCCESS;
}

static modbus_status_t cb_write_sr(void* user_data,
                                   uint16_t address,
                                   uint16_t value) {
    slave_ctx_t* ctx = (slave_ctx_t*)user_data;
    ctx->call_count++;
    if (address >= 64) {
        return MODBUS_EXCEPTION_ILLEGAL_ADDRESS;
    }
    ctx->holding[address] = value;
    return MODBUS_SUCCESS;
}

static modbus_status_t cb_write_mc(void* user_data,
                                   uint16_t start_address,
                                   uint16_t quantity,
                                   const uint8_t* values) {
    slave_ctx_t* ctx = (slave_ctx_t*)user_data;
    ctx->call_count++;
    if ((uint32_t)start_address + quantity > 64) {
        return MODBUS_EXCEPTION_ILLEGAL_ADDRESS;
    }
    for (uint16_t i = 0; i < quantity; i++) {
        ctx->coils[start_address + i] = (uint8_t)(modbus_get_coil(values, (int)i) ? 1 : 0);
    }
    return MODBUS_SUCCESS;
}

static modbus_status_t cb_write_mr(void* user_data,
                                   uint16_t start_address,
                                   uint16_t quantity,
                                   const uint16_t* values) {
    slave_ctx_t* ctx = (slave_ctx_t*)user_data;
    ctx->call_count++;
    if ((uint32_t)start_address + quantity > 64) {
        return MODBUS_EXCEPTION_ILLEGAL_ADDRESS;
    }
    for (uint16_t i = 0; i < quantity; i++) {
        ctx->holding[start_address + i] = values[i];
    }
    return MODBUS_SUCCESS;
}

static uint8_t ascii_lrc(const uint8_t* data, int len) {
    unsigned int sum = 0;
    for (int i = 0; i < len; i++) {
        sum += data[i];
    }
    return (uint8_t)((-(int)(sum & 0xFF)) & 0xFF);
}

static int build_ascii_frame(const uint8_t* pdu_with_addr, int raw_len, uint8_t* out) {
    static const char hex[] = "0123456789ABCDEF";
    int pos = 0;
    out[pos++] = ':';
    for (int i = 0; i < raw_len; i++) {
        out[pos++] = (uint8_t)hex[(pdu_with_addr[i] >> 4) & 0x0F];
        out[pos++] = (uint8_t)hex[pdu_with_addr[i] & 0x0F];
    }
    uint8_t lrc = ascii_lrc(pdu_with_addr, raw_len);
    out[pos++] = (uint8_t)hex[(lrc >> 4) & 0x0F];
    out[pos++] = (uint8_t)hex[lrc & 0x0F];
    out[pos++] = '\r';
    out[pos++] = '\n';
    return pos;
}

static uint16_t rtu_crc16(const uint8_t* data, int len) {
    uint16_t crc = 0xFFFF;
    for (int i = 0; i < len; i++) {
        crc ^= data[i];
        for (int b = 0; b < 8; b++) {
            if (crc & 1) {
                crc = (uint16_t)((crc >> 1) ^ 0xA001);
            } else {
                crc >>= 1;
            }
        }
    }
    return crc;
}

/*============================================================================
 * Loopback TCP server thread
 *============================================================================*/

typedef struct {
    modbus_tcp_handle_t   server;
    modbus_slave_handle_t slave;
    int                   ok;
} server_arg_t;

#ifdef _WIN32
static DWORD WINAPI server_thread_fn(LPVOID arg) {
#else
static void* server_thread_fn(void* arg) {
#endif
    server_arg_t* sa = (server_arg_t*)arg;
    modbus_tcp_handle_t client = NULL;
    uint8_t req[260];
    uint8_t resp[260];
    int req_len = 0;

    if (modbus_tcp_accept(sa->server, &client) != MODBUS_SUCCESS || client == NULL) {
#ifdef _WIN32
        return 0;
#else
        return NULL;
#endif
    }

    for (;;) {
        modbus_status_t st = modbus_tcp_receive_frame(client, req, (int)sizeof(req), 3000, &req_len);
        if (st != MODBUS_SUCCESS || req_len <= 0) {
            break;
        }
        int resp_len = modbus_slave_process(sa->slave, req, req_len, resp, (int)sizeof(resp));
        if (resp_len > 0 && modbus_tcp_send_frame(client, resp, resp_len) == MODBUS_SUCCESS) {
            sa->ok = 1;
        } else {
            break;
        }
    }

    modbus_tcp_disconnect(client);
    modbus_tcp_destroy(client);
#ifdef _WIN32
    return 0;
#else
    return NULL;
#endif
}

/*============================================================================
 * Test groups
 *============================================================================*/

static void test_strings_and_helpers(void) {
    printf("Test: Version, Status Strings, and Coil Helpers\n");

    const char* v1 = modbus_version();
    const char* v2 = modbus_version();
    check("modbus_version returns 3.1.0", v1 != NULL && strcmp(v1, "3.1.0") == 0);
    check("modbus_version returns stable static ptr", v1 == v2);

    int all_ok = 1;
    for (int i = 0; i <= 16; i++) {
        const char* s = modbus_status_string((modbus_status_t)i);
        if (s == NULL || strlen(s) == 0) {
            all_ok = 0;
        }
    }
    check("modbus_status_string(0..16) valid", all_ok);

    const char* u1 = modbus_status_string((modbus_status_t)-1);
    const char* u2 = modbus_status_string((modbus_status_t)999);
    check("modbus_status_string out-of-range safe",
          u1 != NULL && strcmp(u1, "Unknown Status") == 0 &&
          u2 != NULL && strcmp(u2, "Unknown Status") == 0);

    uint8_t coils[2] = {0, 0};
    modbus_set_coil(NULL, 0, 1);
    modbus_set_coil(coils, -1, 1);
    check("modbus_get_coil(NULL/neg) returns 0",
          modbus_get_coil(NULL, 0) == 0 && modbus_get_coil(coils, -1) == 0);
    check("modbus_coil_bytes(<=0) returns 0",
          modbus_coil_bytes(0) == 0 && modbus_coil_bytes(-5) == 0);
    check("modbus_coil_bytes(9) returns 2", modbus_coil_bytes(9) == 2);

    modbus_set_coil(coils, 7, 1);
    modbus_set_coil(coils, 8, 1);
    check("modbus_set/get_coil bit 7 & 8",
          modbus_get_coil(coils, 7) == 1 && modbus_get_coil(coils, 8) == 1 &&
          modbus_get_coil(coils, 6) == 0);
    modbus_set_coil(coils, 7, 0);
    check("modbus_set_coil clear bit 7", modbus_get_coil(coils, 7) == 0);
}

static void test_null_and_bounds_guards(void) {
    printf("Test: Null Pointer & Bounds Validation\n");

    const char* err_null = modbus_tcp_last_error(NULL);
    check("modbus_tcp_last_error(NULL) static msg",
          err_null != NULL && strlen(err_null) > 0);
    check("modbus_tcp_state(NULL) == ERROR",
          modbus_tcp_state(NULL) == MODBUS_STATE_ERROR);

    check("modbus_tcp_connect(NULL) rejected",
          modbus_tcp_connect(NULL, "127.0.0.1", 502, 100) == MODBUS_INVALID_REQUEST);

    modbus_tcp_handle_t tcp = modbus_tcp_create();
    check("modbus_tcp_create non-NULL", tcp != NULL);
    check("modbus_tcp_connect(NULL host) rejected",
          modbus_tcp_connect(tcp, NULL, 502, 100) == MODBUS_INVALID_REQUEST);
    check("modbus_tcp_connect(port 0) rejected",
          modbus_tcp_connect(tcp, "127.0.0.1", 0, 100) == MODBUS_INVALID_REQUEST);
    check("modbus_tcp_connect(port 70000) rejected",
          modbus_tcp_connect(tcp, "127.0.0.1", 70000, 100) == MODBUS_INVALID_REQUEST);
    check("modbus_tcp_connect(timeout -1) rejected",
          modbus_tcp_connect(tcp, "127.0.0.1", 502, -1) == MODBUS_INVALID_REQUEST);
    check("modbus_tcp_listen(port 0) rejected",
          modbus_tcp_listen(tcp, 0) == MODBUS_INVALID_REQUEST);
    check("modbus_tcp_listen(port 70000) rejected",
          modbus_tcp_listen(tcp, 70000) == MODBUS_INVALID_REQUEST);

    const char* e1 = modbus_tcp_last_error(tcp);
    const char* e2 = modbus_tcp_last_error(tcp);
    check("modbus_tcp_last_error(live) returns stable buf", e1 != NULL && e1 == e2);

    check("modbus_master_create(NULL tcp) == NULL",
          modbus_master_create(NULL, MODBUS_MODE_TCP, 1, 1000) == NULL);
    check("modbus_master_create(invalid mode) == NULL",
          modbus_master_create(tcp, (modbus_protocol_mode_t)99, 1, 1000) == NULL);
    check("modbus_master_create(neg timeout) == NULL",
          modbus_master_create(tcp, MODBUS_MODE_TCP, 1, -1) == NULL);
    check("modbus_master_create(RTU unit 250) == NULL",
          modbus_master_create(tcp, MODBUS_MODE_RTU, 250, 1000) == NULL);

    modbus_master_handle_t m = modbus_master_create(tcp, MODBUS_MODE_TCP, 1, 1000);
    check("modbus_master_create(valid) non-NULL", m != NULL);

    uint16_t regs[125] = {0};
    uint8_t bits[250] = {0};
    check("read_hr(NULL handle) rejected",
          modbus_read_holding_registers(NULL, 1, 0, 1, regs, 100) == MODBUS_INVALID_REQUEST);
    check("read_hr(NULL values) rejected",
          modbus_read_holding_registers(m, 1, 0, 1, NULL, 100) == MODBUS_INVALID_REQUEST);
    check("read_hr(qty 0) rejected",
          modbus_read_holding_registers(m, 1, 0, 0, regs, 100) == MODBUS_INVALID_REQUEST);
    check("read_hr(qty 126) rejected",
          modbus_read_holding_registers(m, 1, 0, 126, regs, 100) == MODBUS_INVALID_REQUEST);
    check("read_hr(timeout -1) rejected",
          modbus_read_holding_registers(m, 1, 0, 1, regs, -1) == MODBUS_INVALID_REQUEST);
    check("write_mr(qty 0) rejected",
          modbus_write_multiple_registers(m, 1, 0, 0, regs, 100) == MODBUS_INVALID_REQUEST);
    check("write_mr(qty 124) rejected",
          modbus_write_multiple_registers(m, 1, 0, 124, regs, 100) == MODBUS_INVALID_REQUEST);
    check("read_coils(qty 0) rejected",
          modbus_read_coils(m, 1, 0, 0, bits, 100) == MODBUS_INVALID_REQUEST);
    check("read_coils(qty 2001) rejected",
          modbus_read_coils(m, 1, 0, 2001, bits, 100) == MODBUS_INVALID_REQUEST);
    check("write_mc(qty 0) rejected",
          modbus_write_multiple_coils(m, 1, 0, 0, bits, 100) == MODBUS_INVALID_REQUEST);
    check("write_mc(qty 1969) rejected",
          modbus_write_multiple_coils(m, 1, 0, 1969, bits, 100) == MODBUS_INVALID_REQUEST);

    int rx_len = 99;
    check("tcp_receive_frame(buf_size 7) rejected",
          modbus_tcp_receive_frame(tcp, bits, 7, 100, &rx_len) == MODBUS_INVALID_REQUEST && rx_len == 0);
    check("tcp_send_frame(len 0) rejected",
          modbus_tcp_send_frame(tcp, bits, 0) == MODBUS_INVALID_REQUEST);
    check("tcp_send_frame(len 261) rejected",
          modbus_tcp_send_frame(tcp, bits, 261) == MODBUS_INVALID_REQUEST);

    /* Serial guards */
    modbus_serial_handle_t ser = modbus_serial_create();
    check("modbus_serial_create non-NULL", ser != NULL);
    check("serial_last_error(NULL) safe", modbus_serial_last_error(NULL) != NULL);
    check("serial_open(NULL port) rejected",
          modbus_serial_open(ser, NULL, 9600, 8, MODBUS_PARITY_NONE, MODBUS_STOP_1) == MODBUS_INVALID_REQUEST);
    check("serial_open(bad baud) rejected",
          modbus_serial_open(ser, "/dev/null", 12345, 8, MODBUS_PARITY_NONE, MODBUS_STOP_1) == MODBUS_INVALID_REQUEST);
    check("serial_open(bad data bits) rejected",
          modbus_serial_open(ser, "/dev/null", 9600, 5, MODBUS_PARITY_NONE, MODBUS_STOP_1) == MODBUS_INVALID_REQUEST);
    check("serial_open(bad parity) rejected",
          modbus_serial_open(ser, "/dev/null", 9600, 8, 9, MODBUS_STOP_1) == MODBUS_INVALID_REQUEST);
    check("serial_open(bad stop bits) rejected",
          modbus_serial_open(ser, "/dev/null", 9600, 8, MODBUS_PARITY_NONE, 3) == MODBUS_INVALID_REQUEST);

    check("rtu_master_create(NULL serial) == NULL",
          modbus_rtu_master_create(NULL, 1, 1000) == NULL);
    check("rtu_master_create(unit 250) == NULL",
          modbus_rtu_master_create(ser, 250, 1000) == NULL);
    check("rtu_master_create(timeout -1) == NULL",
          modbus_rtu_master_create(ser, 1, -1) == NULL);

    modbus_rtu_master_handle_t rm = modbus_rtu_master_create(ser, 1, 1000);
    check("rtu_master_create(valid) non-NULL", rm != NULL);
    check("rtu_read_hr(NULL values) rejected",
          modbus_rtu_read_holding_registers(rm, 1, 0, 1, NULL, 100) == MODBUS_INVALID_REQUEST);
    check("rtu_read_hr(qty 0) rejected",
          modbus_rtu_read_holding_registers(rm, 1, 0, 0, regs, 100) == MODBUS_INVALID_REQUEST);
    check("rtu_read_hr(qty 126) rejected",
          modbus_rtu_read_holding_registers(rm, 1, 0, 126, regs, 100) == MODBUS_INVALID_REQUEST);
    check("rtu_read_hr(timeout -1) rejected",
          modbus_rtu_read_holding_registers(rm, 1, 0, 1, regs, -1) == MODBUS_INVALID_REQUEST);
    check("rtu_read_hr(slave 250) rejected",
          modbus_rtu_read_holding_registers(rm, 250, 0, 1, regs, 100) == MODBUS_INVALID_REQUEST);

    /* SunSpec NULL guards */
    sunspec_model_header_t hdr;
    sunspec_common_t com;
    sunspec_inverter_t inv;
    sunspec_meter_t mtr;
    sunspec_battery_t bat;
    check("sunspec_check(NULL) rejected",
          sunspec_check(NULL, 1, 40000) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_model_header(NULL hdr) rejected",
          sunspec_read_model_header(m, 1, 40000, NULL) == MODBUS_INVALID_REQUEST);
    check("sunspec_find_model(NULL) rejected",
          sunspec_find_model(NULL, 1, 40002, 103, &hdr) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_common(NULL data) rejected",
          sunspec_read_common(m, 1, 40002, NULL) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_inverter(NULL data) rejected",
          sunspec_read_inverter(m, 1, 40002, NULL) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_meter(NULL data) rejected",
          sunspec_read_meter(m, 1, 40002, NULL) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_battery(NULL data) rejected",
          sunspec_read_battery(m, 1, 40002, NULL) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_common(overflow addr) rejected",
          sunspec_read_common(m, 1, 65500, &com) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_inverter(overflow addr) rejected",
          sunspec_read_inverter(m, 1, 65500, &inv) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_meter(overflow addr) rejected",
          sunspec_read_meter(m, 1, 65500, &mtr) == MODBUS_INVALID_REQUEST);
    check("sunspec_read_battery(overflow addr) rejected",
          sunspec_read_battery(m, 1, 65535, &bat) == MODBUS_INVALID_REQUEST);

    modbus_rtu_master_destroy(rm);
    modbus_serial_destroy(ser);
    modbus_master_destroy(m);
    modbus_tcp_destroy(tcp);
}

static void test_slave_modes_and_isolation(void) {
    printf("Test: Slave Process (RTU, TCP, >260B ASCII, Callback Isolation)\n");

    slave_ctx_t ctx_a;
    slave_ctx_t ctx_b;
    memset(&ctx_a, 0, sizeof(ctx_a));
    memset(&ctx_b, 0, sizeof(ctx_b));
    ctx_a.holding[0] = 0x1111;
    ctx_a.holding[1] = 0x2222;
    ctx_b.holding[0] = 0xAAAA;
    ctx_b.holding[1] = 0xBBBB;

    modbus_slave_callbacks_t cb_a;
    modbus_slave_callbacks_t cb_b;
    memset(&cb_a, 0, sizeof(cb_a));
    memset(&cb_b, 0, sizeof(cb_b));
    cb_a.user_data = &ctx_a;
    cb_a.read_holding_registers = cb_read_hr;
    cb_a.write_multiple_registers = cb_write_mr;
    cb_b.user_data = &ctx_b;
    cb_b.read_holding_registers = cb_read_hr;

    check("slave_create(NULL callbacks) == NULL",
          modbus_slave_create(MODBUS_MODE_RTU, 1, NULL) == NULL);
    check("slave_create(invalid mode) == NULL",
          modbus_slave_create((modbus_protocol_mode_t)99, 1, &cb_a) == NULL);
    check("slave_create(RTU unit 0) == NULL",
          modbus_slave_create(MODBUS_MODE_RTU, 0, &cb_a) == NULL);

    modbus_slave_handle_t s_rtu_a = modbus_slave_create(MODBUS_MODE_RTU, 1, &cb_a);
    modbus_slave_handle_t s_rtu_b = modbus_slave_create(MODBUS_MODE_RTU, 1, &cb_b);
    modbus_slave_handle_t s_ascii = modbus_slave_create(MODBUS_MODE_ASCII, 1, &cb_a);
    check("created two RTU slaves + ASCII slave",
          s_rtu_a != NULL && s_rtu_b != NULL && s_ascii != NULL);

    /* RTU FC03 request */
    uint8_t rtu_req[8] = {1, 3, 0, 0, 0, 2, 0, 0};
    uint16_t crc = rtu_crc16(rtu_req, 6);
    rtu_req[6] = (uint8_t)(crc & 0xFF);
    rtu_req[7] = (uint8_t)((crc >> 8) & 0xFF);
    uint8_t resp[513];

    int rlen = modbus_slave_process(s_rtu_a, rtu_req, 8, resp, (int)sizeof(resp));
    check("RTU slave A FC03 returns 0x1111,0x2222",
          rlen == 9 && resp[3] == 0x11 && resp[4] == 0x11 && resp[5] == 0x22 && resp[6] == 0x22);

    rlen = modbus_slave_process(s_rtu_b, rtu_req, 8, resp, (int)sizeof(resp));
    check("RTU slave B FC03 returns 0xAAAA,0xBBBB (no clobber)",
          rlen == 9 && resp[3] == 0xAA && resp[4] == 0xAA && resp[5] == 0xBB && resp[6] == 0xBB);

    /* Response buffer too small must return -1 */
    rlen = modbus_slave_process(s_rtu_a, rtu_req, 8, resp, 4);
    check("RTU response buffer too small returns -1", rlen == -1);

    /* Invalid callback status (TIMEOUT=1) must map to Exception 04 */
    ctx_a.return_bad_status = 1;
    rlen = modbus_slave_process(s_rtu_a, rtu_req, 8, resp, (int)sizeof(resp));
    check("bad callback status maps to Exception 04",
          rlen == 5 && resp[1] == (3 | 0x80) && resp[2] == 4);
    ctx_a.return_bad_status = 0;

    /* ASCII FC16 frame > 260 bytes (70 regs -> 147 raw bytes -> 299 ASCII bytes) */
    uint8_t raw[200];
    raw[0] = 1;    /* unit */
    raw[1] = 16;   /* FC16 */
    raw[2] = 0;    /* start hi */
    raw[3] = 0;    /* start lo */
    raw[4] = 0;    /* qty hi */
    raw[5] = 70;   /* qty lo */
    raw[6] = 140;  /* byte count */
    memset(raw + 7, 0x42, 140);
    uint8_t ascii_req[513];
    int alen = build_ascii_frame(raw, 147, ascii_req);
    check("ASCII FC16 request > 260 bytes", alen > 260 && alen <= 513);

    rlen = modbus_slave_process(s_ascii, ascii_req, alen, resp, (int)sizeof(resp));
    check("ASCII >260B frame processed (returns exception 02 response)",
          rlen > 0 && resp[0] == ':' && resp[alen > 0 ? rlen - 1 : 0] == '\n');

    modbus_slave_destroy(s_ascii);
    modbus_slave_destroy(s_rtu_b);
    modbus_slave_destroy(s_rtu_a);
}

static void test_tcp_loopback_roundtrip(void) {
    printf("Test: TCP Loopback (All 8 Master FCs + SunSpec Models)\n");

    slave_ctx_t ctx;
    memset(&ctx, 0, sizeof(ctx));
    ctx.coils[0] = 1;
    ctx.coils[2] = 1;
    ctx.discrete[1] = 1;
    ctx.discrete[4] = 1;
    ctx.holding[0] = 1234;
    ctx.holding[1] = 5678;
    ctx.input[0] = 0xCAFE;
    ctx.input[1] = 0xBABE;
    init_sunspec_map(ctx.sunspec);

    modbus_slave_callbacks_t cb;
    memset(&cb, 0, sizeof(cb));
    cb.user_data = &ctx;
    cb.read_coils = cb_read_coils;
    cb.read_discrete_inputs = cb_read_di;
    cb.read_holding_registers = cb_read_hr;
    cb.read_input_registers = cb_read_ir;
    cb.write_single_coil = cb_write_sc;
    cb.write_single_register = cb_write_sr;
    cb.write_multiple_coils = cb_write_mc;
    cb.write_multiple_registers = cb_write_mr;

    modbus_slave_handle_t slave = modbus_slave_create(MODBUS_MODE_TCP, 1, &cb);
    modbus_tcp_handle_t server = modbus_tcp_create();
    int port = 19502;
    modbus_status_t st = modbus_tcp_listen(server, port);
    check("loopback server listen", st == MODBUS_SUCCESS);
    if (st != MODBUS_SUCCESS) {
        modbus_tcp_destroy(server);
        modbus_slave_destroy(slave);
        return;
    }

    server_arg_t sa = {server, slave, 0};
#ifdef _WIN32
    HANDLE th = CreateThread(NULL, 0, server_thread_fn, &sa, 0, NULL);
    int rc = (th != NULL) ? 0 : -1;
#else
    pthread_t th;
    int rc = pthread_create(&th, NULL, server_thread_fn, &sa);
#endif
    check("server thread started", rc == 0);

    modbus_tcp_handle_t client = modbus_tcp_create();
    st = modbus_tcp_connect(client, "127.0.0.1", port, 3000);
    check("loopback client connect", st == MODBUS_SUCCESS);

    if (st == MODBUS_SUCCESS) {
        modbus_master_handle_t master = modbus_master_create(client, MODBUS_MODE_TCP, 1, 3000);
        uint16_t vals[4] = {0};
        uint8_t bits[2] = {0};

        /* FC 01 Read Coils */
        st = modbus_read_coils(master, 1, 0, 8, bits, 3000);
        check("loopback FC01 read coils", st == MODBUS_SUCCESS && bits[0] == 0x05);

        /* FC 02 Read Discrete Inputs */
        st = modbus_read_discrete_inputs(master, 1, 0, 8, bits, 3000);
        check("loopback FC02 read discrete inputs", st == MODBUS_SUCCESS && bits[0] == 0x12);

        /* FC 03 Read Holding Registers */
        st = modbus_read_holding_registers(master, 1, 0, 2, vals, 3000);
        check("loopback FC03 read holding registers",
              st == MODBUS_SUCCESS && vals[0] == 1234 && vals[1] == 5678);

        /* FC 04 Read Input Registers */
        st = modbus_read_input_registers(master, 1, 0, 2, vals, 3000);
        check("loopback FC04 read input registers",
              st == MODBUS_SUCCESS && vals[0] == 0xCAFE && vals[1] == 0xBABE);

        /* FC 05 Write Single Coil + read back */
        st = modbus_write_single_coil(master, 1, 3, 1, 3000);
        check("loopback FC05 write single coil",
              st == MODBUS_SUCCESS && modbus_read_coils(master, 1, 0, 8, bits, 3000) == MODBUS_SUCCESS &&
              modbus_get_coil(bits, 3) == 1);

        /* FC 06 Write Single Register + read back */
        st = modbus_write_single_register(master, 1, 5, 0x4321, 3000);
        check("loopback FC06 write single register",
              st == MODBUS_SUCCESS && modbus_read_holding_registers(master, 1, 5, 1, vals, 3000) == MODBUS_SUCCESS &&
              vals[0] == 0x4321);

        /* FC 15 Write Multiple Coils + read back */
        uint8_t wbits[1] = {0x0B}; /* coils 8,9,11 ON */
        st = modbus_write_multiple_coils(master, 1, 8, 4, wbits, 3000);
        check("loopback FC15 write multiple coils",
              st == MODBUS_SUCCESS && modbus_read_coils(master, 1, 8, 4, bits, 3000) == MODBUS_SUCCESS &&
              (bits[0] & 0x0F) == 0x0B);

        /* FC 16 Write Multiple Registers + read back */
        uint16_t wregs[2] = {0x1357, 0x2468};
        st = modbus_write_multiple_registers(master, 1, 10, 2, wregs, 3000);
        check("loopback FC16 write multiple registers",
              st == MODBUS_SUCCESS && modbus_read_holding_registers(master, 1, 10, 2, vals, 3000) == MODBUS_SUCCESS &&
              vals[0] == 0x1357 && vals[1] == 0x2468);

        /* Exception propagation */
        st = modbus_read_holding_registers(master, 1, 500, 2, vals, 3000);
        check("loopback exception Illegal Address", st == MODBUS_EXCEPTION_ILLEGAL_ADDRESS);

        /* SunSpec loopback tests */
        check("sunspec_check(40000) == SUCCESS",
              sunspec_check(master, 1, SUNSPEC_BASE_ADDRESS) == MODBUS_SUCCESS);
        check("sunspec_check(0) == INVALID_RESPONSE",
              sunspec_check(master, 1, 0) == MODBUS_INVALID_RESPONSE);

        sunspec_model_header_t hdr;
        check("sunspec_read_model_header(40002) == Model 1 len 64",
              sunspec_read_model_header(master, 1, 40002, &hdr) == MODBUS_SUCCESS &&
              hdr.model_id == SUNSPEC_MODEL_COMMON && hdr.length == 64 && hdr.address == 40002);

        check("sunspec_find_model(103)",
              sunspec_find_model(master, 1, 40002, SUNSPEC_MODEL_INVERTER_3P, &hdr) == MODBUS_SUCCESS &&
              hdr.address == 40068);
        check("sunspec_find_model(203)",
              sunspec_find_model(master, 1, 40002, SUNSPEC_MODEL_METER_3P_WYE, &hdr) == MODBUS_SUCCESS &&
              hdr.address == 40120);
        check("sunspec_find_model(124)",
              sunspec_find_model(master, 1, 40002, SUNSPEC_MODEL_STORAGE, &hdr) == MODBUS_SUCCESS &&
              hdr.address == 40177);
        check("sunspec_find_model(802)",
              sunspec_find_model(master, 1, 40002, SUNSPEC_MODEL_BATTERY, &hdr) == MODBUS_SUCCESS &&
              hdr.address == 40203);
        check("sunspec_find_model(999) == NOT_IMPLEMENTED",
              sunspec_find_model(master, 1, 40002, 999, &hdr) == MODBUS_NOT_IMPLEMENTED);

        sunspec_common_t com;
        check("sunspec_read_common",
              sunspec_read_common(master, 1, 40002, &com) == MODBUS_SUCCESS &&
              strcmp(com.manufacturer, "AdaModbus") == 0 &&
              strcmp(com.model, "TestInv-3P") == 0 &&
              strcmp(com.version, "3.1.0") == 0 &&
              strcmp(com.serial, "SN123456") == 0);

        sunspec_inverter_t inv;
        check("sunspec_read_inverter",
              sunspec_read_inverter(master, 1, 40068, &inv) == MODBUS_SUCCESS &&
              abs_f(inv.ac_current_a - 15.0f) < 0.05f &&
              abs_f(inv.ac_voltage_v - 230.5f) < 0.05f &&
              abs_f(inv.ac_power_w - 3450.0f) < 0.5f &&
              abs_f(inv.ac_frequency_hz - 50.0f) < 0.05f &&
              abs_f(inv.ac_energy_wh - 100000.0f) < 1.0f &&
              abs_f(inv.dc_current_a - 10.0f) < 0.05f &&
              abs_f(inv.dc_voltage_v - 360.0f) < 0.5f &&
              abs_f(inv.dc_power_w - 3600.0f) < 0.5f &&
              abs_f(inv.cabinet_temp_c - 32.5f) < 0.05f &&
              inv.operating_state == SUNSPEC_STATE_RUNNING);

        sunspec_meter_t mtr;
        check("sunspec_read_meter",
              sunspec_read_meter(master, 1, 40120, &mtr) == MODBUS_SUCCESS &&
              abs_f(mtr.total_current_a - 12.0f) < 0.05f &&
              abs_f(mtr.total_voltage_v - 230.0f) < 0.5f &&
              abs_f(mtr.frequency_hz - 50.0f) < 0.05f &&
              abs_f(mtr.total_power_w - (-1500.0f)) < 0.5f &&
              abs_f(mtr.l1_power_w - (-500.0f)) < 0.5f &&
              abs_f(mtr.total_va - 1550.0f) < 0.5f &&
              abs_f(mtr.total_var - 200.0f) < 0.5f &&
              abs_f(mtr.power_factor - 0.97f) < 0.01f &&
              abs_f(mtr.export_wh - 10000.0f) < 1.0f &&
              abs_f(mtr.import_wh - 20000.0f) < 1.0f);

        sunspec_battery_t bat124;
        check("sunspec_read_battery (Model 124)",
              sunspec_read_battery(master, 1, 40177, &bat124) == MODBUS_SUCCESS &&
              abs_f(bat124.max_charge_w - 5000.0f) < 0.5f &&
              abs_f(bat124.max_discharge_w - 5000.0f) < 0.5f &&
              abs_f(bat124.soc_percent - 85.0f) < 0.05f &&
              abs_f(bat124.voltage_v - 51.2f) < 0.05f &&
              bat124.state == 4);

        sunspec_battery_t bat802;
        check("sunspec_read_battery (Model 802)",
              sunspec_read_battery(master, 1, 40203, &bat802) == MODBUS_SUCCESS &&
              abs_f(bat802.capacity_wh - 10000.0f) < 1.0f &&
              abs_f(bat802.max_charge_w - 4000.0f) < 0.5f &&
              abs_f(bat802.max_discharge_w - 4500.0f) < 0.5f &&
              abs_f(bat802.soc_percent - 72.5f) < 0.05f &&
              abs_f(bat802.soh_percent - 98.0f) < 0.05f &&
              bat802.cycle_count == 250 &&
              bat802.state == 6 &&
              abs_f(bat802.voltage_v - 52.0f) < 0.05f &&
              abs_f(bat802.cell_v_max - 3.35f) < 0.01f &&
              abs_f(bat802.cell_v_min - 3.32f) < 0.01f &&
              abs_f(bat802.current_a - 20.0f) < 0.05f &&
              abs_f(bat802.power_w - 1040.0f) < 0.5f);

        modbus_master_destroy(master);
    }

    /* Close client socket so server loop exits cleanly */
    modbus_tcp_disconnect(client);

    if (rc == 0) {
#ifdef _WIN32
        WaitForSingleObject(th, INFINITE);
        CloseHandle(th);
#else
        pthread_join(th, NULL);
#endif
    }
    check("server processed & responded", sa.ok == 1);

    modbus_tcp_destroy(client);
    modbus_tcp_close_server(server);
    modbus_tcp_destroy(server);
    modbus_slave_destroy(slave);
}

static uint64_t g_fuzz_state = 0x9E3779B97F4A7C15ULL;

static uint64_t fuzz_next_u64(void) {
    uint64_t x = g_fuzz_state;
    x ^= x << 13;
    x ^= x >> 7;
    x ^= x << 17;
    g_fuzz_state = x;
    return x;
}

static void test_deterministic_fuzz(void) {
    printf("Test: Deterministic C API Fuzz (2000 iterations)\n");

    slave_ctx_t ctx;
    memset(&ctx, 0, sizeof(ctx));
    modbus_slave_callbacks_t cb;
    memset(&cb, 0, sizeof(cb));
    cb.user_data = &ctx;
    cb.read_holding_registers = cb_read_hr;
    cb.write_multiple_registers = cb_write_mr;

    modbus_slave_handle_t s_rtu = modbus_slave_create(MODBUS_MODE_RTU, 1, &cb);
    modbus_slave_handle_t s_tcp = modbus_slave_create(MODBUS_MODE_TCP, 1, &cb);
    modbus_slave_handle_t s_asc = modbus_slave_create(MODBUS_MODE_ASCII, 1, &cb);

    uint8_t req[520];
    uint8_t resp[520];
    int ok = 1;

    for (int i = 0; i < 2000; i++) {
        int len = (int)(fuzz_next_u64() % sizeof(req));
        for (int j = 0; j < len; j++) {
            req[j] = (uint8_t)(fuzz_next_u64() & 0xFFU);
        }

        if (i % 4 == 0 && len >= 4 && len <= 256) {
            uint16_t crc = rtu_crc16(req, len - 2);
            req[len - 2] = (uint8_t)(crc & 0xFFU);
            req[len - 1] = (uint8_t)((crc >> 8) & 0xFFU);
        } else if (i % 4 == 1 && len >= 8 && len <= 260) {
            req[2] = 0;
            req[3] = 0;
            req[4] = (uint8_t)((len - 6) >> 8);
            req[5] = (uint8_t)((len - 6) & 0xFFU);
            req[6] = 1;
        } else if (i % 4 == 2 && len >= 9 && len <= 513) {
            req[0] = ':';
            req[len - 2] = '\r';
            req[len - 1] = '\n';
        }

        int rcap = (int)(fuzz_next_u64() % 514U);
        int r1 = modbus_slave_process(s_rtu, req, len, resp, rcap);
        int r2 = modbus_slave_process(s_tcp, req, len, resp, rcap);
        int r3 = modbus_slave_process(s_asc, req, len, resp, rcap);
        if (r1 > rcap || r2 > rcap || r3 > rcap || r1 < -1 || r2 < -1 || r3 < -1) {
            ok = 0;
        }
    }

    modbus_slave_destroy(s_asc);
    modbus_slave_destroy(s_tcp);
    modbus_slave_destroy(s_rtu);
    check("deterministic C API fuzz respects all buffer bounds", ok == 1);
}

int main(void) {
    printf("===========================================\n");
    printf("  AdaModbus C API Test Suite\n");
    printf("===========================================\n\n");

    test_strings_and_helpers();
    printf("\n");
    test_null_and_bounds_guards();
    printf("\n");
    test_slave_modes_and_isolation();
    printf("\n");
    test_tcp_loopback_roundtrip();
    printf("\n");
    test_deterministic_fuzz();
    printf("\n");

    printf("===========================================\n");
    printf("  Summary: Total=%d Passed=%d Failed=%d\n", g_run, g_passed, g_failed);
    printf("===========================================\n");

    return g_failed == 0 ? 0 : 1;
}
