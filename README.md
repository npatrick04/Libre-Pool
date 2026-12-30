# Enable the SPI bus and configure the MCP3008 library
This will establish the MCP3008 on the SPI bus as IIO device 1 on the libre board.
```
sudo ldto merge spicc
sudo ldto merge spicc-mcp3008
```

This will enable the one-wire protocol to support the DS18B20 temp sensor.
```
sudo ldto merge w1-gpio
```

# Install SBCL and quicklisp
sudo apt install sbcl

Download quicklisp and install

# Compile the libre-pool executable
Put this library in ~/common-lisp
cd ~/common-lisp/libre-pool
make

# Create the service
Copy the libre-pool.service file to ~/.config/systemd/user

Enable the service with
```
systemctl --user enable libre-pool.service
```

Start the service with
```
systemctl --user restart libre-pool.service
```

# Install logging service
Install rsyslog:
sudo apt install rsyslog

Then create /etc/rsyslog.d/50-nas.conf:
```
if $programname == 'libre-pool' or $programname == 'systemd'
   or ($syslogfacility-text == 'kern' and $syslogseverity <= 4) then {
  action(type="omfwd" target="192.168.2.204" port="514" protocol="tcp"
         action.resumeRetryCount="-1" queue.type="LinkedList" queue.size="10000")
}
```
