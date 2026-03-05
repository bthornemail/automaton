# Deployment Guide - Meta-Log Static Site

## Quick Deploy with Docker

```bash
# Build and run
docker-compose up -d

# View logs
docker-compose logs -f

# Stop
docker-compose down
```

## Manual Nginx Setup

### 1. Install Nginx

```bash
# Ubuntu/Debian
sudo apt update
sudo apt install nginx

# CentOS/RHEL
sudo yum install nginx
```

### 2. Copy Configuration

```bash
# Copy nginx.conf
sudo cp static-site/nginx.conf /etc/nginx/nginx.conf

# Or use site-specific config
sudo cp static-site/nginx.conf /etc/nginx/sites-available/meta-log
sudo ln -s /etc/nginx/sites-available/meta-log /etc/nginx/sites-enabled/
```

### 3. Copy Site Files

```bash
# Create web directory
sudo mkdir -p /var/www/static-site

# Copy files
sudo cp -r static-site/* /var/www/static-site/

# Set permissions
sudo chown -R www-data:www-data /var/www/static-site
sudo chmod -R 755 /var/www/static-site
```

### 4. Test and Reload

```bash
# Test configuration
sudo nginx -t

# Reload nginx
sudo systemctl reload nginx

# Or restart
sudo systemctl restart nginx
```

## SSL/HTTPS Setup (Let's Encrypt)

```bash
# Install certbot
sudo apt install certbot python3-certbot-nginx

# Get certificate
sudo certbot --nginx -d your-domain.com

# Auto-renewal
sudo certbot renew --dry-run
```

Then uncomment the HTTPS server block in `nginx.conf` and update domain names.

## Environment Variables

For Docker deployment, you can use environment variables:

```bash
# .env file
NGINX_PORT=80
SSL_PORT=443
DOMAIN_NAME=your-domain.com
```

## Production Checklist

- [ ] Update `server_name` in nginx.conf
- [ ] Configure SSL certificates
- [ ] Set up firewall rules
- [ ] Configure log rotation
- [ ] Set up monitoring
- [ ] Configure backups
- [ ] Test all pages
- [ ] Verify CanvasL file serving
- [ ] Check CORS if needed for API
- [ ] Set up CDN (optional)

## Performance Tuning

### Worker Processes
```nginx
worker_processes auto;  # Auto-detect CPU cores
```

### Connection Limits
```nginx
worker_connections 1024;  # Adjust based on traffic
```

### Gzip Compression
Already enabled in config. Adjust `gzip_comp_level` if needed.

## Security Hardening

The config includes:
- Security headers (X-Frame-Options, X-Content-Type-Options, etc.)
- Hidden nginx version
- Denied access to hidden files
- SSL/TLS ready (when configured)

## Monitoring

```bash
# Check nginx status
sudo systemctl status nginx

# View access logs
sudo tail -f /var/log/nginx/access.log

# View error logs
sudo tail -f /var/log/nginx/error.log
```

## Troubleshooting

### 403 Forbidden
- Check file permissions: `sudo chmod -R 755 /var/www/static-site`
- Check SELinux: `sudo setsebool -P httpd_read_user_content 1`

### 404 Not Found
- Verify root path in nginx.conf
- Check index file exists
- Verify try_files directive

### CanvasL files not loading
- Check MIME type configuration
- Verify Content-Type header
- Check browser console for errors

## Cloud Deployment

### AWS S3 + CloudFront
1. Upload files to S3 bucket
2. Configure CloudFront distribution
3. Set up custom domain
4. Configure SSL certificate

### Netlify
1. Connect GitHub repository
2. Set build command: (none, static site)
3. Set publish directory: `static-site`
4. Deploy

### Vercel
1. Import GitHub repository
2. Framework preset: Other
3. Output directory: `static-site`
4. Deploy

### GitHub Pages
1. Push to repository
2. Settings → Pages
3. Source: `static-site` directory
4. Deploy

---

**Ready for production deployment!** 🚀

